#lang racket/base
;;; The type-facsimile, built from the TEI file and from nothing else.
;;;
;;; There used to be two renderers. `render.rkt' built HTML from the book in
;;; memory and an XSLT stylesheet built it from the TEI, and because each knew
;;; things the other did not they drifted -- three separate bugs in one
;;; session: a stylesheet that existed twice and went stale in one copy, a
;;; script that existed in only one of them so the TEI rendering grew the
;;; buttons and none of the behaviour, and classes one path used that the other
;;; did not. A parity test caught none of it and eventually broke.
;;;
;;; The cure is not a better test. It is that the HTML has exactly one source,
;;; and the source is the file on disk. This module opens the .tei.xml that was
;;; just written and reads it back. If something is missing from the TEI it is
;;; missing from the facsimile, which is the property that keeps the TEI
;;; honest: two things were quietly absent from it until this was written, and
;;; the only reason they were never noticed is that the other renderer knew
;;; them anyway.
;;;
;;; Why not XSLT 2.0 and be rid of Racket here? Because what the stylesheet
;;; could not do was never really transformation. The statistics and the key
;;; are computations over counts and a join against a declared taxonomy; in
;;; XSLT 3.0 they would be a rewrite of code that already exists, and the
;;; processor would be a JRE this project otherwise does not need. Reading the
;;; TEI in the language the rest of the program is written in costs nothing and
;;; adds no dependency. The constraint that matters -- that the TEI is the
;;; single source of truth -- is about which way the data flows, not about
;;; which language does the walking.

(require racket/list racket/string racket/format racket/math racket/set xml
         racket/runtime-path racket/file racket/path net/base64
         "vocabulary.rkt")

(provide tei->html tei-file->html current-witness)

;; Which made-up copy the facsimile is showing.
;;
;; It has to be *a* copy. Before this existed the page took the first <rdg> of
;; every <app>, and `variant-index' writes the uncorrected group first -- so
;; the facsimile showed the uncorrected state of every variant forme at once.
;; That is not a copy anybody could pull off a shelf: measured on a run of
;; twenty-four copies with ten split variants, the closest actual copy agreed
;; with the page in six of the ten and four of them agreed in none.
;;
;; A book made of the earliest state of every forme is exactly the conflation
;; this program exists to warn about, and it was being shown unlabelled as
;; "the book" while the copies tab listed the real ones beside it.
(define current-witness (make-parameter "copya"))

;; Every made-up copy in the edition, in the order the header lists them, and
;; the table that lets one page serve all of them.
;;
;; A press variant is a property of a FORME, so all the words altered in one
;; forme divide the edition the same way. Storing which copies read which way
;; per word would be words x copies -- on this Folio, thousands of variant
;; words against 1,200 copies -- so the division is stored once per distinct
;; pattern and the words point at it. There are only as many distinct patterns
;; as there are corrected formes.
(define current-witnesses (make-parameter '()))
(define mask-table (make-parameter #f))   ; (box (cons hash reversed-list))

(define (mask-index! m)
  (define b (mask-table))
  (cond
    [(not b) #f]
    [else
     (define st (unbox b))
     (define h (car st))
     (or (hash-ref h m #f)
         (let ([i (hash-count h)])
           (hash-set! h m i)
           (set-box! b (cons h (cons m (cdr st))))
           i))]))

(define (masks-in-order)
  (define b (mask-table))
  (if b (reverse (cdr (unbox b))) '()))

(define-runtime-path facsimile-css "xslt/facsimile.css")
(define-runtime-path facsimile-js "xslt/facsimile.js")

;; ---------------------------------------------------------------------------
;; Reading the tree
;; ---------------------------------------------------------------------------
;; Racket's `xml' is namespace-naive: it keeps `hp:x' as the literal symbol
;; |hp:x| rather than resolving the prefix. For this file that is a feature.
;; The prefixes are fixed by tei.rkt, there is exactly one foreign namespace,
;; and matching on the literal name is both simpler and faster than carrying a
;; namespace table about.

(define (tag e) (element-name e))

(define (attr e name [default #f])
  (or (for/or ([a (in-list (element-attributes e))])
        (and (eq? (attribute-name a) name) (attribute-value a)))
      default))

(define (kids e [name #f])
  (for/list ([c (in-list (element-content e))]
             #:when (and (element? c) (or (not name) (eq? (tag c) name))))
    c))

(define (kid e name) (let ([ks (kids e name)]) (and (pair? ks) (car ks))))

;; First descendant with this tag, depth first.
(define (find e name)
  (cond
    [(and (element? e) (eq? (tag e) name)) e]
    [(element? e) (for/or ([c (in-list (element-content e))]) (find c name))]
    [else #f]))

(define (find-all e name)
  (cond
    [(not (element? e)) '()]
    [(eq? (tag e) name) (list e)]
    [else (append* (for/list ([c (in-list (element-content e))]) (find-all c name)))]))

(define ENTITIES (hash 'amp "&" 'lt "<" 'gt ">" 'quot "\"" 'apos "'"))

(define (text-of x)
  (cond
    [(pcdata? x) (pcdata-string x)]
    [(entity? x)
     (define t (entity-text x))
     (if (symbol? t) (hash-ref ENTITIES t "") (string (integer->char t)))]
    [(element? x) (apply string-append (map text-of (element-content x)))]
    [else ""]))

;; ---------------------------------------------------------------------------
;; Writing HTML
;; ---------------------------------------------------------------------------

(define (esc s)
  (for/fold ([s (if (string? s) s (format "~a" s))])
            ([p (in-list '(("&" "&amp;") ("<" "&lt;") (">" "&gt;")
                           ("\"" "&quot;")))])
    (string-replace s (car p) (cadr p))))

;; Uneven inking. A handpress page is never evenly black, and this is
;; deterministic in the word so that re-rendering the same file does not
;; reshuffle the ink.
(define (ink text sig)
  (define h (for/fold ([a 7]) ([ch (in-string (string-append sig text))])
              (modulo (+ (* a 31) (char->integer ch)) 255)))
  (+ 0.80 (* (/ h 255.0) 0.20)))

;; ana="#habit" -> the class the stylesheet knows. Division is not a
;; corruption and gets its own colour; copy and house-style are not departures
;; from the copy at all and get none.
;; Built from the one table, so a category cannot exist in the file and be
;; unknown to the page that renders it -- which is how the last four were added.
(define ANA-CLASS (ana->class-table))

;; ---------------------------------------------------------------------------
;; One word
;; ---------------------------------------------------------------------------

;; What stood in the forme, and what a modern reader would call it. The TEI
;; keeps both halves of a <choice> precisely so that this does not have to
;; guess: <orig>/<abbr>/<sic> is what printed, <reg>/<expan>/<corr> is the
;; reading. hp:glyph overrides both, because it is the form as actually set --
;; long s, u for v, i for j -- of which the element content is the reading.
(define (word-forms w)
  (define ch (kid w 'choice))
  (define app (kid w 'app))
  ;; Set false only when this copy has a reading the word's type does not
  ;; describe. A word with no apparatus always keeps its type.
  ;;
  ;; It governs the damaged sorts as well as the glyph, and must. `hp:sorts'
  ;; names a piece of type by its position in the word -- "the 4th character
  ;; was set from t51" -- so the indices only mean anything against the string
  ;; that was actually set. Show a different reading and keep the sorts and
  ;; the damage marks land on whatever characters happen to sit at those
  ;; offsets, which for "vnchaſte.e" against "vnchaſte." is a different letter
  ;; and for a shorter reading is nothing at all.
  (define type-applies? (box #t))
  (define-values (printed reading)
    (cond
      [ch
       (define first-branch (and (pair? (kids ch)) (car (kids ch))))
       (define second-branch (and (> (length (kids ch)) 1) (cadr (kids ch))))
       (values (if first-branch (text-of first-branch) (text-of ch))
               (if second-branch (text-of second-branch) (text-of ch)))]
      [app
       ;; The reading this witness has, not the first one written down.
       (define rs (kids app 'rdg))
       (define mine
         (or (for/or ([r (in-list rs)])
               (and (member (string-append "#" (current-witness))
                            (string-split (attr r 'wit "")))
                    r))
             (and (pair? rs) (car rs))))
       ;; hp:set names the reading the word's own glyph and pieces describe.
       ;; Where this copy has the other one, the text is all the file has, and
       ;; showing hp:glyph beside it would put the type of one state under the
       ;; reading of the other -- which is how "High" came to print as "Hiqh"
       ;; in a copy that reads High.
       (set-box! type-applies? (and mine (attr mine '|hp:set|) #t))
       (values (if mine (text-of mine) (text-of app))
               (if mine (text-of mine) (text-of app)))]
      [else (let ([t (text-of w)]) (values t t))]))
  (values (if (unbox type-applies?) (or (attr w '|hp:glyph|) printed) printed)
          reading
          (unbox type-applies?)))

;; hp:sorts="3:t51:bent:0.72;7:t42:worn:0.15" -> index -> (id . damage)
;;
;; Three fields or four: the severity was added after this parser was written,
;; and files made before it exist. `= 3' here would have dropped every piece
;; in a four-field file on the floor -- no error, no empty attribute, just a
;; facsimile with none of its damage marked, which is a page that quietly
;; disagrees with the record it was built from.
(define (sorts-of w)
  (define raw (attr w '|hp:sorts| ""))
  (for/hash ([spec (in-list (string-split raw ";"))]
             #:when (<= 3 (length (string-split spec ":"))))
    (define parts (string-split spec ":"))
    (values (string->number (first parts)) (cons (second parts) (third parts)))))

;; Wrap the characters set from an individually identifiable piece, so that the
;; damage is on the page and not merely in the record. Each defect gets its own
;; treatment in the stylesheet: a bent sort leans, a worn one prints faint.
;; The foot of a sort set face down prints as a solid rectangle the width of
;; its body, and metrics.rkt says that width is an en. Left as a character it
;; is drawn at whatever U+25AE happens to be in the rendering face -- 0.97 em
;; in Times, against the 0.50 the compositor allowed for it -- so every word
;; carrying one ran half an em past where the line said it ended, and 156 of
;; the 400 worst-overrunning words in King Lear had one in them.
;;
;; So it is not drawn as a character at all: the glyph is pushed out of the box
;; and the box is inked. That is nearer the truth as well as nearer the
;; measure, since what prints is the foot of the type and not a picture of one.
;; The character stays in the DOM, so the text still copies and searches.
(define (esc-body s)
  (string-replace (esc s) "▮" "<span class=\"qd\">▮</span>"))

(define (mark-damage text sorts damage-names)
  (cond
    [(zero? (hash-count sorts)) (esc-body text)]
    [else
     (apply string-append
            (for/list ([c (in-string text)] [i (in-naturals)])
              (define s (hash-ref sorts i #f))
              (if s
                  (format "<span class=\"dmg ~a\" title=\"~a (~a)\">~a</span>"
                          (esc (cdr s))
                          (esc (hash-ref damage-names (cdr s) (cdr s)))
                          (esc (car s))
                          (esc-body (string c)))
                  (esc-body (string c)))))]))

;; Ring the letter the case got wrong. A turned letter and a foul-case letter
;; are both single characters differing between what was composed and what
;; printed, so they can be found by comparing the two -- and an `n' standing
;; for a `u' is invisible in a transcript and obvious on the page.
(define (mark-accident body printed composed)
  (cond
    ;; `composed' is present only where the case actually erred. Comparing
    ;; against the *reading* instead would ring every long s and every u-for-v:
    ;; on Areopagitica that was 3,629 letters against the sixteen accidents the
    ;; file records, and it is the same mistake as the one that once reported
    ;; 1,048 accidents in a book with five. A comparison is only meaningful
    ;; between two forms that differ by one thing.
    [(or (not composed)
         (string=? printed composed)
         (not (= (string-length printed) (string-length composed)))
         (regexp-match? #rx"<" body))
     body]
    [else
     (apply string-append
            (for/list ([a (in-string composed)] [b (in-string printed)])
              (if (char=? a b)
                  (esc-body (string b))
                  (format "<span class=\"acc\" title=\"~a set for ~a\">~a</span>"
                          (esc (string b)) (esc (string a)) (esc-body (string b))))))]))

(define (word->html w sig damage-names)
  (define-values (printed reading type-applies?) (word-forms w))
  (define ana (attr w 'ana ""))
  (define cls
    (string-join
     (filter (lambda (s) (not (string=? s "")))
             (list "w"
                   (if (equal? (attr w 'rend) "italic") "it" "")
                   (hash-ref ANA-CLASS ana "")))
     " "))
  ;; No sorts where they would be indexed against a string they do not
  ;; describe. Losing the damage marks on such a word is a real loss and is
  ;; the right one: the alternative is marks that are confidently wrong.
  (define sorts (if type-applies? (sorts-of w) (hash)))
  (define body
    (mark-accident (mark-damage printed sorts damage-names) printed
                   (attr w '|hp:composed|)))
  ;; The tooltip is the stage-by-stage account the file carries in hp:note --
  ;; "misreading: copy X -> read Y; habit: Y -> Z; justification: ..." -- not
  ;; the one-word class. The class names what kind of thing happened; the note
  ;; says which letters moved and which device moved them, and that is what a
  ;; reader hovering a word actually wants to know.
  (define title
    (or (attr w '|hp:note|)
        (cond
          [(or (string=? ana "") (string=? ana "#copy")) ""]
          [else (substring ana 1)])))
  ;; Where the copies disagree, carry every reading and the pattern that says
  ;; which copy reads which way, so the switcher can serve all of them without
  ;; a second rendering of the book.
  (define app (kid w 'app))
  (define app-attrs
    (cond
      [(or (not app) (null? (current-witnesses))) ""]
      [else
       (define rs (kids app 'rdg))
       (define wits
         (for/list ([r (in-list rs)])
           (list->set (string-split (attr r 'wit "")))))
       ;; one character per copy: which reading that copy has
       (define m
         (list->string
          (for/list ([c (in-list (current-witnesses))])
            (define k (string-append "#" c))
            (define i (for/first ([ws (in-list wits)] [j (in-naturals)]
                                  #:when (set-member? ws k))
                        j))
            (integer->char (+ (char->integer #\0) (or i 0))))))
       (define set-i
         (for/first ([r (in-list rs)] [j (in-naturals)] #:when (attr r '|hp:set|)) j))
       ;; data-h is the marked-up SET reading, built here rather than reused
       ;; from `body'. `body' is whatever witness the page was rendered for,
       ;; which is usually the other state -- so restoring it on switching
       ;; back put the wrong words on the page, and every copy showed the same
       ;; reading however the picker was driven. The glyph and the damaged
       ;; sorts belong to the type that stood in the forme, so they belong to
       ;; this reading and to no other.
       (define set-body
         (and set-i
              (let* ([txt (text-of (list-ref rs set-i))]
                     [shown (or (attr w '|hp:glyph|) txt)])
                (mark-accident (mark-damage shown (sorts-of w) damage-names)
                               shown (attr w '|hp:composed|)))))
       (string-append
        (format " data-m=\"~a\"" (mask-index! m))
        (if set-i (format " data-set=\"~a\" data-h=\"~a\"" set-i (esc set-body)) "")
        (apply string-append
               (for/list ([r (in-list rs)] [j (in-naturals)])
                 (format " data-r~a=\"~a\"" j (esc (text-of r))))))]))
  (format "<span class=\"~a\"~a~a style=\"--x:~a;--w:~a;opacity:~a\">~a</span>"
          cls
          (if (string=? title "") "" (format " title=\"~a\"" (esc title)))
          app-attrs
          (attr w '|hp:x| "0")
          (attr w '|hp:w| "0")
          (real->decimal-string (ink printed sig) 2)
          body))

;; ---------------------------------------------------------------------------
;; One page
;; ---------------------------------------------------------------------------
;; <lb/> is a milestone, so the words of a type line are its following
;; siblings, not its children. Grouping them is the one thing the XSLT could do
;; comfortably and it is no harder here.

(define (column->html col sig damage-names)
  (define measure (attr col '|hp:measure| "21.000"))
  (define lines
    (let loop ([cs (element-content (or (find col 'ab) col))]
               [current #f] [acc '()] [out '()])
      (define (flush)
        (if current
            (cons (format "<div class=\"tline\">~a</div>"
                          (apply string-append (reverse acc)))
                  out)
            out))
      (cond
        [(null? cs) (reverse (flush))]
        [(and (element? (car cs)) (eq? (tag (car cs)) 'lb))
         (loop (cdr cs) (car cs) '() (flush))]
        [(and (element? (car cs)) (eq? (tag (car cs)) 'w))
         (loop (cdr cs) current
               (cons (word->html (car cs) sig damage-names) acc) out)]
        [else (loop (cdr cs) current acc out)])))
  (format "<div class=\"col\" style=\"--m:~a\">~a</div>"
          measure (apply string-append lines)))

(define (fw-of page type)
  (for/or ([f (in-list (find-all page 'fw))])
    (and (equal? (attr f 'type) type) f)))

(define (folio-html page recto? want-recto?)
  (define f (fw-of page "pageNum"))
  (cond
    [(or (not f) (not (eq? recto? want-recto?))) ""]
    [else
     (define note (attr f '|hp:note| ""))
     (format "<span class=\"pageno~a\"~a>~a</span>"
             (if (string=? note "") "" " wrong")
             (if (string=? note "") "" (format " title=\"~a\"" (esc note)))
             (esc (text-of f)))]))

(define (page->html page lines-per-page damage-names [notes (hash)])
  (define sig (attr page 'n ""))
  (define recto? (regexp-match? #rx"r$" sig))
  (define cols (kids page 'div))
  (define measure
    (if (pair? cols) (attr (car cols) '|hp:measure| "21.000") "21.000"))
  (define pressure (or (string->number (attr page '|hp:pressure| "0")) 0.0))
  (define-values (tag-cls note)
    (cond [(> pressure 0.35) (values "crowd" " · crowded")]
          [(< pressure -0.35) (values "gape" " · spun out")]
          [else (values "" "")]))
  (define n-lines
    (for/fold ([m 0]) ([c (in-list cols)]) (max m (length (find-all c 'lb)))))
  ;; A page is blank when nothing on it is type. Lines of white are lines, and
  ;; the casting off now declines to make a page of them, but a file may still
  ;; hold one -- a padding leaf given a running title, a spun-out remainder --
  ;; and a leaf with no words is a blank leaf whatever furniture it wears.
  (define n-words (length (find-all page 'w)))
  (define head (let ([f (fw-of page "head")]) (if f (esc (text-of f)) "")))
  (define sig-fw (let ([f (fw-of page "sig")]) (if f (esc (text-of f)) "")))
  (define catch (let ([f (fw-of page "catch")]) (if f (esc (text-of f)) "")))
  ;; The rules are drawn from the file, because they are objects the file
  ;; records and not ornament the stylesheet was free to invent. A rule that
  ;; has taken damage prints crooked or light, and says on hover which rule it
  ;; is and what has happened to it -- the same treatment as a damaged sort,
  ;; for the same reason: it is a piece of evidence a reader can follow.
  (define rules
    (for/list ([m (in-list (find-all page 'milestone))]
               #:when (equal? (attr m 'unit) "rule"))
      m))
  (define (rule-of kind)
    (for/first ([r (in-list rules)] #:when (equal? (attr r 'type) kind)) r))
  (define (rule-html r extra)
    (cond
      [(not r) (format "<div class=\"rule ~a\"></div>" extra)]
      [else
       (define dmg (attr r '|hp:damage| ""))
       (format (string-append "<div class=\"rule ~a~a\"~a"
                              " data-rule=\"~a\"></div>")
               extra (if (string=? dmg "") "" " hurt")
               (format " title=\"~a, ~a ems, ~a impressions~a\""
                       (esc (attr r '|hp:id| "?")) (esc (attr r (string->symbol "hp:length") "?"))
                       (esc (attr r '|hp:worked| "0"))
                       (if (string=? dmg "") "" (format " — ~a" (esc dmg))))
               (esc (attr r '|hp:id| "?")))]))
  (define leaf (attr page '|hp:leaf| ""))
  (define sheet (attr page '|hp:sheet| ""))
  (define forme (attr page '|hp:forme| ""))
  ;; Preliminary leaves are marked because nothing else on the page says so.
  ;; A book signed A for its front matter and B onward for its text is
  ;; indistinguishable, leaf by leaf, from one signed straight through; the
  ;; difference is in the order the formes went to press, and that is in the
  ;; file rather than on the paper.
  (define prelim? (string=? (attr page '|hp:role| "text") "prelim"))
  (define series (attr page '|hp:series| "main"))
  (define comp (string-replace (attr page 'resp "") "#comp" ""))
  ;; A leaf that was cut out and replaced, or one printed in a gathering it is
  ;; not bound in. Both are in the file; a facsimile that could not show them
  ;; would be showing a book that was not printed.
  (define leaf-note (hash-ref notes (string-append leaf "r")
                              (lambda () (hash-ref notes leaf #f))))
  ;; Which of the ascii-noise tiles this page draws, and at what offset, is
  ;; its signature's business: hashed from the sig, so the same page noises
  ;; the same way in every copy and every run, and no two pages need agree.
  ;; Written whether or not the noise is on -- the attribute is inert until
  ;; the root carries data-ascii, and a reader turning the noise on should
  ;; not need the book reset.
  (define noise-h
    (for/fold ([h 5381]) ([c (in-string sig)])
      (modulo (+ (* h 33) (char->integer c)) 1000003)))
  (format (string-append
           "<div class=\"leaf plate~a\" id=\"pg-~a\" data-leaf=\"~a\" data-sheet=\"~a\" data-forme=\"~a\" data-noise=\"~a\"\n"
           "     style=\"--m:~a;--cols:~a;--lines:~a;--nx:~apx;--ny:~apx\">\n"
           "  <div class=\"tag ~a\">sig. ~a &nbsp;·&nbsp; ~a &nbsp;·&nbsp; Compositor ~a~a~a</div>\n"
           "  <div class=\"unit\"><span data-unit=\"leaf\">leaf ~a</span>"
           "<span data-unit=\"sheet\">sheet ~a</span>"
           "<span data-unit=\"forme\">forme</span></div>\n"
           ;; The type page: everything inside the frame of rule. The running
           ;; title and the direction line are inside it on the plate -- on
           ;; Lear 295 the box encloses head, both columns, the signature and
           ;; the catchword alike -- so the frame cannot be drawn round the
           ;; columns alone, which is what it was and what the plate showed up.
           "  <div class=\"typepage\">~a\n"
           "  <div class=\"headline\">\n"
           "    <span class=\"fol left\">~a</span>\n"
           "    <span class=\"runhead\">~a</span>\n"
           "    <span class=\"fol right\">~a</span>\n"
           "  </div>\n"
           "  ~a\n"
           "  <div class=\"cols\">~a</div>\n"
           "  <div class=\"direction\"><span>~a</span><span>~a</span></div>\n"
           "  ~a</div>\n"
           "</div>")
          ;; A gathering is a whole sheet and must be completed, so a book whose
          ;; text runs out partway through its last one ends in blank leaves.
          ;; That is a fact about folding paper, not a failure, and saying so
          ;; keeps it from looking like one.
          (string-append (if (or (zero? n-lines) (zero? n-words)) " blankleaf" "")
                         (if prelim? " prelim" "")
                         ;; The spine is on a recto's left and a verso's right,
                         ;; so which margin is the narrow one changes sides.
                         ;; The two pages of an opening lean towards each other.
                         (if recto? " recto" " verso"))
          (esc sig)
          (esc leaf) (esc sheet) (esc forme)
          (modulo noise-h 6)
          measure (max 1 (length cols))
          ;; The *declared* lines to the page, not this page's own count. Every
          ;; leaf of a book is the same size; a page with less on it is not a
          ;; smaller page but the same page with white at the foot, which is
          ;; exactly what a spun-out page looks like and what the casting-off
          ;; report is talking about. Taking the max let a page carrying one
          ;; extra <lb> milestone grow taller than its fellows -- 1043px
          ;; against 1020px, which is visible and wrong.
          (if (> lines-per-page 0) lines-per-page n-lines)
          (modulo (quotient noise-h 6) 260)
          (modulo (quotient noise-h 1560) 260)
          tag-cls (esc sig) (esc forme) (esc comp) note
          (string-append
           (if prelim?
               (format " &nbsp;·&nbsp; <span class=\"prelim\" title=\"Preliminary matter: set after the text and printed last, so it takes a signature series of its own (here: ~a). Gaskell, p. 8; McKerrow, p. 128.\">preliminary</span>"
                       (esc series))
               "")
           (if leaf-note
               (format " &nbsp;·&nbsp; <span class=\"leafnote\" title=\"~a\">~a</span>"
                       (esc (cdr leaf-note)) (esc (car leaf-note)))
               ""))
          (esc leaf) (esc sheet)
          ;; Five box rules to a page: head, one under the head-line, foot,
          ;; left and right. "Five box rules appear, since one is used below as
          ;; well as one above the headline" (Hinman i. 51), and the head-line
          ;; stands inside the frame.
          (string-append (rule-html (rule-of "head") "box top")
                         (rule-html (rule-of "left") "box side left")
                         (rule-html (rule-of "right") "box side right"))
          (folio-html page recto? #f)
          head
          (folio-html page recto? #t)
          (rule-html (rule-of "under-head") "underhead")
          (apply string-append
                 (for/list ([c (in-list cols)] [i (in-naturals)])
                   (string-append
                    (if (> i 0) (rule-html (rule-of "centre") "centre") "")
                    (column->html c sig damage-names))))
          sig-fw catch
          (rule-html (rule-of "foot") "box bottom")))

;; ---------------------------------------------------------------------------
;; The header: description, key, statistics
;; ---------------------------------------------------------------------------

;; The size of a leaf, read off the file rather than assumed by the stylesheet.
;;
;; Before this, the CSS built a leaf out of the type page plus eleven ems of
;; margin it had chosen itself, and so drew a quarto at 1.99 tall to wide where
;; the paper gives 1.31. The stylesheet was deciding the size of the paper. Now
;; the sheet decides it, the TEI carries it, and the stylesheet only scales it:
;; one millimetre is drawn `--mm' pixels wide and everything follows.
(define (dimensions-of ms kind)
  (for/or ([d (in-list (find-all ms 'dimensions))])
    (and (string=? (attr d 'type "") kind)
         (let ([h (find d 'height)] [w (find d 'width)])
           (and h w
                (let ([hn (string->number (text-of h))]
                      [wn (string->number (text-of w))])
                  (and hn wn (cons hn wn))))))))

(define (leaf-vars hdr)
  (define ms (find hdr 'msDesc))
  (define leaf (and ms (dimensions-of ms "leaf")))
  (define lay (and ms (find ms 'layout)))
  (cond
    [(not (and leaf lay)) ""]
    [else
     (define (m k) (or (string->number (attr lay k "")) 0))
     (format " style=\"--leaf-h:~a;--leaf-w:~a;--mi:~a;--mh:~a;--mo:~a;--mt:~a;--gut:~a\""
             (car leaf) (cdr leaf)
             (m '|hp:inner|) (m '|hp:head|) (m '|hp:outer|) (m '|hp:tail|)
             (or (string->number (attr lay '|hp:gutter| "")) 2.2))]))

;; The @page box for printing, written from the same <msDesc> the leaves are
;; drawn from, so the PDF page and the leaf are the same size by construction.
;; It cannot live in the stylesheet: CSS custom properties do not reach inside
;; @page, so the numbers have to be written here. Without a described leaf
;; there is no rule, and the browser's default page holds the facsimile the
;; way a shelf holds an unmeasured book.
(define (page-css hdr)
  (define ms (find hdr 'msDesc))
  (define leaf (and ms (dimensions-of ms "leaf")))
  (if leaf
      (format "\n@page{size:~amm ~amm;margin:0}\n" (cdr leaf) (car leaf))
      ""))

;; The Bowers description is already in the TEI's own vocabulary for physical
;; make-up, so this is a rendering of <msDesc> and not a second computation of
;; it. That is the difference the whole change turns on.
(define (description->html hdr)
  (define ms (find hdr 'msDesc))
  (cond
    [(not ms) ""]
    [else
     (define (row label e)
       (if e (format "<tr><th>~a</th><td>~a</td></tr>" label (esc (text-of e))) ""))
     (string-append
      "<div class=\"desc\"><h2>Bibliographical description</h2><table>"
      ;; Paper first: the sheet is what the book is made of, and the format is
      ;; a fact about how it was folded rather than a size in its own right.
      (row "Paper" (find ms 'support))
      (row "Collation" (find ms 'collation))
      (row "Foliation" (find ms 'foliation))
      (row "Layout" (find ms 'layout))
      (row "Type" (find ms 'typeNote))
      (apply string-append
             (for/list ([n (in-list (find-all ms 'additions))])
               (row "Additions" n)))
      "</table><p class=\"deskey\">After the form of Bowers, "
      "<i>Principles of Bibliographical Description</i> (1949).</p></div>")]))

;; The key is built from the taxonomy the file declares, so a category added to
;; tei.rkt appears here without anything else being touched. It used to be a
;; hand-written list in two places, which is how one of them came to be missing
;; a colour.
(define (key->html hdr)
  (define tax
    (for/or ([t (in-list (find-all hdr 'taxonomy))])
      (and (equal? (attr t '|xml:id|) "hp.causes") t)))
  (cond
    [(not tax) ""]
    [else
     ;; Not a legend but a filter. A book of this length carries thousands of
     ;; marked words in ten kinds at once, and the eye cannot separate them --
     ;; which is the complaint every apparatus in print has, and the one thing a
     ;; screen can actually fix. The LDLT viewer calls it "filtering types of
     ;; variant readings to limit apparatus entries on screen"; here each kind
     ;; can simply be switched off, so a reader who wants to see only what the
     ;; case got wrong can have exactly that page.
     (string-append
      "<div class=\"key filters\"><b>Departures from copy</b>"
      "<span class=\"hint\">click a kind to hide it; the marked words carry "
      "their history, and the rest stand as the copy had them</span>"
      (apply string-append
             (for/list ([c (in-list (kids tax 'category))]
                        #:when (hash-ref ANA-CLASS
                                         (string-append "#" (attr c '|xml:id| "")) #f))
               (define cls (hash-ref ANA-CLASS (string-append "#" (attr c '|xml:id| ""))))
               (format (string-append
                        "<label class=\"filter on\" data-cls=\"~a\">"
                        "<input type=\"checkbox\" checked><i class=\"~a\"></i>"
                        "<span class=\"cnt\" data-count-for=\"~a\"></span>~a</label>")
                       cls cls cls (esc (text-of (find c 'catDesc))))))
      "<button type=\"button\" data-toggle=\"plain\">show the page plain</button>"
      "</div>")]))

(define UNIT-KEY
  (string-append
   "<div class=\"key\"><b>The units a page belongs to:</b>"
   "<span><i class=\"u1\"></i>leaf — the two sides of one piece of paper, "
   "facing away from each other</span>"
   "<span><i class=\"u2\"></i>sheet — everything printed on one sheet, "
   "scattered through the gathering</span>"
   "<span><i class=\"u3\"></i>forme — the pages locked up and inked "
   "together</span>"
   "<span>Hover the buttons above any page to light up the rest of its "
   "unit.</span></div>"))

;; The counts, read out of <hp:statistics> rather than recomputed. A rate over
;; an empty denominator is printed as such and not as 0.00, because the file
;; says which it is and a table that flattened the distinction would be
;; throwing away the one thing that makes the zero readable.
(define (statistics->html hdr)
  (define st (find hdr '|hp:statistics|))
  (cond
    [(not st) ""]
    [else
     (define ext (find st '|hp:extent|))
     ;; The counts, as a bar chart and a table at once. A rate is a comparison
     ;; and a column of numbers does not compare; the bar does, and costs
     ;; nothing but a CSS width. The categories are the same ones the page is
     ;; marked in, and carry the same colours, so the table and the book agree.
     (define counts (find-all st '|hp:count|))
     (define top
       (for/fold ([m 0.0]) ([c (in-list counts)])
         (max m (or (string->number (attr c '|hp:rate| "0")) 0.0))))
     (string-append
      "<div class=\"stats\"><h2>What the run came to</h2>"
      (if ext
          (format (string-append
                   "<p class=\"extent\"><b>~a</b> words · <b>~a</b> lines · "
                   "<b>~a</b> pages</p>")
                  (attr ext '|hp:words| "?") (attr ext '|hp:lines| "?")
                  (attr ext '|hp:pages| "?"))
          "")
      "<table class=\"counts\"><thead><tr><th></th><th>count</th>"
      "<th>out of</th><th>rate</th><th class=\"barh\"></th></tr></thead><tbody>"
      (apply string-append
             (for/list ([c (in-list counts)])
               (define applicable? (not (equal? (attr c '|hp:applicable|) "false")))
               (define rate (or (string->number (attr c '|hp:rate| "0")) 0.0))
               (define cls (hash-ref ANA-CLASS (attr c 'ana "") ""))
               (format (string-append
                        "<tr~a><th>~a~a</th><td>~a</td>"
                        "<td>~a ~a</td><td>~a</td>"
                        "<td class=\"bar\"><span style=\"--w:~a%\"~a></span></td></tr>")
                       (if applicable? "" " class=\"na\"")
                       ;; A swatch only where the measure is one of the marked
                       ;; kinds. An empty <i> rendered as a stray dash beside
                       ;; every other row.
                       (if (string=? cls "") "" (format "<i class=\"~a\"></i>" cls))
                       (esc (attr c '|hp:name| ""))
                       (esc (attr c '|hp:n| "0"))
                       (esc (attr c '|hp:of| "0"))
                       (esc (attr c '|hp:per| ""))
                       (if applicable?
                           (format "~a%" (esc (attr c '|hp:rate| "")))
                           "<i>cannot arise here</i>")
                       (if (and applicable? (> top 0))
                           (real->decimal-string (* 100.0 (/ rate top)) 1)
                           "0")
                       (if (string=? cls "") "" (format " class=\"~a\"" cls)))))
      "</tbody></table>"
      ;; Careful with the wording: a test counts the phrase this table uses for
      ;; an empty denominator against the number of such measures in the file,
      ;; so repeating it in the prose would break the correspondence it checks.
      "<p class=\"deskey\">Every figure is read out of the file rather than "
      "recomputed, and a rate over an empty denominator is said in words "
      "instead of being printed as <i>0.00</i>. The two are different "
      "findings — a measure that did not happen, and one that could not "
      "— and a table that flattened them would throw away the only thing "
      "that makes the zero readable.</p></div>")]))

;; ---------------------------------------------------------------------------
;; The whole document
;; ---------------------------------------------------------------------------
;; The bird's-eye views
;; ---------------------------------------------------------------------------
;; Two things a long book needs that a scroll cannot give: somewhere to see the
;; whole of it at once, and a picture of how the paper is folded. Both are made
;; from what the file already carries -- every page div knows its forme, its
;; sheet, its leaf, its compositor and how hard it was to fill -- and neither
;; existed, so a hundred and twenty leaves could only be got at by scrolling and
;; the collation was a formula and nothing else.
;;
;; The map is Manicule's: "a colour-coded bar providing a bird's-eye
;; visualisation by page categories". The quire diagram is what VisColl does for
;; manuscripts, and it is worth more here than there, because this program knows
;; which leaves are conjugate rather than having to infer it.

(define (gathering-of sig)
  (define m (regexp-match #px"^(.*?)([0-9]+)[rv]?$" sig))
  (if m (cadr m) sig))

(define (leaf-number sig)
  (define m (regexp-match #px"([0-9]+)[rv]?$" sig))
  (if m (string->number (caddr (list 0 0 (cadr m)))) 1))

;; One tick per page, in the order they stand in the book: the shape of the
;; whole run at a glance, and a way to get to any leaf without scrolling.
(define (map->html pages)
  (define n (length pages))
  (cond
    [(zero? n) ""]
    [else
     (string-append
      "<div class=\"mapbar\" id=\"mapbar\"><div class=\"maprow\">"
      (apply string-append
             (for/list ([p (in-list pages)])
               (define sig (attr p 'n ""))
               (define pressure (or (string->number (attr p '|hp:pressure| "0")) 0.0))
               (format (string-append
                        "<a class=\"tick ~a\" href=\"#pg-~a\" data-sig=\"~a\""
                        " data-forme=\"~a\" data-comp=\"~a\""
                        " style=\"--p:~a\" title=\"~a — ~a, ~a\"></a>")
                       (if (equal? (attr p '|hp:role| "text") "prelim") "prelim" "text")
                       (esc sig) (esc sig)
                       (esc (attr p '|hp:forme| "")) (esc (attr p 'resp ""))
                       (real->decimal-string (min 1.0 (max 0.0 pressure)) 2)
                       (esc sig) (esc (attr p '|hp:forme| ""))
                       (esc (string-append "set by "
                                           (regexp-replace #rx"^#comp" (attr p 'resp "") ""))))))
      "</div><div class=\"maplegend\"><span>every page in the book, in order; "
      "the darker the tick the harder the page was to fill. "
      "Preliminaries are ruled above.</span></div></div>")]))

;; The paper, folded. Each gathering is drawn as its leaves, with the conjugate
;; pairs bracketed: in a quarto 1 is conjugate with 4 and 2 with 3, which is why
;; cutting one leaf out loosens another halfway across the book.
(define (quires->html pages leaf-notes)
  (define by-gathering
    (for/fold ([h (hash)] [order '()] #:result (cons h (reverse order)))
              ([p (in-list pages)])
      (define leaf (attr p '|hp:leaf| (attr p 'n "")))
      (define g (gathering-of leaf))
      (values (hash-update h g (lambda (ls) (if (member leaf ls) ls (cons leaf ls))) '())
              (if (hash-has-key? h g) order (cons g order)))))
  (define h (car by-gathering))
  (define order (cdr by-gathering))
  (cond
    [(null? order) ""]
    [else
     (string-append
      "<div class=\"quires\">"
      (apply string-append
             (for/list ([g (in-list order)])
               (define leaves (reverse (hash-ref h g '())))
               (define k (length leaves))
               (string-append
                "<figure class=\"quire\"><figcaption>" (esc g)
                (format "<span>~a leaves</span></figcaption>" k)
                ;; The sheet drawn as it folds. Each leaf is a rule; the arc on
                ;; the left joins it to its conjugate, so the nesting of the
                ;; folds is visible rather than asserted -- 1 with 4 outermost,
                ;; 2 with 3 inside it. That is what makes a cancel legible: cut
                ;; leaf 2 out and the arc shows you that leaf 3 is what comes
                ;; loose, halfway across the gathering from it.
                (let* ([row 15] [top 9] [spine 34] [right 104]
                       [h (+ (* k row) 6)])
                  (string-append
                   (format "<svg class=\"fold-diagram\" viewBox=\"0 0 ~a ~a\" width=\"~a\" height=\"~a\" role=\"img\">"
                           right h right h)
                   ;; the arcs, widest pair first so the narrow ones draw over
                   (apply string-append
                          (for/list ([i (in-range 1 (add1 (quotient k 2)))])
                            (define y1 (+ top (* row (sub1 i))))
                            (define y2 (+ top (* row (- k i))))
                            (define bulge (- spine 4 (* 5 (sub1 i))))
                            (format "<path class=\"arc\" d=\"M ~a ~a C ~a ~a ~a ~a ~a ~a\"/>"
                                    spine y1 bulge y1 bulge y2 spine y2)))
                   (apply string-append
                          (for/list ([lf (in-list leaves)] [i (in-naturals 1)])
                            (define note (hash-ref leaf-notes lf #f))
                            (define conj (- (add1 k) i))
                            (define y (+ top (* row (sub1 i))))
                            (format
                             (string-append
                              "<g class=\"fold~a\" data-leaf=\"~a\" data-conj=\"~a\">"
                              "<title>~a</title>"
                              "<text x=\"~a\" y=\"~a\">~a</text>"
                              "<line x1=\"~a\" y1=\"~a\" x2=\"~a\" y2=\"~a\"/>"
                              "<rect x=\"~a\" y=\"~a\" width=\"~a\" height=\"~a\" fill=\"transparent\"/>"
                              "</g>")
                             (if note " marked" "")
                             (esc lf) conj
                             (esc (if note
                                      (format "~a — ~a" (car note) (cdr note))
                                      (format "leaf ~a of ~a; conjugate with leaf ~a"
                                              i k conj)))
                             (- spine 12) (+ y 3) i
                             spine y (- right 4) y
                             (- spine 16) (- y 6) (- right (- spine 16) 2) 13)))
                   "</svg>"))
                "</figure>")))
      "</div>"
      "<p class=\"deskey\">Each gathering is one sheet folded. The leaves "
      "bracketed together are conjugate — two halves of one piece of paper — "
      "so a leaf cut out leaves a stub, and its partner loose. Hover a leaf "
      "for what became of it.</p>")]))

;; The witnesses: the made-up copies, and what the binder did to each.
(define (witnesses->html hdr)
  (define ws (find-all hdr 'witness))
  (cond
    [(null? ws) ""]
    [else
     (string-append
      "<table class=\"wits\"><thead><tr><th>copy</th><th>gathered</th>"
      "<th>faults</th></tr></thead><tbody>"
      (apply string-append
             (for/list ([w (in-list ws)])
               (define faults (find-all w '|hp:fault|))
               ;; The witness's own words, without its faults' -- `text-of'
               ;; gathers every descendant, so the sewing order ran straight
               ;; into the note on the fault and read "... M N Otwo gatherings
               ;; sewn in the wrong order".
               (define own
                 (apply string-append
                        (for/list ([c (in-list (element-content w))] #:when (pcdata? c))
                          (pcdata-string c))))
               (format "<tr id=\"wit-~a\"><th>~a</th><td class=\"sew\">~a</td><td>~a</td></tr>"
                       (esc (attr w '|xml:id| ""))
                       (esc (car (regexp-split #rx"," (string-append own ","))))
                       (esc (let ([m (regexp-match #px"sewn as (.*)$" own)])
                              (if m (string-trim (cadr m)) "—")))
                       (if (null? faults)
                           "<span class=\"ok\">none</span>"
                           (string-join
                            (for/list ([f (in-list faults)])
                              (define caught? (equal? (attr f 'caught) "true"))
                              (format "<span class=\"fault~a\" title=\"~a\">~a~a</span>"
                                      (if caught? " caught" "")
                                      (esc (text-of f))
                                      (esc (attr f 'kind ""))
                                      (if caught? " — caught in the warehouse" "")))
                            " ")))))
      "</tbody></table>"
      "<p class=\"deskey\">No two copies are the same book. Each was gathered "
      "from the heaps in the order the sheets came off, so which state of a "
      "corrected forme a copy carries depends on where in the heap it lay.</p>")]))

;; ---------------------------------------------------------------------------

;; The fount the page is drawn in, and the fit that reconciles it.
;;
;; This is a rendering choice and not a fact about the book, so it is a
;; parameter here and stays out of the TEI: the file records what was set, not
;; what a browser was asked to draw it with.
;;
;; `fit' has to move with `face'. Every word is positioned at an offset the
;; simulation computed, in --grid pixels, while the glyphs are drawn at
;; --grid * --fit; the two are in different units on purpose, so that a face
;; wider or narrower than the modelled widths can be reconciled without moving
;; the words. Substituting a face and leaving fit at 1.00 is how words come to
;; collide. `font-file' embeds the fount beside the page so the facsimile stays
;; self-contained; naming a family without a file relies on the reader having
;; it installed.
(define (font-css face font-file fit)
  (define src
    (cond
      [(not font-file) ""]
      [else
       (define name (if (path? font-file) (path->string font-file) font-file))
       ;; path-get-extension answers in bytes, not a string.
       (define ext (bytes->string/utf-8
                    (or (path-get-extension (string->path name)) #".ttf")))
       (format (string-append "@font-face{font-family:\"~a\";src:url(\"~a\")"
                              " format(\"~a\");font-display:swap}\n")
               (or face "handpress-fount")
               (let-values ([(_d f _m) (split-path (string->path name))])
                 (path->string f))
               (cond [(regexp-match? #rx"woff2" ext) "woff2"]
                     [(regexp-match? #rx"woff"  ext) "woff"]
                     [(regexp-match? #rx"otf"   ext) "opentype"]
                     [else "truetype"]))]))
  (define decls
    (string-append
     (if face (format "--face:\"~a\",serif;" face) "")
     (if fit (format "--fit:~a;" (real->decimal-string fit 3)) "")))
  (cond
    [(and (string=? src "") (string=? decls "")) ""]
    [else (format "\n~a:root{~a}\n" src decls)]))

;; How many leaves to draw. 0 is all of them.
;;
;; The whole First Folio is 990 pages and 864,020 words, and every word is a
;; span carrying its position, its width, both its forms and the identity of
;; every distinctive sort in it. That comes to 79 MB of HTML and takes a
;; browser three and a half minutes to lay out. Neither `--copies 1' nor the
;; old `--pages' touched it -- the first because the apparatus is a small part
;; of the file beside the words themselves, and the second because it only
;; ever truncated the terminal render. 1,200 copies against 1: 79.5 MB against
;; 78.6. The book is the size, not the edition.
;;
;; So the limit belongs here, at the one place that turns pages into a page.
;; The book is still printed whole, still collated whole, and the report and
;; the TEI still describe all of it: this draws the first N leaves of it.

;; ---- seen through a digital medium ----------------------------------------
;;
;; Presentation, not simulation. The TEI records what the press did; a medium
;; records only what stands between the reader and the leaves -- the flatbed
;; scanner, the microfilm camera, the copier, the broken decoder. Nearly every
;; early book anyone actually reads is read through one of these, so the
;; facsimile can be too. Switching medium never touches a count, which is why
;; the pickers live in the masthead beside the copy picker and not in the file.
;;
;; SVG filters rather than a canvas: they travel inside the page the way the
;; stylesheet does, and they cost nothing until a medium is chosen.
(define digital-media
  '(("scan"             . "a flatbed scan")
    ("microfilm"        . "the microfilm")
    ("photocopy"        . "a photocopy of the microfilm")
    ("glitch"           . "a corrupted file")
    ("glitch-light"     . "a corrupted file, lightly")
    ("glitch-faint"     . "a corrupted file, faintly")
    ("scan-glitch-faint" . "a flatbed scan, faintly corrupted")))

(define (digital-picker digital)
  (string-append
   "<label class=\"witpick digipick\">seen through <select id=\"digital\">"
   "<option value=\"\">the leaves themselves</option>"
   (apply string-append
          (for/list ([m (in-list digital-media)])
            (format "<option value=\"~a\"~a>~a</option>"
                    (car m)
                    (if (equal? digital (car m)) " selected" "")
                    (cdr m))))
   "</select></label>"))

;; Faces the reader may have installed, named without being fetched, so the
;; page stays self-contained. Junicode first: it is the face the set widths
;; were calibrated against (see the stylesheet). A wide modern face will draw
;; words past the measure -- that is the face disagreeing with the compositor's
;; positions, and seeing it happen is the point of offering the choice.
(define font-picker
  (string-append
   "<label class=\"witpick fontpick\">drawn in <select id=\"fontpick\">"
   "<option value=\"\">the fount as configured</option>"
   "<option value=\"&quot;Junicode&quot;,serif\">Junicode</option>"
   ;; The fallback stack's own first choice, named so that a page whose
   ;; configured fount is something better can still be compared with it.
   "<option value=\"&quot;Times New Roman&quot;,Times,serif\">Times New Roman</option>"
   "<option value=\"&quot;IM Fell English&quot;,serif\">IM Fell English</option>"
   "<option value=\"&quot;EB Garamond&quot;,serif\">EB Garamond</option>"
   "<option value=\"&quot;Hoefler Text&quot;,serif\">Hoefler Text</option>"
   "<option value=\"Baskerville,serif\">Baskerville</option>"
   "<option value=\"&quot;Iowan Old Style&quot;,serif\">Iowan Old Style</option>"
   "<option value=\"Georgia,serif\">Georgia</option>"
   ;; The monospace pair is the furthest the picker reaches from the type
   ;; being simulated: a fount whose every sort is the same set width is the
   ;; one thing no early house ever owned, and it overruns the compositor's
   ;; positions constantly -- which is the disagreement the picker exists to
   ;; let a reader see.
   "<option value=\"ui-monospace,&quot;SF Mono&quot;,Menlo,Consolas,monospace\">the terminal</option>"
   "<option value=\"&quot;Courier New&quot;,Courier,monospace\">Courier</option>"
   "</select></label>"))

;; The media themselves. Each filter reads the drawn leaf and returns what the
;; apparatus in question would have made of it; the tuning is by eye against
;; the genre it imitates, not against a measured instrument, and says so here
;; rather than pretending otherwise.
(define digital-filter-defs
  (string-append
   "<svg class=\"fxdefs\" width=\"0\" height=\"0\" aria-hidden=\"true\"><defs>"
   ;; The microfilm: bitonal. A steep linear transfer stands in for the
   ;; thresholding of a high-contrast negative, and sparse dark specks for
   ;; the dust photographed along with the page.
   "<filter id=\"hp-microfilm\">"
   "<feColorMatrix in=\"SourceGraphic\" type=\"saturate\" values=\"0\" result=\"g\"/>"
   "<feComponentTransfer in=\"g\" result=\"bw\">"
   "<feFuncR type=\"linear\" slope=\"7\" intercept=\"-2.8\"/>"
   "<feFuncG type=\"linear\" slope=\"7\" intercept=\"-2.8\"/>"
   "<feFuncB type=\"linear\" slope=\"7\" intercept=\"-2.8\"/>"
   "</feComponentTransfer>"
   "<feTurbulence type=\"fractalNoise\" baseFrequency=\"0.7\" numOctaves=\"2\" seed=\"9\" result=\"n\"/>"
   "<feColorMatrix in=\"n\" type=\"matrix\" values=\"0 0 0 0 0  0 0 0 0 0  0 0 0 0 0  6 0 0 0 -3.4\" result=\"sp\"/>"
   "<feFlood flood-color=\"#141210\" result=\"inkf\"/>"
   "<feComposite in=\"inkf\" in2=\"sp\" operator=\"in\" result=\"specks\"/>"
   "<feMerge><feMergeNode in=\"bw\"/><feMergeNode in=\"specks\"/></feMerge>"
   "</filter>"
   ;; The photocopy: grey crushed towards black and white but not to them,
   ;; and toner grain multiplied over everything.
   "<filter id=\"hp-photocopy\">"
   "<feColorMatrix in=\"SourceGraphic\" type=\"saturate\" values=\"0\" result=\"g\"/>"
   "<feComponentTransfer in=\"g\" result=\"hard\">"
   "<feFuncR type=\"linear\" slope=\"2.6\" intercept=\"-0.75\"/>"
   "<feFuncG type=\"linear\" slope=\"2.6\" intercept=\"-0.75\"/>"
   "<feFuncB type=\"linear\" slope=\"2.6\" intercept=\"-0.75\"/>"
   "</feComponentTransfer>"
   "<feTurbulence type=\"fractalNoise\" baseFrequency=\"0.9\" numOctaves=\"2\" seed=\"4\" result=\"n\"/>"
   "<feColorMatrix in=\"n\" type=\"matrix\" values=\"0 0 0 0 .5  0 0 0 0 .5  0 0 0 0 .5  0 0 0 .35 0\" result=\"tone\"/>"
   "<feBlend in=\"hard\" in2=\"tone\" mode=\"multiply\"/>"
   "</filter>"
   ;; The corrupted file: rows displaced by a band-shaped turbulence (the
   ;; tearing), the red channel pulled one way and the rest the other (the
   ;; fringing), and the result quantised to eight levels (the codec).
   "<filter id=\"hp-glitch\" x=\"-4%\" y=\"-4%\" width=\"108%\" height=\"108%\">"
   "<feTurbulence type=\"turbulence\" baseFrequency=\"0.001 0.12\" numOctaves=\"1\" seed=\"5\" result=\"tear\"/>"
   "<feDisplacementMap in=\"SourceGraphic\" in2=\"tear\" scale=\"9\" xChannelSelector=\"R\" yChannelSelector=\"A\" result=\"torn\"/>"
   "<feColorMatrix in=\"torn\" type=\"matrix\" values=\"1 0 0 0 0  0 0 0 0 0  0 0 0 0 0  0 0 0 1 0\" result=\"r\"/>"
   "<feOffset in=\"r\" dx=\"1.6\" dy=\"0\" result=\"roff\"/>"
   "<feColorMatrix in=\"torn\" type=\"matrix\" values=\"0 0 0 0 0  0 1 0 0 0  0 0 1 0 0  0 0 0 1 0\" result=\"gb\"/>"
   "<feOffset in=\"gb\" dx=\"-1.6\" dy=\"0\" result=\"gboff\"/>"
   "<feBlend in=\"roff\" in2=\"gboff\" mode=\"screen\" result=\"split\"/>"
   "<feComponentTransfer in=\"split\">"
   "<feFuncR type=\"discrete\" tableValues=\"0 .14 .29 .43 .57 .71 .86 1\"/>"
   "<feFuncG type=\"discrete\" tableValues=\"0 .14 .29 .43 .57 .71 .86 1\"/>"
   "<feFuncB type=\"discrete\" tableValues=\"0 .14 .29 .43 .57 .71 .86 1\"/>"
   "</feComponentTransfer>"
   "</filter>"
   ;; The same file, corrupted lightly: the tearing shrunk to a shiver, the
   ;; fringing to half a pixel, and the codec left out. The page stays
   ;; readable; the reader only suspects.
   "<filter id=\"hp-glitch-light\" x=\"-2%\" y=\"-2%\" width=\"104%\" height=\"104%\">"
   "<feTurbulence type=\"turbulence\" baseFrequency=\"0.001 0.08\" numOctaves=\"1\" seed=\"11\" result=\"tear\"/>"
   "<feDisplacementMap in=\"SourceGraphic\" in2=\"tear\" scale=\"2.5\" xChannelSelector=\"R\" yChannelSelector=\"A\" result=\"torn\"/>"
   "<feColorMatrix in=\"torn\" type=\"matrix\" values=\"1 0 0 0 0  0 0 0 0 0  0 0 0 0 0  0 0 0 1 0\" result=\"r\"/>"
   "<feOffset in=\"r\" dx=\".5\" dy=\"0\" result=\"roff\"/>"
   "<feColorMatrix in=\"torn\" type=\"matrix\" values=\"0 0 0 0 0  0 1 0 0 0  0 0 1 0 0  0 0 0 1 0\" result=\"gb\"/>"
   "<feOffset in=\"gb\" dx=\"-.5\" dy=\"0\" result=\"gboff\"/>"
   "<feBlend in=\"roff\" in2=\"gboff\" mode=\"screen\"/>"
   "</filter>"
   ;; Fainter still: the displacement under a pixel, the fringing under half
   ;; of one. The eye reads nothing in particular being wrong, which is the
   ;; most a well-kept file ever admits to. Also the corruption half of the
   ;; combined scan medium below, whose scanner optics are plain CSS.
   "<filter id=\"hp-glitch-faint\" x=\"-1%\" y=\"-1%\" width=\"102%\" height=\"102%\">"
   "<feTurbulence type=\"turbulence\" baseFrequency=\"0.001 0.05\" numOctaves=\"1\" seed=\"17\" result=\"tear\"/>"
   "<feDisplacementMap in=\"SourceGraphic\" in2=\"tear\" scale=\"1.2\" xChannelSelector=\"R\" yChannelSelector=\"A\" result=\"torn\"/>"
   "<feColorMatrix in=\"torn\" type=\"matrix\" values=\"1 0 0 0 0  0 0 0 0 0  0 0 0 0 0  0 0 0 1 0\" result=\"r\"/>"
   "<feOffset in=\"r\" dx=\".25\" dy=\"0\" result=\"roff\"/>"
   "<feColorMatrix in=\"torn\" type=\"matrix\" values=\"0 0 0 0 0  0 1 0 0 0  0 0 1 0 0  0 0 0 1 0\" result=\"gb\"/>"
   "<feOffset in=\"gb\" dx=\"-.25\" dy=\"0\" result=\"gboff\"/>"
   "<feBlend in=\"roff\" in2=\"gboff\" mode=\"screen\"/>"
   "</filter>"
   "</defs></svg>\n"))

;; ---- the device -----------------------------------------------------------
;;
;; A printer's or publisher's device at the head of the title-page, which is
;; where McKerrow catalogued hundreds of them. A device was a relief block,
;; type-high and locked into the forme with the type, so unlike the halftone
;; the press cannot print, it belongs on this page -- but the simulation knows
;; nothing of it: no block is inked, worn or counted, and the TEI does not
;; record it. It is drawn on the facsimile the way the pickers change it,
;; which is why it lives here and not in book.rkt.
;;
;; The block takes the room the compositor left: the run of blank lines at
;; the head of the title-page column, never less than two. Set in that room
;; rather than pushed into new room, the page keeps its 38 lines and the PDF
;; keeps one sheet per leaf.

(define (device-data-uri path)
  (define ext (string-downcase
               (bytes->string/utf-8
                (or (path-get-extension (string->path path)) #".png"))))
  (define mime
    (cond [(regexp-match? #rx"svg" ext)  "image/svg+xml"]
          [(regexp-match? #rx"jpe?g" ext) "image/jpeg"]
          [(regexp-match? #rx"webp" ext) "image/webp"]
          [(regexp-match? #rx"gif" ext)  "image/gif"]
          [else "image/png"]))
  (format "data:~a;base64,~a" mime
          (bytes->string/utf-8 (base64-encode (file->bytes path) #""))))

(define empty-tline "<div class=\"tline\"></div>")

;; A device of two lines is a postage stamp; McKerrow's run to a quarter of
;; the page. The aim is a block about two-fifths of the measure wide, so the
;; room it asks for in lines depends on the shape of the block: a long
;; horizontal device wants three lines, a square one wants eight. PNG says
;; its size in its first 24 bytes; any other format gets the middle guess.
;; The room is taken first from the blank lines at the head of the column
;; and the rest from the blank run at its tail, so the column keeps its 38
;; lines and every leaf keeps its one sheet. A page too full to give the
;; room gives what it has, and never less than two lines.
(define DEVICE-WIDTH 0.42)   ; of the measure
(define DEVICE-LINES 5)      ; when the shape cannot be known

(define (png-size path)
  (with-handlers ([exn:fail? (lambda (_) #f)])
    (define bs (call-with-input-file path (lambda (in) (read-bytes 24 in))))
    (and (bytes? bs) (>= (bytes-length bs) 24)
         (equal? (subbytes bs 1 4) #"PNG")
         (cons (integer-bytes->integer bs #f #t 16 20)
               (integer-bytes->integer bs #f #t 20 24)))))

(define (device-lines path measure)
  (define wh (png-size path))
  (cond
    [(not wh) DEVICE-LINES]
    [else (max 2 (min 10 (exact-round (* (/ (cdr wh) (car wh))
                                         DEVICE-WIDTH measure))))]))

(define (inject-device page-html uri path)
  (define col-at (regexp-match-positions #px"<div class=\"col\"[^>]*>" page-html))
  (cond
    [(not col-at) page-html]
    [else
     (define col-tag (substring page-html (car (car col-at)) (cdr (car col-at))))
     (define measure
       (or (let ([m (regexp-match #px"--m:([0-9.]+)" col-tag)])
             (and m (string->number (cadr m))))
           20))
     (define want (device-lines path measure))
     (define start (cdr (car col-at)))
     ;; the extent of the first column, by div depth
     (define col-end
       (let loop ([depth 1] [pos start])
         (define m (regexp-match-positions #px"<div\\b|</div>" page-html pos))
         (cond
           [(not m) (string-length page-html)]
           [else
            (define-values (b e) (values (car (car m)) (cdr (car m))))
            (define d (if (char=? (string-ref page-html (add1 b)) #\/)
                          (sub1 depth) (add1 depth)))
            (if (zero? d) b (loop d e))])))
     (define col (substring page-html start col-end))
     (define lead-m (regexp-match #px"^(?:<div class=\"tline\"></div>)+" col))
     (define lead-run (if lead-m (car lead-m) ""))
     (define n-lead (quotient (string-length lead-run) (string-length empty-tline)))
     (define rest (substring col (string-length lead-run)))
     ;; Blank lines elsewhere in the column -- the white the compositor spun
     ;; the page out with. The direction line stands at the foot, so the
     ;; runs sit between the sections; the device takes from the last of
     ;; them first, which pulls nothing upward but the foot of the page.
     (define n-rest
       (for/sum ([r (in-list (regexp-match-positions*
                              #px"(?:<div class=\"tline\"></div>)+" rest))])
         (quotient (- (cdr r) (car r)) (string-length empty-tline))))
     (define n (max 2 (min want (+ n-lead n-rest))))
     (define from-lead (min n-lead n))
     (define rest*
       (let loop ([s rest] [k (- n from-lead)])
         (cond
           [(zero? k) s]
           [else
            (define runs (regexp-match-positions*
                          #px"(?:<div class=\"tline\"></div>)+" s))
            (cond
              [(null? runs) s]
              [else
               (define r (last runs))
               (define have (quotient (- (cdr r) (car r)) (string-length empty-tline)))
               (define take (min have k))
               (loop (string-append
                      (substring s 0 (- (cdr r) (* take (string-length empty-tline))))
                      (substring s (cdr r)))
                     (- k take))])])))
     (define col*
       (string-append
        (format "<figure class=\"device\" style=\"--dlines:~a\"><img src=\"~a\" alt=\"the device\"></figure>"
                n uri)
        ;; blanks the device did not use stay where they were
        (apply string-append (make-list (- n-lead from-lead) empty-tline))
        rest*))
     (string-append (substring page-html 0 start) col*
                    (substring page-html col-end))]))

(define (tei->html doc #:lede [lede ""] #:witness [witness "copya"]
                   #:face [face #f] #:font-file [font-file #f] #:fit [fit #f]
                   #:digital [digital #f] #:device [device #f]
                   #:ascii? [ascii? #f] #:plates [plates '()]
                   #:pages [page-limit 0])
  (current-witness witness)
  (define root (document-element doc))
  (define hdr (find root 'teiHeader))
  (define title (let ([t (find hdr 'title)]) (if t (text-of t) "A book")))
  ;; The made-up copies, in the order the header lists them. Set before any
  ;; word is rendered, because `word->html' records which copies read which
  ;; way as it goes.
  (define wit-ids
    (for/list ([wtn (in-list (find-all hdr 'witness))])
      (attr wtn '|xml:id| "")))
  (current-witnesses wit-ids)
  (mask-table (box (cons (make-hash) '())))
  (define damage-names
    (let ([tax (for/or ([t (in-list (find-all hdr 'taxonomy))])
                 (and (equal? (attr t '|xml:id|) "hp.damage") t))])
      (if tax
          (for/hash ([c (in-list (kids tax 'category))])
            (values (attr c '|xml:id| "") (text-of (find c 'catDesc))))
          (hash))))
  ;; How many lines the page holds, taken from <note type="measure"> in the
  ;; bibl, which says it in those words. It was being read off <layout>, whose
  ;; wording is the bibliographer's -- "38 ll." -- so the regexp never matched,
  ;; the count fell back to whatever each page happened to carry, and the
  ;; leaves came out six different heights. A book has one page size.
  (define lines-per-page
    (or (for/or ([n (in-list (find-all hdr 'note))])
          (and (equal? (attr n 'type) "measure")
               (let ([m (regexp-match #px"([0-9]+) lines" (text-of n))])
                 (and m (string->number (cadr m))))))
        (let ([n (find hdr 'layout)])
          (and n (let ([m (regexp-match #px"([0-9]+) l" (text-of n))])
                   (and m (string->number (cadr m))))))
        0))
  (define all-pages
    (for/list ([d (in-list (find-all (find root 'body) 'div))]
               #:when (equal? (attr d 'type) "page"))
      d))
  (define pages
    (if (positive? page-limit)
        (take all-pages (min page-limit (length all-pages)))
        all-pages))
  (define drawn-part-of-book?
    (< (length pages) (length all-pages)))
  ;; Bound as openings: a verso and the recto facing it. The first recto has no
  ;; verso before it and stands alone, which is why a book opens on a single
  ;; page and thereafter in pairs.
  ;; Cancels and excisions, keyed by the leaf they concern.
  (define leaf-notes
    (for/fold ([h (hash)])
              ([c (in-list (append (find-all hdr '|hp:cancel|)
                                   (find-all hdr '|hp:excision|)))])
      (cond
        [(equal? (attr c 'at #f)
                 (attr c 'at #f))
         (define at (attr c 'at #f))
         (define from (attr c 'from #f))
         (cond
           [at (hash-set h at
                         (cons "cancel"
                               (format "This leaf was cut out and replaced. ~a. The replacement was printed in ~a, and the leaf was pasted to the stub left behind. McKerrow, p. 223."
                                       (text-of c) (attr c 'printed-in "a half-sheet of its own"))))]
           [from
            (hash-set h (format "~a~a" (attr c 'bound-as "?") (attr c 'leaf "1"))
                      (cons "cut from the last sheet"
                            (format "Printed as leaf ~a of gathering ~a and cut out to be bound here, ~a. McKerrow, p. 158."
                                    (attr c 'leaf "?") (attr c 'from "?")
                                    (if (equal? (attr c 'conjugate "false") "true")
                                        "coming off as a conjugate fold"
                                        "coming off disjunct"))))]
           [else h])]
        [else h])))
  (define device-uri (and device (device-data-uri device)))
  (define rendered
    (for/list ([p (in-list pages)] [i (in-naturals)])
      (cons (regexp-match? #rx"r$" (attr p 'n ""))
            (let ([h (page->html p lines-per-page damage-names leaf-notes)])
              ;; The device stands at the head of the first page drawn, which
              ;; is the title-page whenever the book has one.
              (if (and device-uri (zero? i))
                  (inject-device h device-uri device)
                  h)))))
  ;; ---- the plates ---------------------------------------------------------
  ;; A plate is a picture printed elsewhere and tipped in to face its page:
  ;; the way an engraving reached a book, since the press that set the type
  ;; could not print it. Which page is the plate's is a fact from the file --
  ;; the pages whose copy called for them to open (hp:opens="copy"), in
  ;; order, are the divisions the plates were numbered against -- so nothing
  ;; here guesses at headings. A plate faces its page: before a recto as its
  ;; verso, after a verso as its recto, and the opening pairs them.
  (define opens
    (for/list ([p (in-list pages)] [i (in-naturals)]
               #:when (equal? (attr p '|hp:opens| #f) "copy"))
      i))
  (define (plate-leaf pl facing-sig side)
    (define uri (device-data-uri (vector-ref pl 2)))
    (define alt (vector-ref pl 1))
    (format (string-append
             "<div class=\"leaf plate tipped ~a\" style=\"--m:21.000;--cols:1;--lines:~a\">"
             "<div class=\"unit\"><span data-unit=\"leaf\">plate, facing sig. ~a "
             "(not part of the simulation)</span></div>"
             "<div class=\"typepage\"><figure class=\"tipped-fig\">"
             "<img src=\"~a\" alt=\"~a\"><figcaption>~a</figcaption></figure></div></div>")
            side (max 1 lines-per-page) (esc facing-sig) uri (esc alt) (esc alt)))
  (define rendered*
    (cond
      [(null? plates) rendered]
      [else
       (define by-page
         (for/fold ([h (hash)]) ([pl (in-list plates)])
           (define ord (vector-ref pl 0))
           (if (< ord (length opens))
               (hash-update h (list-ref opens ord) (lambda (xs) (append xs (list pl))) '())
               h)))
       (apply append
              (for/list ([r (in-list rendered)] [p (in-list pages)] [i (in-naturals)])
                (define pls (hash-ref by-page i '()))
                (define sig (attr p 'n ""))
                (cond
                  [(null? pls) (list r)]
                  [(car r)   ; a recto: the plates stand before it as versos
                   (append (for/list ([pl (in-list pls)]) (cons #f (plate-leaf pl sig "verso")))
                           (list r))]
                  [else      ; a verso: the plates follow it as rectos
                   (cons r (for/list ([pl (in-list pls)]) (cons #t (plate-leaf pl sig "recto"))))])))]))
  (define body
    (let loop ([ps rendered*] [out '()])
      (cond
        [(null? ps) (apply string-append (reverse out))]
        [(and (not (car (car ps))) (pair? (cdr ps)) (car (cadr ps)))
         (loop (cddr ps)
               (cons (format "<div class=\"opening\">~a~a</div>"
                             (cdr (car ps)) (cdr (cadr ps)))
                     out))]
        [else
         (loop (cdr ps)
               (cons (format "<div class=\"opening\">~a</div>" (cdr (car ps)))
                     out))])))
  (string-append
   "<!doctype html>\n"
   ;; The medium chosen on the command line is on the root before any script
   ;; runs, so the page never flashes bare leaves at a reader who asked for
   ;; the microfilm. The ascii noise rides the same way, beside it.
   (format "<html lang=\"en\"~a~a>"
           (if digital (format " data-digital=\"~a\"" digital) "")
           (if ascii? " data-ascii=\"\"" ""))
   "<head><meta charset=\"utf-8\">\n"
   "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
   "<title>" (esc title) "</title><style>" (facsimile-stylesheet)
   (font-css face font-file fit)
   (page-css hdr)
   "</style></head>\n<body>\n"
   digital-filter-defs
   ;; A masthead that stays put, because in a book of sixty leaves the title and
   ;; the collation are wanted at the foot as much as at the head.
   "<header class=\"masthead\"><div class=\"mh\">"
   "<h1>" (esc title) "</h1>"
   ;; A part-drawn facsimile has to say so on its face. Every count in the
   ;; description, the evidence and the copies is over the WHOLE book -- it was
   ;; printed and collated entire -- and a reader who scrolled to the end of
   ;; forty leaves and found the book stopping there would draw the wrong
   ;; conclusion from every one of them.
   (if (string=? lede "") "" (format "<p class=\"lede\">~a</p>" (esc lede)))
   (if drawn-part-of-book?
       (format (string-append
                "<p class=\"lede partial\"><strong>Showing the first ~a leaves "
                "of ~a.</strong> The whole book was printed and collated: the "
                "description, the evidence and the copies below count all ~a. "
                "Only the drawing of the leaves is cut short, because the "
                "whole of this book is ~a leaves of type and no browser will "
                "lay that out quickly.</p>")
               (length pages) (length all-pages) (length all-pages)
               (length all-pages))
       "")
   "</div><nav class=\"views\" id=\"views\">"
   "<button data-view=\"book\" class=\"on\">The book</button>"
   "<button data-view=\"makeup\">The make-up</button>"
   "<button data-view=\"evidence\">The evidence</button>"
   "<button data-view=\"copies\">The copies</button>"
   "</nav>"
   ;; Which copy the book is being shown in.
   ;;
   ;; Until now the page could only be one side of every division: it took the
   ;; first reading of every apparatus, which is the uncorrected state of every
   ;; forme at once, and no copy in the warehouse reads that way. A press
   ;; variant divides the edition, and with 1,200 copies there are as many
   ;; different books as there are combinations of corrected formes. The file
   ;; already holds all of them; this is how you look at one.
   ;; The pickers change how the leaves are looked at, never what the file
   ;; records: which copy is open, what medium stands between the reader and
   ;; the page, and what face the glyphs are drawn in. All three are the
   ;; reader's business, so they live here and not in the TEI.
   "<div class=\"pickers\">"
   (if (< (length wit-ids) 2)
       ""
       (string-append
        "<label class=\"witpick\">copy <select id=\"witness\">"
        (apply string-append
               (for/list ([c (in-list wit-ids)])
                 (format "<option value=\"~a\"~a>~a</option>"
                         (esc c) (if (string=? c witness) " selected" "")
                         (esc c))))
        "</select></label>"))
   (digital-picker digital)
   font-picker
   "</div>"
   "</header>\n"
   (format "<div class=\"wrap\"~a>\n" (leaf-vars hdr))

   ;; ---- the book -------------------------------------------------------
   "<section class=\"view on\" data-view=\"book\">"
   (map->html pages)
   (key->html hdr)
   UNIT-KEY
   body
   "</section>\n"

   ;; ---- the make-up ----------------------------------------------------
   "<section class=\"view\" data-view=\"makeup\">"
   "<h2>How the book is put together</h2>"
   (quires->html pages leaf-notes)
   (description->html hdr)
   "</section>\n"

   ;; ---- the evidence ---------------------------------------------------
   "<section class=\"view\" data-view=\"evidence\">"
   (statistics->html hdr)
   "</section>\n"

   ;; ---- the copies -----------------------------------------------------
   "<section class=\"view\" data-view=\"copies\">"
   "<h2>The copies made up from the heaps</h2>"
   (witnesses->html hdr)
   "</section>\n"

   "</div>\n<script>"
   ;; The apparatus, in the compact form the switcher needs: the copies in
   ;; order, and one division pattern per distinct press variant rather than
   ;; one per altered word. On this Folio that is a few hundred patterns
   ;; against many thousands of words, because every word altered in one forme
   ;; divides the edition identically.
   (format "window.HP_COPIES=~a;window.HP_MASKS=~a;\n"
           (json-array wit-ids)
           (json-array (masks-in-order)))
   (file->string facsimile-js) "</script>\n"
   "</body></html>\n"))

;; A JSON array of strings, which is all the page needs and avoids a
;; dependency for it.
(define (json-array xs)
  (string-append
   "["
   (string-join
    (for/list ([x (in-list xs)])
      (string-append "\"" (regexp-replace* #rx"[\\\"]" x "\\\\&") "\""))
    ",")
   "]"))

(define (tei-file->html path #:lede [lede ""] #:witness [witness "copya"]
                        #:face [face #f] #:font-file [font-file #f] #:fit [fit #f]
                        #:digital [digital #f] #:device [device #f]
                        #:ascii? [ascii? #f] #:plates [plates '()]
                        #:pages [pages 0])
  (tei->html (read-xml (open-input-string (file->string path)))
             #:lede lede #:witness witness
             #:face face #:font-file font-file #:fit fit
             #:digital digital #:device device #:ascii? ascii?
             #:plates plates #:pages pages))

;; The stylesheet as it is actually served: the hand-written layout, plus the
;; departure marks generated from the vocabulary. Both renderings use this, and
;; the XSLT path writes it out beside its HTML rather than copying the raw file
;; -- which would leave every departure on that page unmarked.
(define (facsimile-stylesheet)
  (string-append (file->string facsimile-css) "\n\n" (deviation-css) "\n"))

(define (facsimile-script) (file->string facsimile-js))

(provide facsimile-stylesheet facsimile-script)

(module+ test
  (require rackunit racket/runtime-path "book.rkt" "tei.rkt" "imposition.rkt")

  (define b (set-book (make-house #:fmt QUARTO #:seed 1623)
                      "King. And can you by no drift of conference\nGet from him why he puts on this confusion?\n"))
  (define x (book->tei b))
  (define html (tei->html (read-xml (open-input-string x))))

  (check-true (regexp-match? #px"<!doctype html>" html))
  (check-false (regexp-match? #px"src=\"https?:" html) "self-contained")

  ;; Everything the facsimile shows has to have come out of the file. If any of
  ;; these is missing, the TEI was incomplete and the old renderer was quietly
  ;; supplying the difference -- which is exactly the failure this replaces.
  (check-true (regexp-match? #px"class=\"leaf plate" html) "pages")
  (check-true (regexp-match? #px"class=\"tline\"" html) "type lines")
  (check-true (regexp-match? #px"class=\"w[ \"]" html) "words")
  (check-true (regexp-match? #px"--x:" html) "at computed positions")
  (check-true (regexp-match? #px"data-leaf=" html) "leaf and sheet grouping")
  (check-true (regexp-match? #px"Bibliographical description" html) "the description")
  (check-true (regexp-match? #px"What the run came to" html) "the statistics")
  (check-true (regexp-match? #px"Departures from copy" html) "the key")

  ;; The viewing pickers and the filters they select between are part of the
  ;; page, not fetched -- the self-containment check above already holds them
  ;; to that.
  (check-true (regexp-match? #px"id=\"digital\"" html) "the medium picker")
  (check-true (regexp-match? #px"id=\"fontpick\"" html) "the face picker")
  (check-true (regexp-match? #px"hp-microfilm" html) "the filters travel with the page")
  (check-true (regexp-match? #px"data-digital=\"glitch\""
                             (tei->html (read-xml (open-input-string x))
                                        #:digital "glitch"))
              "the medium chosen at the command line is on the root")

  ;; Printing is the stylesheet's business, so the page must carry the print
  ;; rules and the blank-leaf omission with it wherever it goes.
  (check-true (regexp-match? #px"@media print" html) "the print stylesheet")
  (check-true (regexp-match? #px"\\.leaf\\.blankleaf \\{ display: none" html)
              "blank leaves are left out of print")

  ;; The ascii noise: on the root when asked for, so the stylesheet's margin
  ;; scatter and the type page's re-papering both take effect at once.
  (check-true (regexp-match? #px"<html[^>]*data-ascii"
                             (tei->html (read-xml (open-input-string x))
                                        #:ascii? #t))
              "the noise is stamped on the root")
  (check-false (regexp-match? #px"<html[^>]*data-ascii" html) "and absent unasked")

  ;; Plates go to the pages whose copy opened them; a book whose copy opened
  ;; none has nowhere to tip one in, and says nothing.
  (check-false (regexp-match? #px"leaf plate tipped"
                              (tei->html (read-xml (open-input-string x))
                                         #:plates (list (vector 0 "a cut" "nowhere.png"))))
               "no division, no plate")

  ;; The device: absent unless asked for, embedded when it is.
  (check-false (regexp-match? #px"class=\"device\"" html) "no device unasked")
  (let ([dev (make-temporary-file "hpdev~a.png")])
    (call-with-output-file dev #:exists 'truncate
      (lambda (o) (write-bytes #"png-bytes-stand-in" o)))
    (check-true (regexp-match? #px"class=\"device\" style=\"--dlines:[0-9]+\"><img src=\"data:image/png;base64,"
                               (tei->html (read-xml (open-input-string x))
                                          #:device (path->string dev)))
                "the device is set at the head of the first page, embedded")
    (delete-file dev))

  ;; The key is generated from the declared taxonomy, so it must name a
  ;; category that only exists there.
  (check-true (regexp-match? #px"dev-divided" html)
              "the key is built from the taxonomy, not hand-written")

  ;; A rate over an empty denominator is not shown as a number. Asserted as
  ;; the correspondence rather than against a category, because which measures
  ;; apply depends on whether the sample is verse -- and a table that turned
  ;; "cannot arise here" into 0.00 would be discarding the one thing that makes
  ;; the zero readable.
  (check-equal? (length (regexp-match* #px"cannot arise here" html))
                (length (regexp-match* #px"hp:applicable=\"false\"" x))
                "every inapplicable measure in the file says so in the table"))
