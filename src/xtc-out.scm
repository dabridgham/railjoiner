;;; xtc-out.scm - a layout written as an XTrackCAD .xtc file, so that people
;;; using XTrackCAD can take part. Pure Scheme, no UI.
;;;
;;; Each module goes on a layer of its own, marked as a module layer as
;;; XTrackCAD's Import Module makes them, so it moves as one there too. Track is
;;; written where it stands in the layout, linked to the track it meets, also
;;; across modules. Each section's outline is drawn as table edges, with the
;;; module's name and owner on it, and the venue goes on a layer of its own.
;;;
;;; XTrackCAD rebuilds straights, curves, Cornu and Bezier curves from their
;;; ends, so those are written from the model. Turnouts, drawings and signals
;;; hold their shapes in their own coordinates, so an imported one is written
;;; from its xtc-source lines with only its place, turn and links changed.
;;;
;;; XTrackCAD is GPL; nothing here is derived from its code. See
;;; docs/xtrkcad-format.md.

(module rj-xtc-out
  (layout->xtc export-layout-xtc module->xtc export-module-xtc xtc-number)

(import scheme (chicken base) (chicken format) (chicken string) (chicken io)
        (chicken sort) (chicken pathname) (chicken platform)
        rj-sexp rj-node rj-geometry rj-model rj-xtc rj-layout rj-venue rj-print)

;;; --- text -----------------------------------------------------------------

;; A number as XTrackCAD writes one, with six decimals.
(define (xtc-number v)
  (let* ((n (inexact->exact (round (* (exact->inexact v) 1e6))))
         (a (abs n))
         (frac (number->string (remainder a 1000000))))
    (string-append (if (< n 0) "-" "")
                   (number->string (quotient a 1000000)) "."
                   (make-string (- 6 (string-length frac)) #\0) frac)))

(define (nums . vs) (string-intersperse (map xtc-number vs) " "))

(define (quoted s)
  (string-append "\"" (string-translate* s '(("\"" . "\"\""))) "\""))

;; Text in a Z record also escapes backslashes, newlines and tabs.
(define (text-quoted s)
  (quoted (string-translate* s '(("\\" . "\\\\") ("\n" . "\\n") ("\t" . "\\t")))))

(define (field-number f i) (decimal->number (list-ref f i)))

(define (tag-of line) (let ((f (raw-fields line))) (if (pair? f) (car f) "")))

;;; --- placing --------------------------------------------------------------

(define (wrap360 a) (- a (* 360.0 (floor (/ a 360.0)))))

;; Where a place puts things: a point, and a compass angle.
(define (placer at turn shift)
  (cons (lambda (p) (let ((q (world at turn p))) (list (+ (car q) (car shift)) (+ (cadr q) (cadr shift)))))
        (lambda (a) (wrap360 (+ a turn)))))

(define track-kinds '(straight curve cornu bezier turnout turntable))

(define (section-items m kinds)
  (mapcat (lambda (s) (keep (lambda (x) (and (pair? x) (memq (car x) kinds))) (cdr s)))
          (module-sections m)))

;;; --- ends -----------------------------------------------------------------

(define default-end-tail "0 0.0 0.0 0.0 0.0 0 0 0 0.000000 ")

;; What follows the angle in the nth end line of the item's source, which
;; holds elevations; or the usual tail, with the end's elevation last.
(define (end-tail item n e)
  (let* ((src (args item 'xtc-source))
         (ends (keep (lambda (l) (member (tag-of l) '("T4" "E4" "T" "E"))) (if (pair? src) src '()))))
    ;; An old T or E end line has no elevations to keep.
    (if (and (< n (length ends)) (member (tag-of (list-ref ends n)) '("T4" "E4")))
        (let* ((f (raw-fields (list-ref ends n)))
               (skip (if (string=? (car f) "T4") 5 4)))
          (string-append (string-intersperse (list-tail f skip) " ") " "))
        ;; Heights go to XTrackCAD as heights set at every end of a track
        ;; that has any, so it keeps them as they are.
        (let ((z (value e 'elevation 0.0))
              (any (pair? (keep (lambda (x) (not (= (value x 'elevation 0.0) 0.0)))
                                (entries item 'end)))))
          (if (not any)
              default-end-tail
              (let ((h (xtc-number z)))
                (string-append "1 0.000000 0.000000 " h " " h " 0 1 0 " h " ")))))))

;; Each end of a track item as an indented line, linked where links says.
(define (end-lines item place links)
  (let loop ((es (entries item 'end)) (n 0) (out '()))
    (if (null? es)
        (reverse out)
        (let* ((e (car es))
               (p ((car place) (args e 'pos)))
               (a ((cdr place) (value e 'angle)))
               (to (links n)))
          (loop (cdr es) (+ n 1)
                (cons (string-append
                       "\t" (if to (sprintf "T4 ~a " to) "E4 ")
                       (nums (car p) (cadr p) a) " " (end-tail item n e))
                      out))))))

;; A curve's end lines in the order XTrackCAD needs: a CURVE keeps no sweep, so
;; it is taken clockwise from the first end to the second. The first end then
;; faces back along that sweep, a quarter turn less than its bearing from the
;; centre. Curves drawn here list their ends the other way round, and those
;; would show as the rest of the circle.
(define (clockwise-ends item lines)
  (let ((es (entries item 'end)) (c (args item 'center)))
    (if (not (= (length es) 2))
        lines
        (let* ((p (args (car es) 'pos))
               (from-centre (/ (* 180.0 (atan (- (car p) (car c)) (- (cadr p) (cadr c)))) pi))
               (off (wrap360 (- (value (car es) 'angle) from-centre))))
          (if (< off 180.0) (reverse lines) lines)))))

;;; --- track ----------------------------------------------------------------

;; The scale of the module being written, for items that do not say.
(define module-scale (make-parameter "N"))

;; An item's scale: its own, that of the record it came from, or its module's.
(define (item-scale item)
  (or (value item 'scale #f)
      (let ((src (args item 'xtc-source)))
        (and (pair? src)
             (let ((f (raw-fields (car src))))
               (and (> (length f) 7) (not (member (car f) '("DRAW" "TABLEEDGE" "TEXT" "SIGNAL")))
                    (list-ref f 6)))))
      (module-scale)))

;; The options and visibility fields of an imported item, else the usual ones.
(define (header-flags item)
  (let ((src (args item 'xtc-source)))
    (if (pair? src)
        (let ((f (raw-fields (car src))))
          (if (> (length f) 7) (cons (list-ref f 3) (list-ref f 7)) (cons "0" "2")))
        (cons "0" "2"))))

(define (track-header tag index layer item)
  (let ((fl (header-flags item)))
    (sprintf "~a ~a ~a ~a 0 0 ~a ~a" tag index layer (car fl) (item-scale item) (cdr fl))))

;; The body of an imported record without its end lines, which are written
;; afresh, and without the closing line. keep? picks the other lines kept.
(define (source-body item keep?)
  (keep (lambda (l) (let ((t (tag-of l)))
                      (and (not (member t '("T4" "E4" "T" "E" "END$SEGS" "END"))) (keep? t))))
        (cdr (args item 'xtc-source))))

(define (track-record item index layer place links)
  (let* ((ends (let ((l (end-lines item place links)))
                 (if (eq? (car item) 'curve) (clockwise-ends item l) l)))
         (pt (car place)) (turn (cdr place))
         (src (args item 'xtc-source)))
    (append
     (case (car item)
       ((straight)
        (list (string-append (track-header "STRAIGHT" index layer item) " 0.000000 0.000000")))
       ((curve)
        (let ((c (pt (args item 'center))))
          (list (string-append (track-header "CURVE" index layer item) " "
                               (nums (car c) (cadr c)) " 0 " (xtc-number (abs (value item 'radius)))
                               " " (number->string (inexact->exact (round (value item 'helix 0.0))))
                               " 0.000000 0.000000"))))
       ((cornu)
        (list (string-append
               (track-header "CORNU" index layer item)
               (apply string-append
                      (map (lambda (e)
                             (let* ((p (pt (args e 'pos)))
                                    (r (value e 'radius 0.0))
                                    (c (if (and (entry e 'center) (not (= r 0.0)))
                                           (pt (args e 'center))
                                           '(0.0 0.0))))
                               (string-append " " (nums (car p) (cadr p) (turn (value e 'angle))
                                                        (abs r) (car c) (cadr c)))))
                           (entries item 'end))))))
       ((bezier)
        ;; XTrackCAD rebuilds the curve from its four control points.
        (let ((ctl (map pt (args item 'control)))
              (f (if (pair? src) (raw-fields (car src)) #f)))
          (list (sprintf "BEZIER ~a ~a ~a ~a ~a ~a ~a ~a 0 0.000000 0.000000"
                         index layer (if f (list-ref f 3) "0") (if f (list-ref f 4) "0")
                         (if f (list-ref f 5) "0.000000") (item-scale item) (if f (list-ref f 7) "2")
                         (string-intersperse (map (lambda (q) (nums (car q) (cadr q))) ctl) " ")))))
       ((turnout)
        (let ((o (pt (args item 'origin))) (a (turn (value item 'angle))))
          (if (pair? src)
              (cons (string-intersperse
                     (with-fields (raw-fields (car src))
                                  (list (cons 1 (number->string index))
                                        (cons 2 (number->string layer))
                                        (cons 8 (xtc-number (car o)))
                                        (cons 9 (xtc-number (cadr o)))
                                        (cons 11 (xtc-number a))))
                     " ")
                    '())
              (list (string-append (track-header "TURNOUT" index layer item) " "
                                   (nums (car o) (cadr o)) " 0 " (xtc-number a) " "
                                   (quoted (string-intersperse (args item 'title) "\t")))))))
       ((turntable)
        (let ((c (pt (args item 'center))))
          (list (string-append (track-header "TURNTABLE" index layer item) " "
                               (nums (car c) (cadr c)) " 0 " (xtc-number (value item 'radius)) " 0")))))
     ends
     (if (eq? (car item) 'turnout)
         (if (pair? src)
             (source-body item (lambda (t) #t))
             (append (list "\tD 0.000000 0.000000")
                     (map (lambda (p) (string-append "\tP " (quoted (cadr p)) " "
                                                     (string-intersperse (map number->string (cddr p)) " ")))
                          (entries item 'path))
                     (geometry-lines (args item 'geometry) #t)))
         '())
     (list "\tEND$SEGS"))))

;; Shapes as segment lines. Track shapes are written as track only for turnouts.
(define (geometry-lines shapes track?)
  (mapcat
   (lambda (g0)
     (let* ((g (shape-body g0))
            ;; A shape's own colour; a fill with none known, from before
            ;; colours were kept, is light grey, as most parameter files
            ;; colour roofs, rather than black.
            (c (cond ((shape-colour g0) => colour-number)
                     ((memq (car g) '(filled-polygon disc)) 14737632)
                     (else 0)))
            ;; Width in inches, as XTrackCAD keeps it; 0 is the finest line.
            (w (xtc-number (or (shape-width g0) 0.0))))
     (case (car g)
       ((track-line line table-edge benchwork dimension)
        (let ((v (cdr g)))
          (if (and track? (eq? (car g) 'track-line))
              (list (string-append "\tS 0 0.000000 " (apply nums v)))
              ;; Benchwork and dimensions end with a kind or size, 0 the plain one.
              (list (sprintf "\t~a ~a ~a ~a 0 ~a 0~a"
                             (case (car g) ((table-edge) "Q3") ((benchwork) "B3")
                                   ((dimension) "M3") (else "L3"))
                             c w (nums (car v) (cadr v)) (nums (caddr v) (cadddr v))
                             (if (memq (car g) '(benchwork dimension)) " 0" ""))))))
       ((track-arc arc)
        (let ((v (cdr g)))
          (if (and track? (eq? (car g) 'track-arc))
              (list (string-append "\tC 0 0.000000 " (apply nums v)))
              (list (sprintf "\tA3 ~a ~a ~a ~a 0 ~a" c w (xtc-number (car v))
                             (nums (cadr v) (caddr v)) (nums (cadddr v) (list-ref v 4)))))))
       ((polygon filled-polygon)
        (cons (sprintf "\t~a ~a ~a ~a 0" (if (eq? (car g) 'polygon) "Y4" "F4") c w (length (cdr g)))
              (map (lambda (p) (sprintf "\t\t~a 0" (nums (car p) (cadr p)))) (cdr g))))
       ((disc) (list (sprintf "\tG3 ~a ~a ~a 0" c w (apply nums (cdr g)))))
       ((bezier) (list (sprintf "\tH3 ~a ~a ~a" c w (apply nums (cdr g)))))
       ((text)
        (let ((v (cdr g)))
          (list (sprintf "\tZ ~a ~a 0 ~a ~a" c (nums (car v) (cadr v) (caddr v))
                         (xtc-number (cadddr v)) (text-quoted (list-ref v 4))))))
       (else '()))))
   (if (pair? shapes) shapes '())))

;; "#rrggbb" as XTrackCAD's colour number.
(define (colour-number text)
  (or (and (= (string-length text) 7) (string->number (substring text 1 7) 16)) 0))

;;; --- drawings -------------------------------------------------------------

;; An imported drawing, turned and moved by its header alone, since its shapes
;; are in its own coordinates. Table edges and benchwork are left out where
;; the module's outline is drawn instead; a drawing left empty is dropped. One
;; with no lines of its own is written from its shapes: a structure placed
;; from a library, which has a title, as a STRUCTURE record, so XTrackCAD
;; knows the part, and anything else as a DRAW.
(define (drawing-record item index layer place outlined)
  (let ((src (args item 'xtc-source)))
   (if (not (pair? src))
    (let ((body (geometry-lines (args item 'geometry) #f)))
      (and (pair? body)
           (let ((o ((car place) (args item 'origin)))
                 (a ((cdr place) (value item 'angle)))
                 (title (args item 'title)))
             (if (pair? title)
                 (append (list (string-append (track-header "STRUCTURE" index layer item) " "
                                              (nums (car o) (cadr o)) " 0 " (xtc-number a) " "
                                              (quoted (string-intersperse title "\t")))
                               "\tD 0.000000 0.000000")
                         body (list "\tEND$SEGS"))
                 (append (list (sprintf "DRAW ~a ~a 0 0 0 ~a 0 ~a" index layer
                                        (nums (car o) (cadr o)) (xtc-number a)))
                         body (list "\tEND$SEGS"))))))
    (if (equal? (tag-of (car src)) "TABLEEDGE")
     ;; An old one-line table edge: left out where an outline replaces it.
     (and (not outlined)
          (let* ((f (raw-fields (car src)))
                 (a ((car place) (list (field-number f 6) (field-number f 7))))
                 (b ((car place) (list (field-number f 9) (field-number f 10)))))
            (list (string-intersperse
                   (with-fields f (list (cons 1 (number->string index)) (cons 2 (number->string layer))
                                        (cons 6 (xtc-number (car a))) (cons 7 (xtc-number (cadr a)))
                                        (cons 9 (xtc-number (car b))) (cons 10 (xtc-number (cadr b)))))
                   " "))))
    (if (equal? (tag-of (car src)) "TEXT")
     ;; An old one-line label, moved and turned.
     (let* ((f (raw-fields (car src)))
            (p ((car place) (list (field-number f 6) (field-number f 7)))))
       (list (string-intersperse
              (with-fields f (list (cons 1 (number->string index)) (cons 2 (number->string layer))
                                   (cons 6 (xtc-number (car p))) (cons 7 (xtc-number (cadr p)))
                                   (cons 8 (xtc-number ((cdr place) (field-number f 8))))))
              " ")))
    (and (pair? src)
         (let* ((f (raw-fields (car src)))
                (tag (car f))
                (body (keep (lambda (l)
                              (let ((t (tag-of l)))
                                (not (or (member t '("END$SEGS" "END"))
                                         (and outlined (member t '("Q3" "B3")))))))
                            (cdr src))))
           (and (pair? body)
                (cond
                 ((string=? tag "DRAW")
                  (let ((o ((car place) (list (field-number f 6) (field-number f 7))))
                        (a ((cdr place) (field-number f 9))))
                    (append
                     (list (string-intersperse
                            (with-fields f (list (cons 1 (number->string index))
                                                 (cons 2 (number->string layer))
                                                 (cons 6 (xtc-number (car o)))
                                                 (cons 7 (xtc-number (cadr o)))
                                                 (cons 9 (xtc-number a))))
                            " "))
                     body (list "\tEND$SEGS"))))
                 ((string=? tag "STRUCTURE")
                  (let* ((ai 11)
                         (o ((car place) (list (field-number f 8) (field-number f 9))))
                         (a ((cdr place) (field-number f ai))))
                    (append
                     (list (string-intersperse
                            (with-fields f (list (cons 1 (number->string index))
                                                 (cons 2 (number->string layer))
                                                 (cons 8 (xtc-number (car o)))
                                                 (cons 9 (xtc-number (cadr o)))
                                                 (cons ai (xtc-number a))))
                            " "))
                     body (list "\tEND$SEGS"))))
                 ((string=? tag "BZRLIN")
                  ;; Rebuilt from its control points, so its arcs are not kept.
                  (let ((ctl (map (lambda (i) ((car place) (list (field-number f i) (field-number f (+ i 1)))))
                                  '(8 10 12 14))))
                    (list (string-intersperse
                           (with-fields f (append (list (cons 1 (number->string index))
                                                        (cons 2 (number->string layer)))
                                                  (concat
                                                         (map (lambda (q i)
                                                                (list (cons i (xtc-number (car q)))
                                                                      (cons (+ i 1) (xtc-number (cadr q)))))
                                                              ctl '(8 10 12 14)))))
                           " ")
                          "\tEND$SEGS")))
                 (else #f))))))))))

;; An imported item with its lines in version 12's form, to be written into a
;; file of that version, or changed: the records below count its fields so.
(define (modern-item item version)
  (let ((src (args item 'xtc-source)))
    (if (or (>= version 12) (not (pair? src)))
        item
        (apply set-entry item 'xtc-source (modern-lines src version)))))

;; The version of the file a module's items came from.
(define (source-version m) (header-version (args m 'xtc-header)))

(define (signal-record item index layer place)
  (let ((src (args item 'xtc-source)))
    (and (pair? src)
         (let ((f (raw-fields (car src)))
               (p ((car place) (args item 'pos))))
           (cons (string-intersperse
                  (with-fields f (list (cons 1 (number->string index))
                                       (cons 2 (number->string layer))
                                       (cons 5 (xtc-number (car p)))
                                       (cons 6 (xtc-number (cadr p)))
                                       (cons 7 (xtc-number ((cdr place) (value item 'angle))))))
                  " ")
                 (cdr src))))))

;; A DRAW record as one for each shape in it, a list of records, the first
;; under its own index. XTrackCAD keeps one shape to a DRAW: of several in one
;; whose origin is 0,0 it moves and turns only the first. An empty one is
;; dropped. Any other record is left whole.
(define (one-shape-each record new-index!)
  (cond
   ((or (null? record) (not (equal? (tag-of (car record)) "DRAW"))
        (pair? (keep (lambda (l) (member (tag-of l) '("SUBSEGS" "SUBSEND"))) record)))
    (list record))
   (else
    (let* ((f (raw-fields (car record)))
           (body (keep (lambda (l) (not (member (tag-of l) '("END$SEGS" "END")))) (cdr record)))
           (end (last-of record))
           ;; A shape's line starts with its letter; a polygon's points follow it.
           (starts? (lambda (l) (let ((t (tag-of l)))
                                  (and (> (string-length t) 0) (char-alphabetic? (string-ref t 0))))))
           (shapes (let loop ((l body) (out '()))
                     (cond ((null? l) (reverse (map reverse out)))
                           ((or (null? out) (starts? (car l))) (loop (cdr l) (cons (list (car l)) out)))
                           (else (loop (cdr l) (cons (cons (car l) (car out)) (cdr out))))))))
      (let loop ((l shapes) (header (car record)) (out '()))
        (if (null? l)
            (reverse out)
            (loop (cdr l)
                  (if (null? (cdr l))
                      header
                      (string-intersperse
                       (with-fields f (list (cons 1 (number->string (new-index!))))) " "))
                  (cons (append (list header) (car l) (list end)) out))))))))

;; A closed outline drawn as table edges.
(define (outline-record index layer pts)
  (append
   (list (sprintf "DRAW ~a ~a 0 0 0 0.000000 0.000000 0 0.000000" index layer))
   (let loop ((l pts) (out '()))
     (if (null? l)
         (reverse out)
         (let ((a (car l)) (b (if (null? (cdr l)) (car pts) (cadr l))))
           (loop (cdr l)
                 (if (< (dist a b) 1e-6)
                     out
                     (cons (sprintf "\tQ3 0 0.125000 ~a 0 ~a 0"
                                    (nums (car a) (cadr a)) (nums (car b) (cadr b)))
                           out))))))
   (list "\tEND$SEGS")))

;; Lines, dashed for the boundary of a space.
(define (lines-record index layer pts dashed)
  (append
   (list (sprintf "DRAW ~a ~a ~a 0 0 0.000000 0.000000 0 0.000000" index layer (if dashed 1 0)))
   (let loop ((l pts) (out '()))
     (if (or (null? l) (null? (cdr l)))
         (reverse out)
         (loop (cdr l)
               (cons (sprintf "\tL3 0 0.000000 ~a 0 ~a 0"
                              (nums (car (car l)) (cadr (car l)))
                              (nums (car (cadr l)) (cadr (cadr l))))
                     out))))
   (list "\tEND$SEGS")))

;; Text centred on at, turned by angle (degrees anticlockwise from +x, as the
;; print's labels are), height inches tall. XTrackCAD places text by the start
;; of its baseline, sizes it in points and turns it clockwise.
(define (text-record index layer at angle height text)
  (let* ((s (text-start at angle height text))
         (x (car s)) (y (cadr s)))
    (list (sprintf "DRAW ~a ~a 0 0 0 0.000000 0.000000 0 0.000000" index layer)
          (sprintf "\tZ 0 ~a ~a 0 ~a ~a" (nums x y) (xtc-number (wrap360 (- angle)))
                   (xtc-number (* 72.0 height)) (text-quoted text))
          "\tEND$SEGS")))

;;; --- a module -------------------------------------------------------------
;;;
;;; A module imported from XTrackCAD and not edited goes back out as it came
;;; in: each unedited item is written from its own lines under its own index,
;;; in index order, under the file's own header. Only an end whose link has
;;; changed is written afresh. Edited and new items are written from the model.

;; An imported record with its index set, and each end line kept unless its
;; link no longer matches; changed ones are written from the model.
(define (verbatim-record item index links fresh-end)
  (let* ((src (args item 'xtc-source))
         (f (raw-fields (car src)))
         (head (if (equal? (list-ref f 1) (number->string index))
                   (car src)
                   (string-intersperse (with-fields f (list (cons 1 (number->string index)))) " ")))
         (n -1))
    (cons head
          (map (lambda (l)
                 (let ((t (tag-of l)))
                   (if (member t '("T4" "E4" "T" "E"))
                       (begin
                         (set! n (+ n 1))
                         (let ((to (links n)))
                           (if (if (member t '("T4" "T"))
                                   (and to (equal? (cadr (raw-fields l)) (number->string to)))
                                   (not to))
                               l
                               (fresh-end n))))
                       l)))
               (cdr src)))))

;; Every section's outline, and the outline of each hole in it.
(define (section-shapes m)
  (let ((sk (entry m 'sketch)))
    (mapcat (lambda (sec) (cons (section-polygon sk sec) (section-holes sk sec)))
            (module-sections m))))

;; Every point a module draws, to size and place it.
(define (module-points m)
  (append
   (mapcat (lambda (sec) (section-polygon (entry m 'sketch) sec)) (module-sections m))
   (mapcat (lambda (it) (mapcat cddr (item-polylines it)))
           (section-items m (cons 'drawing track-kinds)))
   (mapcat (lambda (t) (map (lambda (e) (args e 'pos)) (entries t 'end)))
           (section-items m track-kinds))))

(define (drawing-has-edges? d)
  (let ((src (args d 'xtc-source)))
    (if (pair? src)
        (or (equal? (tag-of (car src)) "TABLEEDGE")
            (pair? (keep (lambda (l) (member (tag-of l) '("Q3" "B3"))) (cdr src))))
        (pair? (keep (lambda (g) (memq (car g) '(table-edge benchwork))) (args d 'geometry))))))

;; The module as the lines of an .xtc file, or with xti an .xti for
;; XTrackCAD's Import Module: no title, scale or layers, and moved so that its
;; lower-left corner is at 0,0, as XTrackCAD writes them. XTrackCAD's own
;; leave a little room for line widths, so one within an inch of 0,0 stays.
;; An .xtc imported as one stays where it was, as XTrackCAD keeps things
;; outside its room; any other is moved clear of negative coordinates.
(define (module->xtc m #!optional xti)
  (let ((pts (module-points m)))
    (when (null? pts) (rj-error "there is nothing in the module to export"))
    (let* ((x0 (smallest (map car pts))) (y0 (smallest (map cadr pts)))
           (x1 (largest (map car pts))) (y1 (largest (map cadr pts)))
           (off (lambda (v) (if (or (< v 0.0) (> v 1.0)) (- v) 0.0)))
           (from-xtc (equal? (path-ending (value m 'imported-from "")) "xtc"))
           (shift (cond (xti (list (off x0) (off y0)))
                        (from-xtc '(0.0 0.0))
                        (else (list (max 0.0 (- x0)) (max 0.0 (- y0))))))
           (moved (or (> (abs (car shift)) 1e-9) (> (abs (cadr shift)) 1e-9)))
           (shift (if moved shift '(0.0 0.0)))
           (place (placer '(0.0 0.0) 0.0 shift))
           (from (value m 'imported-from #f))
           (kept-header (and (not moved) from (pair? (args m 'xtc-header))
                             (equal? (path-ending from) (if xti "xti" "xtc"))
                             (args m 'xtc-header)))
           (version (source-version m))
           ;; Items not going back as they came are written as version 12 has
           ;; them, then put as the file they go into has them.
           (fresh (lambda (r) (if kept-header (old-lines r version) r)))
           (as-came (and (not moved) (or kept-header (>= version 12))))
           (tracks (section-items m track-kinds))
           (drawings (section-items m '(drawing)))
           (signals (section-items m '(signal)))
           (items (append tracks drawings signals))
           (ids (map (lambda (i) (value i 'id #f)) items))
           (own-ids (and (every* (lambda (i) (and (integer? i) (> i 0))) ids)
                         (= (length (unique ids)) (length ids))))
           ;; Records not understood keep their indexes, and no other has them.
           (next (largest (append (if kept-header (other-ids m) '()) (if own-ids (cons 0 ids) '(0)))))
           (new-index! (lambda () (set! next (+ next 1)) next))
           (fresh-drawing (lambda (r) (mapcat fresh (one-shape-each r new-index!))))
           (indexes (map (lambda (i) (if own-ids (value i 'id) (new-index!))) items))
           (index-of (lambda (id)
                       (let loop ((is items) (ns indexes))
                         (cond ((null? is) #f)
                               ((and (memq (car (car is)) track-kinds) (equal? (value (car is) 'id) id))
                                (car ns))
                               (else (loop (cdr is) (cdr ns)))))))
           (layer-of (lambda (i) (if kept-header (value i 'layer 0) 0)))
           ;; An imported module going back as it came, with no benchwork
           ;; drawn, is left so rather than given an outline it never had.
           (outlined (or (and (entry m 'sketch) #t)
                         (and (not kept-header) (not (any* drawing-has-edges? drawings)))))
           (record
            (lambda (item index)
              (let* ((links (lambda (n)
                              (let ((to (value (list-ref (entries item 'end) n) 'to #f)))
                                (and to (index-of to)))))
                     (verbatim (and as-came (pair? (args item 'xtc-source))))
                     (new (if verbatim item (modern-item item version))))
                (case (car item)
                  ((drawing)
                   (if (and verbatim (not (and outlined (drawing-has-edges? item))))
                       (verbatim-record item index (lambda (n) #f) #f)
                       (fresh-drawing (or (drawing-record new index (layer-of item) place outlined) '()))))
                  ((signal)
                   (if verbatim
                       (verbatim-record item index (lambda (n) #f) #f)
                       (fresh (or (signal-record new index (layer-of item) place) '()))))
                  (else
                   (if verbatim
                       (verbatim-record item index links
                                        (lambda (n) (list-ref (end-lines item place links) n)))
                       (fresh (track-record new index (layer-of item) place links))))))))
           ;; In the imported file's order, then new ones by index.
           (order (args m 'xtc-order))
           (rank (lambda (i n)
                   (let ((at (and own-ids (pair? order) (list-index-of (value i 'id) order))))
                     (if at at (+ (length order) n)))))
           ;; Records not understood go back where they were, each at an
           ;; `other` in the order, when it says; else after the rest. A
           ;; bare END closing an old file stays last, for END$TRACKS.
           (kept (and kept-header (not moved)))
           (all-others (if kept (args* m 'xtc-other) '()))
           (naked-end (and (pair? all-others) (equal? (last-of all-others) '("END"))))
           (other-recs (if naked-end (but-last all-others) all-others))
           (marks (let loop ((l order) (i 0) (out '()))
                    (cond ((null? l) (reverse out))
                          ((eq? (car l) 'other) (loop (cdr l) (+ i 1) (cons i out)))
                          (else (loop (cdr l) (+ i 1) out)))))
           (placed (and own-ids (pair? other-recs)
                        (>= (length marks) (length other-recs))
                        (map cons (take-n marks (length other-recs)) other-recs)))
           (own (parameterize ((module-scale (value m 'scale "N")))
                  (map cdr (sort-records
                            (append (map (lambda (i n) (cons (rank i n) (record i n)))
                                         items indexes)
                                    (or placed '()))))))
           (outlines (if outlined
                         (mapcat (lambda (o)
                                   (if (pair? o) (fresh-drawing (outline-record (new-index!) 0 (map (car place) o))) '()))
                                 (section-shapes m))
                         '()))
           (others (if placed '() (concat other-recs)))
           (w (- (+ x1 (car shift)) (min 0.0 (+ x0 (car shift)))))
           (h (- (+ y1 (cadr shift)) (min 0.0 (+ y0 (cadr shift))))))
      (append
       (cond (kept-header (keep (lambda (l) (not (string=? l "END$TRACKS")))
                                (fix-header kept-header m)))
             (xti (list (sprintf "#Railjoiner: module ~a" (module-name m)) "" "VERSION 12 5.2.0"))
             (else
              (list (sprintf "#Railjoiner: module ~a" (module-name m))
                    ""
                    "VERSION 12 5.2.0"
                    (string-append "TITLE1 " (module-name m))
                    (string-append "TITLE2 " (value m 'owner ""))
                    (sprintf "MAPSCALE ~a" (max 1 (inexact->exact (ceiling (/ (max w h) 12.0)))))
                    (sprintf "ROOMSIZE ~a x ~a" (xtc-number (ceiling w)) (xtc-number (ceiling h)))
                    (string-append "SCALE " (value m 'scale "N"))
                    "LAYERS 0 1 0 1 255 0 0 0 0 \"Main\""
                    "LAYERS CURRENT 0")))
       (concat own)
       outlines others
       ;; Files before XTrackCAD 5 end with a bare END, kept with the
       ;; records not understood; it stands for END$TRACKS.
       (list (if naked-end "END" "END$TRACKS"))))))

;; A kept header, with the module's name as its title if it has been renamed,
;; and in a file Railjoiner made, its owner beneath.
(define (fix-header header m)
  (map (lambda (l)
         (let ((f (raw-fields l)))
           (cond ((and (pair? f) (string=? (car f) "TITLE1")
                       (not (equal? (substring l (min 7 (string-length l))) (module-name m)))
                       (not (and (= (length f) 1)
                                 (equal? (module-name m)
                                         (pathname-strip-extension (value m 'imported-from ""))))))
                  (string-append "TITLE1 " (module-name m)))
                 ((and (pair? f) (string=? (car f) "TITLE2") (entry m 'owner)
                       (eqv? (substring-index "#Railjoiner: module " (car header)) 0))
                  (string-append "TITLE2 " (value m 'owner "")))
                 (else l))))
       header))

;; UTF-8 text as Latin-1, for a file imported in it: a character Latin-1 lacks becomes ?.
(define (utf8->latin1 s)
  (let ((out (open-output-string)) (n (string-length s)))
    (let loop ((i 0))
      (when (< i n)
        (let ((c (char->integer (string-ref s i))))
          (cond ((< c #x80) (write-char (integer->char c) out) (loop (+ i 1)))
                ((and (memv c '(#xc2 #xc3)) (< (+ i 1) n))
                 (write-char (integer->char (+ (* 64 (- c #xc0)) (- (char->integer (string-ref s (+ i 1))) #x80))) out)
                 (loop (+ i 2)))
                (else
                 ;; Any other sequence: skip its continuation bytes.
                 (write-char #\? out)
                 (let skip ((j (+ i 1)))
                   (if (and (< j n) (= (quotient (char->integer (string-ref s j)) 64) 2))
                       (skip (+ j 1))
                       (loop j))))))))
    (get-output-string out)))

(define (take-n l n) (if (or (= n 0) (null? l)) '() (cons (car l) (take-n (cdr l) (- n 1)))))

(define (but-last l) (if (null? (cdr l)) '() (cons (car l) (but-last (cdr l)))))
(define (last-of l) (if (null? (cdr l)) (car l) (last-of (cdr l))))
(define (sort-records l) (sort l (lambda (a b) (< (car a) (car b)))))
(define (list-index-of x l)
  (let loop ((l l) (i 0)) (cond ((null? l) #f) ((equal? (car l) x) i) (else (loop (cdr l) (+ i 1))))))
(define (args* m tag) (map cdr (entries m tag)))
(define (every* ok? l) (or (null? l) (and (ok? (car l)) (every* ok? (cdr l)))))
(define (any* ok? l) (and (pair? l) (or (ok? (car l)) (any* ok? (cdr l)))))
(define (unique l)
  (let loop ((l l) (out '()))
    (cond ((null? l) (reverse out))
          ((member (car l) out) (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

;; Writes the module to path, as .xti if the path says so; an imported file's
;; line endings are kept.
(define (export-module-xtc m path)
  (let ((lines (module->xtc m (equal? (path-ending path) "xti")))
        (crlf (eq? (value m 'xtc-line-ending 'lf) 'crlf))
        ;; A file that came in Latin-1 goes back in it.
        (latin1 (eq? (value m 'xtc-encoding 'utf-8) 'latin-1)))
    (write-text-file path (string-intersperse
                           (append (map (lambda (l) (if latin1 (utf8->latin1 l) l)) lines) '(""))
                           (if crlf "\r\n" "\n")))
    (length lines)))

;;; --- the layout -----------------------------------------------------------

(define layer-colours
  '(255 128 32768 16776960 65280 65535 8388608 8388736 8421376 16711935))

;; How near, in inches and degrees, two open track ends of different modules
;; must be to be written as linked.
(define link-distance 0.02)
(define link-angle 1.0)

(define (angle-gap a b)
  (let ((d (abs (- (wrap360 a) (wrap360 b))))) (min d (- 360.0 d))))

;; The layout as the lines of an .xtc file.
(define (layout->xtc s)
  (let* ((venue (layout-venue s))
         (strokes (if venue (venue-strokes venue) '()))
         (venue-pts (mapcat cadr strokes))
         (b (layout-bounds s))
         (ends (mapcat (lambda (p)
                         (let ((m (placed-module s p)))
                           (if m
                               (map (lambda (e) (world (args p 'pos) (value p 'angle) (args e 'pos)))
                                    (mapcat (lambda (t) (entries t 'end)) (section-items m track-kinds)))
                               '())))
                       (layout-places s)))
         (all (append venue-pts ends
                      (if b (list (list (car b) (cadr b)) (list (caddr b) (cadddr b))) '()))))
    (when (null? all) (rj-error "there is nothing in the layout to export"))
    (let* ((margin (if (pair? venue-pts) 0.0 12.0))
           (x0 (- (smallest (map car all)) margin)) (y0 (- (smallest (map cadr all)) margin))
           (x1 (+ (largest (map car all)) margin)) (y1 (+ (largest (map cadr all)) margin))
           (shift (list (- x0) (- y0)))
           (places (keep (lambda (p) (placed-module s p)) (layout-places s)))
           (groups (let loop ((ps places) (out '()))
                     (cond ((null? ps) (reverse out))
                           ((member (place-group (car ps)) out) (loop (cdr ps) out))
                           (else (loop (cdr ps) (cons (place-group (car ps)) out))))))
           (first-layer (if venue 1 0))
           (layer-of (lambda (p) (+ first-layer (let loop ((g groups) (i 0))
                                                   (if (equal? (car g) (place-group p)) i
                                                       (loop (cdr g) (+ i 1)))))))
           (next 0)
           (new-index! (lambda () (set! next (+ next 1)) next))
           ;; (place module placer tracks) with an index for each track.
           (placed (map (lambda (p)
                          (let ((m (placed-module s p)))
                            (list p m (placer (args p 'pos) (value p 'angle) shift)
                                  (map (lambda (t) (cons (new-index!) (modern-item t (source-version m))))
                                       (section-items m track-kinds)))))
                        places))
           (index-in (lambda (pl id)
                       (let ((f (keep (lambda (it) (equal? (value (cdr it) 'id) id)) (cadddr pl))))
                         (and (pair? f) (caar f)))))
           ;; Open ends, as (place index n pos angle), for linking across modules.
           (open (mapcat
                  (lambda (pl)
                    (mapcat
                     (lambda (it)
                       (let loop ((es (entries (cdr it) 'end)) (n 0) (out '()))
                         (if (null? es)
                             out
                             (let* ((e (car es)) (to (value e 'to #f)))
                               (loop (cdr es) (+ n 1)
                                     (if (and to (index-in pl to))
                                         out
                                         (cons (list pl (car it) n
                                                     ((car (caddr pl)) (args e 'pos))
                                                     ((cdr (caddr pl)) (value e 'angle)))
                                               out)))))))
                     (cadddr pl)))
                  placed))
           (across (lambda (pl index n)
                     (let* ((me (keep (lambda (o) (and (eqv? (cadr o) index) (= (caddr o) n))) open))
                            (o (and (pair? me) (car me)))
                            (f (and o (keep (lambda (q)
                                              (and (not (eq? (car q) pl))
                                                   (< (dist (cadddr q) (cadddr o)) link-distance)
                                                   (< (angle-gap (list-ref q 4) (+ 180.0 (list-ref o 4)))
                                                      link-angle)))
                                            open))))
                       (and f (pair? f) (cadr (car f))))))
           (tracks
            (mapcat
             (lambda (pl)
               (mapcat
                (lambda (it)
                  (let ((ends (entries (cdr it) 'end)))
                    (parameterize ((module-scale (value (cadr pl) 'scale "N")))
                      (track-record (cdr it) (car it) (layer-of (car pl)) (caddr pl)
                                    (lambda (n)
                                      (let ((to (value (list-ref ends n) 'to #f)))
                                        (or (and to (index-in pl to))
                                            (across pl (car it) n))))))))
                (cadddr pl)))
             placed))
           (labels (placed-shapes s))
           (drawn
            (mapcat
             (lambda (pl)
               (let* ((p (car pl)) (m (cadr pl)) (layer (layer-of p)) (place (caddr pl))
                      (outlines (keep pair? (section-shapes m)))
                      (apart (lambda (r) (concat (one-shape-each r new-index!))))
                      (label (keep (lambda (l) (equal? (car l) (value p 'instance))) labels)))
                 (append
                  (mapcat (lambda (o) (apart (outline-record (new-index!) layer (map (car place) o)))) outlines)
                  (mapcat (lambda (d) (apart (or (drawing-record (modern-item d (source-version m)) (new-index!) layer place (pair? outlines)) '())))
                          (section-items m '(drawing)))
                  (mapcat (lambda (d) (or (signal-record (modern-item d (source-version m)) (new-index!) layer place) '()))
                          (section-items m '(signal)))
                  (if (pair? label) (name-records (car label) m layer new-index! shift) '()))))
             placed))
           (venue-records
            (if venue
                (append
                 (mapcat (lambda (st)
                           (if (eq? (car st) 'construction)
                               '()
                               (concat
                                (one-shape-each
                                 (lines-record (new-index!) 0
                                               (map (lambda (q) (list (+ (car q) (car shift)) (+ (cadr q) (cadr shift))))
                                                    (cadr st))
                                               (eq? (car st) 'boundary))
                                 new-index!))))
                         strokes)
                 (mapcat (lambda (l)
                           (let ((at (args l 'pos)))
                             (text-record (new-index!) 0 (list (+ (car at) (car shift)) (+ (cadr at) (cadr shift)))
                                          (value l 'angle 0.0) (value l 'size 12.0) (value l 'text ""))))
                         (entries venue 'label)))
                '()))
           (w (- x1 x0)) (h (- y1 y0)))
      (append
       (list (sprintf "#Railjoiner: layout ~a" (value s 'name ""))
             ""
             "VERSION 12 5.2.0"
             (string-append "TITLE1 " (value s 'name ""))
             (string-append "TITLE2 " (if venue (value venue 'name "") ""))
             (sprintf "MAPSCALE ~a" (max 1 (inexact->exact (ceiling (/ (max w h) 12.0)))))
             (sprintf "ROOMSIZE ~a x ~a" (xtc-number w) (xtc-number h))
             (string-append "SCALE " (if (pair? placed) (value (cadr (car placed)) 'scale "N") "N")))
       (if venue (list (sprintf "LAYERS 0 1 0 1 0 0 0 0 0 ~a" (quoted (string-append "Venue - " (value venue 'name "")))))
           '())
       (let loop ((g groups) (i first-layer) (out '()))
         (if (null? g)
             (reverse out)
             (loop (cdr g) (+ i 1)
                   (cons (sprintf "LAYERS ~a 1 0 1 ~a 1 0 0 0 ~a" i
                                  (list-ref layer-colours (modulo (- i first-layer) (length layer-colours)))
                                  (quoted (car g)))
                         out))))
       (list (sprintf "LAYERS CURRENT ~a" first-layer))
       venue-records drawn tracks
       (list "END$TRACKS")))))

;; A module's name, and its owner's beneath it, along the long side of its
;; largest section as the printed plan has them. Only a module's first piece
;; is named.
(define (name-records shape m layer new-index! shift)
  (if (pair? (car shape))
      '()
      (let* ((centre (list (+ (car (list-ref shape 4)) (car shift))
                           (+ (cadr (list-ref shape 4)) (cadr shift))))
             (long (list-ref shape 5)) (short (list-ref shape 6))
             (angle (list-ref shape 7))
             (name (car shape))
             (owner (value m 'owner #f))
             (h (max 0.75 (min 3.0 (* 0.12 short) (/ (* 0.8 long) (* 0.55 (max 1 (string-length name)))))))
             (r (rad angle))
             (down (lambda (d) (list (+ (car centre) (* d (sin r))) (- (cadr centre) (* d (cos r)))))))
        (append
         (text-record (new-index!) layer (if owner (down (* -0.4 h)) centre) angle h name)
         (if owner
             (text-record (new-index!) layer (down (* 0.8 h)) angle (* 0.6 h) owner)
             '())))))

;; Writes the layout to path, with the line endings of the system.
(define (export-layout-xtc s path)
  (let ((lines (layout->xtc s)))
    (write-text-file path (string-intersperse
                           (append lines '(""))
                           (if (eq? (software-type) 'windows) "\r\n" "\n")))
    (length lines)))

) ; module
