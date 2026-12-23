;;; dxf.scm - A module's sections as DXF files, one per section, for CAD and
;;; then CNC. Pure Scheme, no UI.
;;;
;;; Each section keeps its place in the module's coordinates, in inches, so
;;; the sections line up when assembled. Layers:
;;;   OUTLINE       the section's edges: true lines and arcs
;;;   TRACK         track centerlines
;;;   ENDPLATES     a ring where each track crosses an endplate, and its name
;;;   JOINTS        where the section meets another, and that one's name
;;;   CONSTRUCTION  the sketch's construction lines and arcs touching it
;;;   DRAWING       its drawing lines and arcs touching it, and structures
;;;                 placed in it: buildings and such
;;;   LABELS        the module's and section's names, and the module's labels
;;;
;;; Plain files are DXF R12 (AC1009), which nearly everything reads; easements
;;; go as polylines. With splines, easements go as cubic SPLINE entities,
;;; which need R2000 (AC1015). Those files carry no handles, which CAD
;;; programs other than AutoCAD accept.

(module rj-dxf
  (section-dxf export-module-dxf dxf-paths open-sections dxf-number)

(import scheme (chicken base) (chicken format) (chicken string)
        (chicken pathname) (chicken sort)
        rj-sexp rj-node rj-geometry rj-model)

(define track-kinds '(straight curve cornu bezier turnout turntable))


;;; --- writing --------------------------------------------------------------

;; Numbers as DXF wants them: plain decimals to six places, never exponents or
;; fractions.
(define (dxf-number x)
  (let* ((m (inexact->exact (round (* (exact->inexact x) 1e6))))
         (whole (quotient (abs m) 1000000))
         (part (number->string (+ 1000000 (remainder (abs m) 1000000))))
         (digits (let loop ((k (string-length part)))
                   (if (and (> k 2) (char=? (string-ref part (- k 1)) #\0)) (loop (- k 1)) (substring part 1 k)))))
    (string-append (if (< m 0) "-" "") (number->string whole) "." digits)))

;; Group code and value pairs, two lines each.
(define (g . pairs)
  (let loop ((p pairs) (out '()))
    (if (null? p)
        (reverse out)
        (loop (cddr p) (cons (if (string? (cadr p)) (cadr p) (dxf-number (cadr p)))
                             (cons (number->string (car p)) out))))))

(define (deg r) (/ (* r 180.0) pi))
(define (angle-of c p) (deg (atan (- (cadr p) (cadr c)) (- (car p) (car c)))))

(define (line-e layer a b)
  (append (g 0 "LINE" 8 layer)
          (g 10 (car a) 20 (cadr a) 30 0.0 11 (car b) 21 (cadr b) 31 0.0)))

;; Anticlockwise from a to b about c.
(define (arc-e layer c a b)
  (append (g 0 "ARC" 8 layer 10 (car c) 20 (cadr c) 30 0.0 40 (dist c a))
          (g 50 (angle-of c a) 51 (angle-of c b))))

(define (circle-e layer c r)
  (g 0 "CIRCLE" 8 layer 10 (car c) 20 (cadr c) 30 0.0 40 r))

;; Centred on p, turned anticlockwise by angle degrees.
(define (text-e layer p size s #!optional (angle 0.0))
  (append (g 0 "TEXT" 8 layer 10 (car p) 20 (cadr p) 30 0.0 40 size 1 (dxf-text s))
          (if (= angle 0.0) '() (g 50 angle))
          (g 72 "1" 73 "2" 11 (car p) 21 (cadr p) 31 0.0)))

;; Text from the start of its baseline, DXF's own alignment, turned
;; anticlockwise by angle.
(define (text-start-e layer p size s angle)
  (let ((a (let ((w (- angle (* 360.0 (floor (/ angle 360.0)))))) (if (>= w 359.9999) 0.0 w))))
    (append (g 0 "TEXT" 8 layer 10 (car p) 20 (cadr p) 30 0.0 40 size 1 (dxf-text s))
            (if (= a 0.0) '() (g 50 a)))))

(define (dxf-text s)
  (list->string (map (lambda (c) (if (char<? c #\space) #\space c)) (string->list s))))

(define (polyline-e layer pts)
  (append (g 0 "POLYLINE" 8 layer 66 "1" 10 0.0 20 0.0 30 0.0 70 "0")
          (mapcat (lambda (p) (g 0 "VERTEX" 8 layer 10 (car p) 20 (cadr p) 30 0.0)) pts)
          (g 0 "SEQEND" 8 layer)))

;; A smooth curve through pts as a cubic spline: a chain of Bezier pieces,
;; each tangent to the polyline where it starts and ends.
(define (spline-e layer pts)
  (let* ((v (list->vector pts))
         (last (- (vector-length v) 1))
         (step (max 1 (quotient last (max 1 (min 16 (quotient last 4))))))
         (nodes (let loop ((i 0) (out '()))
                  (if (>= i last) (reverse (cons last out)) (loop (+ i step) (cons i out)))))
         (tangent (lambda (i)
                    (let* ((a (vector-ref v (max 0 (- i 1))))
                           (b (vector-ref v (min last (+ i 1))))
                           (dx (- (car b) (car a))) (dy (- (cadr b) (cadr a)))
                           (l (sqrt (+ (* dx dx) (* dy dy)))))
                      (if (= l 0.0) '(0.0 0.0) (list (/ dx l) (/ dy l))))))
         (along (lambda (p t d) (list (+ (car p) (* d (car t))) (+ (cadr p) (* d (cadr t))))))
         (ctl (let loop ((ns nodes) (out (list (vector-ref v (car nodes)))))
                (if (null? (cdr ns))
                    (reverse out)
                    (let* ((i (car ns)) (j (cadr ns))
                           (p (vector-ref v i)) (q (vector-ref v j))
                           (d (/ (dist p q) 3.0)))
                      (loop (cdr ns)
                            (cons q (cons (along q (tangent j) (- d))
                                          (cons (along p (tangent i) d) out))))))))
         (pieces (- (length nodes) 1))
         (knots (append '(0 0 0 0)
                        (mapcat (lambda (k) (list k k k)) (iota* 1 (- pieces 1)))
                        (list pieces pieces pieces pieces))))
    (append (g 0 "SPLINE" 8 layer 210 0.0 220 0.0 230 1.0 70 "8" 71 "3")
            (g 72 (number->string (length knots)) 73 (number->string (length ctl)) 74 "0")
            (mapcat (lambda (k) (g 40 (exact->inexact k))) knots)
            (mapcat (lambda (p) (g 10 (car p) 20 (cadr p) 30 0.0)) ctl))))

(define (iota* from to) (if (> from to) '() (cons from (iota* (+ from 1) to))))

(define layers
  '(("OUTLINE" 7) ("TRACK" 1) ("ENDPLATES" 5) ("JOINTS" 3) ("CONSTRUCTION" 8) ("DRAWING" 6) ("LABELS" 4)))

(define (document entities splines)
  (append
   (g 0 "SECTION" 2 "HEADER"
      9 "$ACADVER" 1 (if splines "AC1015" "AC1009")
      9 "$INSUNITS" 70 "1"
      9 "$MEASUREMENT" 70 "0"
      0 "ENDSEC")
   (g 0 "SECTION" 2 "TABLES"
      0 "TABLE" 2 "LTYPE" 70 "1"
      0 "LTYPE" 2 "CONTINUOUS" 70 "0" 3 "Solid line" 72 "65" 73 "0" 40 0.0
      0 "ENDTAB"
      0 "TABLE" 2 "LAYER" 70 (number->string (length layers)))
   (mapcat (lambda (l) (g 0 "LAYER" 2 (car l) 70 "0" 62 (number->string (cadr l)) 6 "CONTINUOUS"))
           layers)
   (g 0 "ENDTAB" 0 "ENDSEC" 0 "SECTION" 2 "ENTITIES")
   entities
   (g 0 "ENDSEC" 0 "EOF")))

;;; --- what a section holds -------------------------------------------------

(define (sketch-points sk) (if sk (map cdr (entries sk 'point)) '()))

;; A section's outline, and the outline of each hole in it, cut out too.
(define (outline-entities m sk sec)
  (append (ring-entities m sk sec)
          (mapcat (lambda (h) (ring-entities m sk h)) (entries sec 'hole))))

(define (ring-entities m sk sec)
  (let ((ring (args sec 'corners)))
    (if (and sk (pair? ring))
        (let* ((pts (sketch-points sk))
               (xy (lambda (id) (cdr (assv id pts)))))
          (mapcat (lambda (side)
                    (let ((a (caddr side)))
                      (if a
                          (arc-e "OUTLINE" (xy (cadr a)) (xy (caddr a)) (xy (cadddr a)))
                          (line-e "OUTLINE" (xy (car side)) (xy (cadr side))))))
                  (ring-sides sk sec)))
        ;; An imported section has only its outline, already flattened.
        (let ((o (args sec 'outline)))
          (if (< (length o) 2)
              '()
              (let loop ((l o) (out '()))
                (if (null? l)
                    (concat (reverse out))
                    (loop (cdr l)
                          (cons (line-e "OUTLINE" (car l) (if (null? (cdr l)) (car o) (cadr l)))
                                out)))))))))

;; A curve item as a true arc, anticlockwise whichever way its ends run.
(define (curve-entities item)
  (let* ((c (args item 'center))
         (ends (map (lambda (e) (args e 'pos)) (entries item 'end)))
         (pl (item-polylines item))
         (pts (if (pair? pl) (cddr (car pl)) '())))
    (if (or (not (pair? c)) (< (length ends) 2) (< (length pts) 3))
        (if (pair? pts) (polyline-e "TRACK" pts) '())
        (let* ((a (car ends)) (b (cadr ends))
               (mid (list-ref pts (quotient (length pts) 2)))
               (ccw (lambda (from to)
                      (let ((s (- (angle-of c to) (angle-of c from))))
                        (if (< s 0) (+ s 360.0) s)))))
          (if (<= (ccw a mid) (ccw a b))
              (arc-e "TRACK" c a b)
              (arc-e "TRACK" c b a))))))

(define (track-entities item splines)
  (case (car item)
    ((straight)
     (let ((ends (map (lambda (e) (args e 'pos)) (entries item 'end))))
       (if (= (length ends) 2) (line-e "TRACK" (car ends) (cadr ends)) '())))
    ((curve) (curve-entities item))
    (else
     (mapcat (lambda (pl)
               (let ((pts (cddr pl)))
                 (cond ((not (eq? (car pl) 't)) '())
                       ((< (length pts) 2) '())
                       ((and splines (memq (car item) '(cornu bezier)) (> (length pts) 3))
                        (spline-e "TRACK" pts))
                       ((= (length pts) 2) (line-e "TRACK" (car pts) (cadr pts)))
                       (else (polyline-e "TRACK" pts)))))
             (item-polylines item)))))

;; Where to put a label about point p: moved towards the section's centre far
;; enough that the text clears the edge it is about.
(define (inside-label p centre size text)
  (let* ((dx (- (car centre) (car p))) (dy (- (cadr centre) (cadr p)))
         (l (sqrt (+ (* dx dx) (* dy dy))))
         (half (+ (* 0.3 size (string-length text)) size)))
    (if (= l 0.0)
        p
        (let ((k (min half (* 0.45 l))))
          (list (+ (car p) (* k (/ dx l))) (+ (cadr p) (* k (/ dy l))))))))

(define (endplate-entities sk sec-name m centre)
  (let ((pts (sketch-points sk)))
    (mapcat
     (lambda (ep)
       (if (not (equal? (value ep 'section #f) sec-name))
           '()
           (let* ((at (let ((ids (args ep 'point)))
                        (if (and (pair? ids) (pair? pts))
                            (keep (lambda (x) x)
                                  (map (lambda (id) (let ((p (assv id pts))) (and p (cdr p)))) ids))
                            (list (args ep 'pos)))))
                  (text (string-append "Endplate " (value ep 'name ""))))
             (append (mapcat (lambda (p) (circle-e "ENDPLATES" p 0.25)) at)
                     (text-e "ENDPLATES" (inside-label (args ep 'pos) centre 0.75 text) 0.75 text)))))
     (module-endplates m))))

(define (joint-entities sec-name m centre)
  (mapcat
   (lambda (j)
     (let ((names (args j 'sections)) (line (args j 'line)))
       (if (or (not (member sec-name names)) (< (length line) 2))
           '()
           (let* ((other (if (equal? (car names) sec-name) (cadr names) (car names)))
                  (mid (list-ref line (quotient (length line) 2)))
                  (mid (if (= (length line) 2)
                           (list (/ (+ (car (car line)) (car (cadr line))) 2.0)
                                 (/ (+ (cadr (car line)) (cadr (cadr line))) 2.0))
                           mid)))
             (let ((text (string-append (if (value j 'separable #f) "Separable joint to " "Joint to ")
                                        other)))
               (append (joint-line m j line)
                       (text-e "JOINTS" (inside-label mid centre 0.75 text) 0.75 text)))))))
   (entries m 'joint)))

;; A joint as the edges it runs along, true lines and arcs.
(define (joint-line m j line)
  (let* ((sk (entry m 'sketch))
         (sides (if (and sk (entry j 'corners)) (joint-sides sk (module-sections m) j) '()))
         (pts (sketch-points sk)) (xy (lambda (id) (cdr (assv id pts)))))
    (if (null? (keep caddr sides))
        (polyline-or-line "JOINTS" line)
        (mapcat (lambda (side)
                  (let ((a (caddr side)))
                    (if a
                        (arc-e "JOINTS" (xy (cadr a)) (xy (caddr a)) (xy (cadddr a)))
                        (line-e "JOINTS" (xy (car side)) (xy (cadr side))))))
                sides))))

(define (polyline-or-line layer pts)
  (if (= (length pts) 2) (line-e layer (car pts) (cadr pts)) (polyline-e layer pts)))

;; Whether a line through these points runs inside the polygon anywhere: each
;; piece of it is cut where it crosses the polygon's sides, and the middle of
;; every part looked at.
(define (runs-in? ps poly)
  (let loop ((l ps))
    (and (pair? l) (pair? (cdr l))
         (or (let* ((a (car l)) (b (cadr l))
                    (dx (- (car b) (car a))) (dy (- (cadr b) (cadr a)))
                    (cuts (let each ((q poly) (prev (car (reverse poly))) (out '(0.0 1.0)))
                            (if (null? q)
                                (sort out <)
                                (let* ((c (car q))
                                       (ex (- (car c) (car prev))) (ey (- (cadr c) (cadr prev)))
                                       (d (- (* dx ey) (* dy ex)))
                                       (wx (- (car prev) (car a))) (wy (- (cadr prev) (cadr a))))
                                  (each (cdr q) c
                                        (if (= d 0.0)
                                            out
                                            (let ((t (/ (- (* wx ey) (* wy ex)) d))
                                                  (u (/ (- (* wx dy) (* wy dx)) d)))
                                              (if (and (< 0.0 t 1.0) (<= 0.0 u 1.0)) (cons t out) out)))))))))
               (let parts ((ts cuts))
                 (and (pair? (cdr ts))
                      (or (and (> (* (- (cadr ts) (car ts)) (dist a b)) 1e-4)
                               (let ((t (/ (+ (car ts) (cadr ts)) 2.0)))
                                 (point-in-polygon? (list (+ (car a) (* t dx)) (+ (cadr a) (* t dy))) poly)))
                          (parts (cdr ts))))))
             (loop (cdr l))))))

;; Construction lines and arcs that run in the section anywhere; or, given
;; drawing, the drawing ones.
(define (construction-entities sk poly #!optional drawing)
  (if (or (not sk) (< (length poly) 3))
      '()
      (let* ((pts (sketch-points sk))
             (xy (lambda (id) (let ((p (assv id pts))) (and p (cdr p)))))
             (layer (if drawing "DRAWING" "CONSTRUCTION"))
             (plain? (lambda (rest) (if drawing
                                        (memq 'drawing rest)
                                        (not (or (memq 'edge rest) (memq 'track rest) (memq 'drawing rest))))))
             (inside? (lambda (ps) (runs-in? ps poly))))
        (append
         (mapcat (lambda (l)
                   (let ((a (xy (caddr l))) (b (xy (cadddr l))))
                     (if (and a b (plain? (list-tail l 4))
                              (inside? (list a b)))
                         (line-e layer a b)
                         '())))
                 (entries sk 'line))
         (mapcat (lambda (l)
                   (let ((c (xy (caddr l))) (a (xy (cadddr l))) (b (and (> (length l) 4) (xy (list-ref l 4)))))
                     (if (and c a b (plain? (list-tail l 5)) (inside? (append (list a) (arc-points c a b) (list b))))
                         (arc-e layer c a b)
                         '())))
                 (entries sk 'arc))
         ;; Circles: (circle id centre point marks...).
         (mapcat (lambda (l)
                   (let ((c (xy (caddr l))) (p (xy (cadddr l))))
                     (if (and c p (plain? (list-tail l 4))
                              (let ((r (dist c p)))
                                (inside? (chords->points (arc-chords r (car c) (cadr c) 0.0 360.0)))))
                         (circle-e layer c (dist c p))
                         '())))
                 (entries sk 'circle))))))

;; Structures in the section: placed from a library or imported, each a
;; drawing naming its part. Their shapes go as polylines, their text turned
;; (an item's text turns clockwise, DXF's anticlockwise). Other imported
;; drawings stay out: on an imported module some trace the benchwork.
(define (structure-entities sec)
  (mapcat (lambda (item)
            (if (and (pair? item) (eq? (car item) 'drawing) (entry item 'title))
                (append
                 (parameterize ((chord-degrees 2.0))
                   (mapcat (lambda (pl) (polyline-or-line "DRAWING" (cddr pl)))
                           (keep (lambda (pl) (>= (length pl) 4)) (item-polylines item))))
                 (mapcat (lambda (t)
                           (text-start-e "DRAWING" (list (car t) (cadr t)) (/ (caddr t) 72.0)
                                         (cadddr t) (- (list-ref t 4))))
                         (item-texts item)))
                '()))
          (cdr sec)))

;; The lines of a DXF file for one section, by name.
(define (section-dxf m sec-name #!optional splines)
  (let* ((sk (entry m 'sketch))
         (sec (let loop ((l (module-sections m)))
                (cond ((null? l) (error "no such section" sec-name))
                      ((equal? (value (car l) 'name) sec-name) (car l))
                      (else (loop (cdr l))))))
         (poly (section-polygon sk sec))
         (centre (if (pair? poly)
                     (list (/ (apply + (map car poly)) (length poly))
                           (/ (apply + (map cadr poly)) (length poly)))
                     '(0.0 0.0)))
         (items (keep (lambda (x) (and (pair? x) (memq (car x) track-kinds))) (cdr sec))))
    (document
     (append
      (construction-entities sk poly)
      (construction-entities sk poly #t)
      (structure-entities sec)
      (outline-entities m sk sec)
      (parameterize ((chord-degrees 1.0) (bezier-steps 48))
        (mapcat (lambda (i) (track-entities i splines)) items))
      (endplate-entities sk sec-name m centre)
      (joint-entities sec-name m centre)
      (mapcat (lambda (l)
                (if (point-in-section? sk sec (args l 'pos))
                    (text-e "LABELS" (args l 'pos) (value l 'size 1.0) (value l 'text) (value l 'angle 0.0))
                    '()))
              (entries m 'label))
      (text-e "LABELS" centre 1.5 (module-name m))
      (text-e "LABELS" (list (car centre) (- (cadr centre) 2.0)) 1.0
              (string-append "Section " sec-name)))
     splines)))

;; The file each section goes to: the path itself for a module of one
;; section, else the path's name with each section's after it.
(define (dxf-paths m path)
  (let ((names (map (lambda (s) (value s 'name)) (module-sections m))))
    (if (= (length names) 1)
        (list (cons (car names) path))
        ;; Names alike once made safe, or but for capitals, are numbered, as
        ;; one file would replace the other.
        (let loop ((l names) (used '()) (out '()))
          (if (null? l)
              (reverse out)
              (let* ((safe (safe-name (car l)))
                     (own (let try ((k 1))
                            (let ((s (if (= k 1) safe (sprintf "~a-~a" safe k))))
                              (if (member (small-letters s) used) (try (+ k 1)) s)))))
                (loop (cdr l) (cons (small-letters own) used)
                      (cons (cons (car l) (make-pathname (pathname-directory path)
                                                         (string-append (pathname-file path) "-" own)
                                                         "dxf"))
                            out))))))))

(define (small-letters s) (list->string (map char-downcase (string->list s))))

;; The sections whose edges no longer close: their outline has a side nothing
;; draws, so a file for cutting is not to be trusted there.
(define (open-sections m)
  (map (lambda (s) (value s 'name)) (keep (lambda (s) (entry s 'open)) (module-sections m))))

(define (safe-name s)
  (list->string (map (lambda (c) (if (memv c '(#\/ #\\ #\: #\* #\? #\" #\< #\> #\|)) #\- c))
                     (string->list s))))

;; Writes each section's file. Returns the paths written.
(define (export-module-dxf m path #!optional splines)
  (map (lambda (np)
         (let ((lines (section-dxf m (car np) splines)))
           (write-text-file (cdr np) (string-intersperse (append lines '("")) "\r\n"))
           (cdr np)))
       (dxf-paths m path)))

)
