;;; geometry.scm - plane geometry and flattening of items to polylines.
;;; Pure Scheme, no UI. Angles are compass degrees: 0 is +y, 90 is +x, clockwise.

(module rj-geometry
  (pi rad dist segment-distance world arc-chords bezier-chords
   chords->points item-polylines shown-shapes item-texts geometry-min-radius end-travel
   point-in-polygon? item-anchor polygon-area plate-ends
   circle-sweep arc-points section-polygon ring-sides joint-sides side-points section-holes point-in-section? inner-points chord-degrees bezier-steps
   shape-body shape-colour shape-width shape-marks text-start)

(import scheme (chicken base) rj-node)

(define pi 3.141592653589793)
(define (rad d) (/ (* d pi) 180.0))

(define (world o a p)
  (let* ((r (rad a)) (c (cos r)) (s (sin r)) (x (car p)) (y (cadr p)))
    (list (+ (car o) (* x c) (* y s))
          (+ (cadr o) (- (* y c) (* x s))))))

;; Where text centred on at, turned by angle (degrees anticlockwise from +x)
;; and height tall, starts its baseline: XTrackCAD places text so. The width
;; is a guess, from the number of letters.
(define (text-start at angle height text)
  (let* ((w (* 0.55 height (string-length text)))
         (r (rad angle)) (ux (cos r)) (uy (sin r)))
    ;; Back half the width along the text, and down half its height.
    (list (- (car at) (* ux (/ w 2.0)) (* (- uy) (/ height 2.0)))
          (- (cadr at) (* uy (/ w 2.0)) (* ux (/ height 2.0))))))

(define (dist a b)
  (let ((dx (- (car a) (car b))) (dy (- (cadr a) (cadr b))))
    (sqrt (+ (* dx dx) (* dy dy)))))

(define (segment-distance p a b)
  (let* ((dx (- (car b) (car a))) (dy (- (cadr b) (cadr a)))
         (len2 (+ (* dx dx) (* dy dy)))
         (u (if (= len2 0.0)
                0.0
                (max 0.0 (min 1.0 (/ (+ (* (- (car p) (car a)) dx)
                                        (* (- (cadr p) (cadr a)) dy))
                                     len2))))))
    (dist p (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy))))))

;; Anticlockwise radians around c from a to b, from 0 up to a full turn.
(define (circle-sweep c a b)
  (let* ((a0 (atan (- (cadr a) (cadr c)) (- (car a) (car c))))
         (a1 (atan (- (cadr b) (cadr c)) (- (car b) (car c))))
         (d (- a1 a0)))
    (if (< d 0.0) (+ d (* 2.0 pi)) d)))

;; Points along the arc anticlockwise around c from a to b, with neither end.
(define (arc-points c a b)
  (let* ((r (dist c a))
         (a0 (atan (- (cadr a) (cadr c)) (- (car a) (car c))))
         (sweep (circle-sweep c a b))
         (n (max 2 (inexact->exact (ceiling (/ sweep (rad 4.0)))))))
    (let loop ((i (- n 1)) (out '()))
      (if (< i 1)
          out
          (let ((t (+ a0 (* sweep (/ i (exact->inexact n))))))
            (loop (- i 1)
                  (cons (list (+ (car c) (* r (cos t)))
                              (+ (cadr c) (* r (sin t))))
                        out)))))))

;; The holes in a section, each a polygon as section-polygon gives: a loop of
;; edges inside it, as (hole (corners ...) (outline ...)).
(define (section-holes sketch section)
  (map (lambda (h) (section-polygon sketch h)) (entries section 'hole)))

;; Whether p lies in the section, and not in one of its holes.
(define (point-in-section? sketch section p)
  (let ((poly (section-polygon sketch section)))
    (and (>= (length poly) 3) (point-in-polygon? p poly)
         (let loop ((hs (section-holes sketch section)))
           (or (null? hs) (and (not (point-in-polygon? p (car hs))) (loop (cdr hs))))))))

;; A section's sides in order round it, each (p q arc): the corners it runs
;; between and the arc along it, (id centre from to ...), or #f where it is
;; straight. The section's own sides say which line or arc it is where two
;; join the same corners; otherwise an arc between them is the side.
(define (ring-sides sketch section)
  ;; Where sections come from edges, only an edge arc is one.
  (let* ((ring (args section 'corners))
         (given (args section 'sides))
         (marked (and sketch (pair? (entries sketch 'edges-make-sections))))
         (arcs (if sketch
                   (keep (lambda (a) (or (not marked) (memq 'edge (list-tail a 4))))
                         (map cdr (entries sketch 'arc)))
                   '()))
         (joins? (lambda (a p q) (or (and (eqv? (caddr a) p) (eqv? (cadddr a) q))
                                     (and (eqv? (caddr a) q) (eqv? (cadddr a) p)))))
         (arc-for (lambda (p q)
                    (let ((f (keep (lambda (a) (joins? a p q)) arcs)))
                      (and (pair? f)
                           (let ((ahead (keep (lambda (a) (eqv? (caddr a) p)) f)))
                             (car (if (pair? ahead) ahead f)))))))
         (named (lambda (side p q)
                  (and (eq? (car side) 'arc)
                       (let ((a (assv (cadr side) arcs)))
                         (if (and a (joins? a p q)) a (arc-for p q)))))))
    (if (null? ring)
        '()
        (let ((next (append (cdr ring) (list (car ring)))))
          (if (= (length given) (length ring))
              (map (lambda (p q side) (list p q (named side p q))) ring next given)
              (map (lambda (p q) (list p q (arc-for p q))) ring next))))))

;; A section's shape as a polygon, with curved edges flattened. Outlines hold
;; corners only, so anything asking about the true shape should come here.
(define (section-polygon sketch section)
  (let ((sides (ring-sides sketch section)))
    (if (null? (keep caddr sides))
        (args section 'outline)
        (let* ((points (map cdr (entries sketch 'point)))
               (xy (lambda (id) (cdr (assv id points)))))
          (mapcat (lambda (side) (side-points side xy)) sides)))))

;; The sides along a joint, in order, each (p q arc) as ring-sides gives them.
;; Where a line and an arc join the same corners, the joint is the one both of
;; its sections have.
(define (joint-sides sketch sections joint)
  (let* ((of (map (lambda (name)
                    (mapcat (lambda (s)
                              (if (equal? (value s 'name) name)
                                  (mapcat (lambda (r) (ring-sides sketch r)) (cons s (entries s 'hole)))
                                  '()))
                            sections))
                  (args joint 'sections)))
         (between (lambda (sides p q)
                    (keep (lambda (s) (or (and (eqv? (car s) p) (eqv? (cadr s) q))
                                          (and (eqv? (car s) q) (eqv? (cadr s) p))))
                          sides)))
         (corners (args joint 'corners)))
    (let loop ((l corners) (out '()))
      (if (or (null? l) (null? (cdr l)))
          (reverse out)
          (let* ((p (car l)) (q (cadr l))
                 (mine (between (if (pair? of) (car of) '()) p q))
                 (theirs (between (if (and (pair? of) (pair? (cdr of))) (cadr of) '()) p q))
                 (both (keep (lambda (s) (pair? (keep (lambda (o) (eq? (caddr o) (caddr s))) theirs))) mine))
                 (side (cond ((pair? both) (car both)) ((pair? mine) (car mine)) (else #f))))
            (loop (cdr l) (cons (list p q (and side (caddr side))) out)))))))

;; Where a side runs, from its first corner up to its last, that one left out;
;; xy gives a point's place.
(define (side-points side xy)
  (let ((p (car side)) (q (cadr side)) (a (caddr side)))
    (cons (xy p)
          (cond ((not a) '())
                ((eqv? (caddr a) p) (arc-points (xy (cadr a)) (xy p) (xy q)))
                (else (reverse (arc-points (xy (cadr a)) (xy q) (xy p))))))))

;; How finely curves are flattened: degrees of arc, and steps along a Bezier
;; curve. Drawing track at scale wants finer than the defaults.
(define chord-degrees (make-parameter 6.0))
(define bezier-steps (make-parameter 16))

(define (arc-chords r cx cy a0 sweep)
  (let* ((n (max 1 (inexact->exact (ceiling (/ (abs sweep) (chord-degrees))))))
         (pt (lambda (i)
               (let ((a (rad (+ a0 (* sweep (/ i (exact->inexact n)))))))
                 (list (+ cx (* (abs r) (sin a)))
                       (+ cy (* (abs r) (cos a))))))))
    (let loop ((i 0) (out '()))
      (if (= i n)
          (reverse out)
          (loop (+ i 1) (cons (list (pt i) (pt (+ i 1))) out))))))

(define (bezier-chords c)
  (let* ((v (list->vector c))
         (p (lambda (t)
              (let* ((m (- 1.0 t))
                     (b0 (* m m m)) (b1 (* 3.0 m m t))
                     (b2 (* 3.0 m t t)) (b3 (* t t t))
                     (at (lambda (o)
                           (+ (* b0 (vector-ref v o))
                              (* b1 (vector-ref v (+ o 2)))
                              (* b2 (vector-ref v (+ o 4)))
                              (* b3 (vector-ref v (+ o 6)))))))
                (list (at 0) (at 1))))))
    (let ((n (bezier-steps)))
      (let loop ((i 0) (out '()))
        (if (= i n)
            (reverse out)
            (loop (+ i 1) (cons (list (p (/ i (exact->inexact n)))
                                      (p (/ (+ i 1) (exact->inexact n))))
                                out)))))))

;; Points just inside a polygon, this deep, beside the quarter points of each
;; of its sides: some lie in it whatever its shape, where its middle may not.
(define (inner-points poly depth)
  (if (null? poly)
      '()
      (let loop ((l poly) (out '()))
        (if (null? l)
            (reverse out)
            (let* ((a (car l)) (b (if (null? (cdr l)) (car poly) (cadr l)))
                   (dx (- (car b) (car a))) (dy (- (cadr b) (cadr a)))
                   (len (sqrt (+ (* dx dx) (* dy dy)))))
              (loop (cdr l)
                    (if (< len 1e-9)
                        out
                        (let ((nx (/ (* depth (- dy)) len)) (ny (/ (* depth dx) len)))
                          (let each ((ts '(0.5 0.25 0.75)) (out out))
                            (if (null? ts)
                                out
                                (let* ((x (+ (car a) (* (car ts) dx))) (y (+ (cadr a) (* (car ts) dy)))
                                       (p (list (+ x nx) (+ y ny))) (q (list (- x nx) (- y ny))))
                                  (each (cdr ts)
                                        (cond ((point-in-polygon? p poly) (cons p out))
                                              ((point-in-polygon? q poly) (cons q out))
                                              (else out))))))))))))))

(define (point-in-polygon? p poly)
  (let ((x (car p)) (y (cadr p)))
    (let loop ((a poly) (prev (car (reverse poly))) (in #f))
      (if (null? a)
          in
          (let* ((c (car a))
                 (crosses
                  (and (not (eq? (> (cadr c) y) (> (cadr prev) y)))
                       (< x (+ (car c)
                               (/ (* (- (car prev) (car c)) (- y (cadr c)))
                                  (- (cadr prev) (cadr c))))))))
            (loop (cdr a) c (if crosses (not in) in)))))))

(define (item-anchor item)
  (cond
   ((pair? (entries item 'end))
    (let ((pts (map (lambda (e) (args e 'pos)) (entries item 'end))))
      (list (/ (apply + (map car pts)) (length pts))
            (/ (apply + (map cadr pts)) (length pts)))))
   ((entry item 'center) (args item 'center))
   ((entry item 'origin) (args item 'origin))
   ((entry item 'pos) (args item 'pos))
   (else '(0.0 0.0))))

;; The end of each track an endplate lists, nearest the endplate first, or #f
;; where there is none. One item may carry several tracks, as an imported piece
;; of double track does, and is then listed once for each; each listing takes a
;; different end. find maps a track id to its item, or #f.
(define (plate-ends plate find)
  (let ((pos (args plate 'pos)))
    (let loop ((ts (entries plate 'track)) (used '()) (out '()))
      (if (null? ts)
          (reverse out)
          (let* ((item (find (cadr (car ts))))
                 (end (and item
                           (let pick ((e (entries item 'end)) (best #f) (best-d 1e30))
                             (cond ((null? e) best)
                                   ((memq (car e) used) (pick (cdr e) best best-d))
                                   (else
                                    (let ((d (dist (args (car e) 'pos) pos)))
                                      (if (< d best-d)
                                          (pick (cdr e) (car e) d)
                                          (pick (cdr e) best best-d)))))))))
            (loop (cdr ts) (if end (cons end used) used) (cons end out)))))))

;; Of no points, as a section not drawn yet has, 0.
(define (polygon-area pts)
  (let loop ((p pts) (a 0.0))
    (if (null? p)
        (/ a 2.0)
        (let ((q (if (null? (cdr p)) pts (cdr p))))
          (loop (cdr p) (+ a (- (* (caar p) (cadar q)) (* (caar q) (cadar p)))))))))

(define (chords->points chords)
  (if (null? chords)
      '()
      (cons (car (car chords)) (map cadr chords))))

;; The direction of travel along an end, away from the track.
(define (end-travel e)
  (let ((a (rad (value e 'angle))))
    (list (sin a) (cos a))))

(define (track-shape? tag) (memq tag '(track-line track-arc track-bezier
                                       track-polyline)))
(define (outline-shape? tag) (memq tag '(table-edge benchwork)))

(define (shape-kind tag)
  (cond ((track-shape? tag) 't)
        ((outline-shape? tag) 'e)
        (else 'd)))

;; A shape may end with marks, (colour "#rrggbb") and (width w), w in inches;
;; shape-body is the shape without them. Points are lists too, but of numbers.
(define (mark? x) (and (pair? x) (symbol? (car x)) (pair? (cdr x))))
(define (shape-marks g)
  (let loop ((l (reverse (cdr g))) (out '()))
    (if (and (pair? l) (mark? (car l))) (loop (cdr l) (cons (car l) out)) out)))
(define (shape-colour g)
  (let ((m (assq 'colour (shape-marks g))))
    (and m (string? (cadr m)) (cadr m))))
(define (shape-width g)
  (let ((m (assq 'width (shape-marks g))))
    (and m (number? (cadr m)) (> (cadr m) 0) (cadr m))))
(define (shape-body g)
  (let ((n (length (shape-marks g))))
    (if (= n 0) g (take-first g (- (length g) n)))))
(define (take-first l n) (if (= n 0) '() (cons (car l) (take-first (cdr l) (- n 1)))))

(define (shape-points g0)
  (define g (shape-body g0))
  (case (car g)
    ((track-line line table-edge benchwork dimension)
     (list (list (list-ref g 1) (list-ref g 2))
           (list (list-ref g 3) (list-ref g 4))))
    ((track-arc arc)
     (chords->points (arc-chords (list-ref g 1) (list-ref g 2) (list-ref g 3)
                                 (list-ref g 4) (list-ref g 5))))
    ((track-bezier bezier) (chords->points (bezier-chords (cdr g))))
    ((disc)
     (chords->points (arc-chords (list-ref g 1) (list-ref g 2) (list-ref g 3)
                                 0.0 360.0)))
    ((polygon filled-polygon) (append (cdr g) (list (cadr g))))
    ((track-polyline) (cdr g))
    (else '())))

(define (curve-points item)
  (let* ((c (args item 'center)) (cx (car c)) (cy (cadr c))
         (r (abs (value item 'radius)))
         (ends (entries item 'end)))
    (if (or (entry item 'helix) (< (length ends) 2))
        (chords->points (arc-chords r cx cy 0.0 360.0))
        (let* ((pos-angle
                (lambda (e)
                  (let* ((p (args e 'pos))
                         (a (/ (* 180.0 (atan (- (car p) cx) (- (cadr p) cy)))
                               pi)))
                    (if (< a 0.0) (+ a 360.0) a))))
               (e0 (car ends)) (e1 (cadr ends))
               (a0 (pos-angle e0)) (a1 (pos-angle e1))
               (d (let ((v (- (value e0 'angle) (- a0 90.0))))
                    (abs (- v (* 360.0 (floor (/ (+ v 180.0) 360.0)))))))
               (start (if (< d 90.0) a0 a1))
               (stop (if (< d 90.0) a1 a0))
               (sweep (let ((s (- stop start)))
                        (if (< s 0.0) (+ s 360.0) s))))
          (chords->points (arc-chords r cx cy start sweep))))))

;; Each result is (kind id point ...), in module coordinates. kind is t for
;; track, e for outline and d for other drawing. Styled, each is (kind id
;; style point ...) instead, style being #f or (colour filled?) for a shape
;; that has a colour.
(define (item-polylines item #!optional styled)
  (let ((id (value item 'id))
        (style (lambda (g)
                 (if styled
                     (list (and (shape-colour g)
                                (list (shape-colour g)
                                      (and (memq (car g) '(filled-polygon disc)) #t)
                                      (shape-width g))))
                     '())))
        (plain (lambda () (if styled '(#f) '()))))
    (case (car item)
      ((straight)
       (list (append (list 't id) (plain)
                     (map (lambda (e) (args e 'pos)) (entries item 'end)))))
      ((curve) (list (append (list 't id) (plain) (curve-points item))))
      ((turntable)
       (let ((c (args item 'center)))
         (list (append (list 't id) (plain)
                       (chords->points
                        (arc-chords (value item 'radius) (car c) (cadr c)
                                    0.0 360.0))))))
      ((cornu bezier turnout drawing)
       (if (and (memq (car item) '(cornu bezier))
                (null? (args item 'geometry)))
           ;; Nothing stored, so show at least where it runs.
           (list (append (list 't id) (plain)
                         (map (lambda (e) (args e 'pos)) (entries item 'end))))
       (let ((o (if (entry item 'origin) (args item 'origin) '(0.0 0.0)))
             (a (value item 'angle 0.0)))
         (mapcat
          (lambda (g)
            (let ((pts (shape-points g)))
              (if (null? pts)
                  '()
                  (list (append (list (if (memq (car item) '(cornu bezier))
                                          't
                                          (shape-kind (car g)))
                                      id)
                                (style g)
                                (map (lambda (p) (world o a p)) pts))))))
          (args item 'geometry)))))
      (else '()))))

;; What a layout and its printed sheet show of an item besides its track,
;; styled as item-polylines gives them: a structure placed from a library or
;; imported, the module's own drawings, and the drawings of a part placed
;; with track, a bridge's girders say. Other imported drawings stay out, as
;; some trace an imported module's benchwork.
(define (shown-shapes item)
  (cond ((not (and (pair? item) (list? item))) '())
        ((and (eq? (car item) 'drawing)
              (or (entry item 'title) (equal? (args item 'sketch) '(drawing))))
         (item-polylines item #t))
        ((and (eq? (car item) 'turnout) (entry item 'sketch)
              (eq? (car (args item 'sketch)) 'object))
         (let loop ((l (item-polylines item #t)))
           (cond ((null? l) '())
                 ((eq? (car (car l)) 't) (loop (cdr l)))
                 (else (cons (car l) (loop (cdr l)))))))
        (else '())))

;; Each result is (x y size text angle), angle clockwise, as XTrackCAD turns
;; text: the text's own and its item's.
(define (item-texts item)
  (let ((o (if (entry item 'origin) (args item 'origin) '(0.0 0.0)))
        (a (value item 'angle 0.0)))
    (mapcat
     (lambda (g)
       (if (eq? (car g) 'text)
           (let ((p (world o a (list (list-ref g 1) (list-ref g 2)))))
             (list (list (car p) (cadr p) (list-ref g 4) (list-ref g 5) (+ a (list-ref g 3)))))
           '()))
     (args item 'geometry))))

;; The tightest radius on a polyline, from circles through adjacent points.
;; Returns #f for a straight line.
(define (polyline-min-radius pts)
  (let loop ((p pts) (best #f))
    (if (or (null? p) (null? (cdr p)) (null? (cddr p)))
        best
        (let* ((a (car p)) (b (cadr p)) (c (caddr p))
               (la (dist a b)) (lb (dist b c)) (lc (dist a c))
               (cross (abs (- (* (- (car b) (car a)) (- (cadr c) (cadr a)))
                              (* (- (cadr b) (cadr a)) (- (car c) (car a))))))
               (r (and (> cross 1e-9) (/ (* la lb lc) (* 2.0 cross)))))
          (loop (cdr p)
                (cond ((not r) best)
                      ((not best) r)
                      (else (min best r))))))))

;; For the curved track an item stores, or #f if there is none.
(define (geometry-min-radius item)
  (let loop ((g (args item 'geometry)) (best #f))
    (if (null? g)
        best
        (let* ((pts (and (memq (car (car g)) '(track-bezier track-polyline))
                         (shape-points (car g))))
               (r (and pts (polyline-min-radius pts))))
          (loop (cdr g)
                (cond ((not r) best)
                      ((not best) r)
                      (else (min best r))))))))

) ; module
