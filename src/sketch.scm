;;; sketch.scm - geometric constraint solver. Pure Scheme, no UI.
;;;
;;; Points are (id x y). A constraint is (constraint id kind point-id ... value?),
;;; the same form as in a file, so unknown kinds pass through and are ignored by
;;; the solver. An edge is named by its two point ids.
;;;
;;; Solving is damped Gauss-Newton taking the minimum-norm step, so anything a
;;; constraint does not need to move stays put. Each point has a weight: a
;;; heavier point resists moving, which is how a dragged point stays with the
;;; mouse while the rest of the sketch gives way around it.
;;;
;;; Distances are inches and angles in files are degrees.

(module rj-sketch
  (constraint-id constraint-kind constraint-points constraint-value
   known-constraint? constraint-arity dimension-kind? driven? height-kind?
   measure sketch-residual sketch-solve sketch-analyze sketch-group)

(import scheme (chicken base) (chicken format) (chicken string) (chicken flonum) (srfi 4) rj-sexp)

(define pi 3.141592653589793)
(define tolerance 1e-10)
(define max-steps 60)
(define direction-scale 24.0)           ; makes unit vectors comparable to inches

;; kind -> (point count, carries a value?). rigid takes a list of points, and
;; a list of where each lies in the body's own coordinates:
;; (constraint 7 rigid (1 2 3) (x1 y1 x2 y2 x3 y3)). It holds them in that
;; shape, free only to move and turn as one: a placed object.
(define kinds
  '((fixed 1 #f) (coincident 2 #f) (on-line 3 #f) (midpoint 3 #f)
    (horizontal 2 #f) (vertical 2 #f)
    (parallel 4 #f) (perpendicular 4 #f) (equal 4 #f)
    (length 2 #t) (distance 3 #t) (angle 4 #t) (radius 2 #t)
    (on-arc 3 #f) (tangent 4 #f) (tangent-arcs 3 #f) (offset 4 #t)
    (perpendicular-arc 4 #f) (spacing 4 #t) (rigid list #f)
    (tangent-line 4 #f) (tangent-circles 4 #f) (tangent-inside 4 #f)
    ;; Heights, solved apart from the plan (elevation.scm): no residuals here.
    (height 1 #t) (grade 2 #t)))

;; Kinds that hold heights rather than the plan.
(define (height-kind? kind) (memq kind '(height grade)))

(define (known-constraint? c)
  (and (list? c) (>= (length c) 3) (assq (caddr c) kinds) #t))

(define (constraint-arity kind)
  (let ((k (assq kind kinds))) (and k (cadr k))))

(define (dimension-kind? kind)
  (let ((k (assq kind kinds))) (and k (caddr k))))

(define (constraint-id c) (cadr c))
(define (constraint-kind c) (caddr c))

;; None for a kind not known, which is kept but means nothing here.
(define (constraint-points c)
  (let ((n (constraint-arity (constraint-kind c))))
   (if (or (not n) (eq? n 'list))
    (if n (cadddr c) '())
    (let loop ((l (cdddr c)) (i 0))
      (if (= i n) '() (cons (car l) (loop (cdr l) (+ i 1))))))))

;; A driven dimension, marked `driven` after its value, measures and holds
;; nothing: the solver passes it over, and the editor keeps its value up to date.
(define (driven? c)
  (and (known-constraint? c)
       (dimension-kind? (constraint-kind c))
       (let ((n (+ 4 (constraint-arity (constraint-kind c)))))
         (and (> (length c) n) (memq 'driven (list-tail c n)) #t))))

;; The dimension of a dimension constraint. fixed stores its location instead.
(define (constraint-value c)
  (let ((n (constraint-arity (constraint-kind c))))
    (list-ref c (+ 3 n))))

(define (vec a b) (cons (- (car b) (car a)) (- (cdr b) (cdr a))))
(define (norm v) (sqrt (+ (* (car v) (car v)) (* (cdr v) (cdr v)))))

(define (unit v)
  (let ((n (norm v)))
    (if (< n 1e-9) (cons 0.0 0.0) (cons (/ (car v) n) (/ (cdr v) n)))))

(define (dot a b) (+ (* (car a) (car b)) (* (cdr a) (cdr b))))
(define (cross a b) (- (* (car a) (cdr b)) (* (cdr a) (car b))))

;; Compass bearing of a direction, in radians.
(define (bearing v) (atan (car v) (cdr v)))

(define (wrap a)
  (- a (* 2.0 pi (floor (/ (+ a pi) (* 2.0 pi))))))

;; How far the middle of p q lies along a->b from the middle of a b. An
;; endplate's tracks are held by it: p and q are the outermost two, or the same
;; point for single track, and zero centres them on the edge.
(define (edge-offset p q a b)
  (dot (unit (vec a b))
       (cons (/ (- (+ (car p) (car q)) (car a) (car b)) 2.0)
             (/ (- (+ (cdr p) (cdr q)) (cdr a) (cdr b)) 2.0))))

;; How far q lies beyond p, measured along a->b. Signed, so points spaced along
;; a line keep their order: a plain length would be met as well on either side.
(define (edge-spacing p q a b)
  (dot (unit (vec a b)) (vec p q)))

;; The signed distance of p from line ab: positive to the left of a->b.
(define (line-offset p a b)
  (cross (unit (vec a b)) (vec a p)))

;; The present value of a dimension, from points given by (at id) -> (x . y).
(define (measure kind ids at)
  (let ((p (map at ids)))
    (case kind
      ((length radius) (norm (vec (car p) (cadr p))))
      ((distance) (line-offset (car p) (cadr p) (caddr p)))
      ((offset) (edge-offset (car p) (cadr p) (caddr p) (cadddr p)))
      ((spacing) (edge-spacing (car p) (cadr p) (caddr p) (cadddr p)))
      ((angle)
       (* (/ 180.0 pi)
          (wrap (- (bearing (vec (caddr p) (cadddr p)))
                   (bearing (vec (car p) (cadr p)))))))
      (else (rj-error "no measure for ~a" kind)))))

;; Residuals of one constraint: all zero when satisfied.
(define (residuals c at)
  (let* ((kind (constraint-kind c))
         (p (map at (constraint-points c))))
    (case kind
      ((fixed)
       (let ((v (cddddr c)))
         (list (- (caar p) (car v)) (- (cdar p) (cadr v)))))
      ((coincident)
       (list (- (caar p) (caadr p)) (- (cdar p) (cdadr p))))
      ((on-line) (list (line-offset (car p) (cadr p) (caddr p))))
      ((midpoint)
       (let ((a (cadr p)) (b (caddr p)))
         (list (- (caar p) (/ (+ (car a) (car b)) 2.0))
               (- (cdar p) (/ (+ (cdr a) (cdr b)) 2.0)))))
      ((horizontal) (list (- (cdar p) (cdadr p))))
      ((vertical) (list (- (caar p) (caadr p))))
      ((parallel)
       (list (* direction-scale
                (cross (unit (vec (car p) (cadr p)))
                       (unit (vec (caddr p) (cadddr p)))))))
      ((perpendicular)
       (list (* direction-scale
                (dot (unit (vec (car p) (cadr p)))
                     (unit (vec (caddr p) (cadddr p)))))))
      ((equal)
       (list (- (norm (vec (car p) (cadr p)))
                (norm (vec (caddr p) (cadddr p))))))
      ((length radius)
       (list (- (norm (vec (car p) (cadr p))) (constraint-value c))))
      ((on-arc)                         ; p, centre, a point of the arc
       (list (- (norm (vec (cadr p) (car p)))
                (norm (vec (cadr p) (caddr p))))))
      ((tangent)                        ; centre, shared point, line a b
       (list (* direction-scale
                (dot (unit (vec (car p) (cadr p)))
                     (unit (vec (caddr p) (cadddr p)))))))
      ((perpendicular-arc)              ; centre, shared point, line a b
       (list (* direction-scale
                (cross (unit (vec (car p) (cadr p)))
                       (unit (vec (caddr p) (cadddr p)))))))
      ((tangent-arcs)                   ; centre, shared point, other centre
       (list (* direction-scale
                (cross (unit (vec (car p) (cadr p)))
                       (unit (vec (caddr p) (cadr p)))))))
      ;; A circle or arc touching a line, or another, anywhere along it: no
      ;; shared point, so held by distances. Each circle is its centre and a
      ;; point on it.
      ((tangent-line)                   ; centre, rim, line a b
       (list (- (abs (line-offset (car p) (caddr p) (cadddr p)))
                (norm (vec (car p) (cadr p))))))
      ((tangent-circles)                ; centre, rim, other centre, rim: outside
       (list (- (norm (vec (car p) (caddr p)))
                (+ (norm (vec (car p) (cadr p))) (norm (vec (caddr p) (cadddr p)))))))
      ((tangent-inside)                 ; centre, rim, other centre, rim: one within
       (list (- (norm (vec (car p) (caddr p)))
                (abs (- (norm (vec (car p) (cadr p))) (norm (vec (caddr p) (cadddr p))))))))
      ((distance)
       (list (- (line-offset (car p) (cadr p) (caddr p))
                (constraint-value c))))
      ((offset)
       (list (- (edge-offset (car p) (cadr p) (caddr p) (cadddr p))
                (constraint-value c))))
      ((spacing)
       (list (- (edge-spacing (car p) (cadr p) (caddr p) (cadddr p))
                (constraint-value c))))
      ((rigid) (rigid-residuals p (car (cddddr c))))
      ((angle)
       (list (* direction-scale
                (wrap (- (bearing (vec (caddr p) (cadddr p)))
                         (bearing (vec (car p) (cadr p)))
                         (* (constraint-value c) (/ pi 180.0)))))))
      (else '()))))

;; The first two points fix the body's place and turn; their distance apart is
;; held, and every other point is held where the body puts it: 2n - 3 rows for
;; n points, leaving the three freedoms of a rigid body.
(define (rigid-residuals p locals)
  (let* ((l (let pairs ((v locals))
              (if (null? v) '() (cons (cons (car v) (cadr v)) (pairs (cddr v))))))
         (p0 (car p)) (l0 (car l)))
    (if (null? (cdr p))
        '()
        (let* ((dp (vec p0 (cadr p))) (dl (vec l0 (cadr l)))
               (turn (- (atan (cdr dp) (car dp)) (atan (cdr dl) (car dl))))
               (c (cos turn)) (s (sin turn)))
          (cons (- (norm dp) (norm dl))
                (apply append
                       (map (lambda (q lq)
                              (let* ((d (vec l0 lq))
                                     (x (+ (car p0) (- (* c (car d)) (* s (cdr d)))))
                                     (y (+ (cdr p0) (+ (* s (car d)) (* c (cdr d))))))
                                (list (- (car q) x) (- (cdr q) y))))
                            (cddr p) (cddr l))))))))

;;; --- working state --------------------------------------------------------

;; xs is a vector x0 y0 x1 y1 ..., in the order of ids.
;; index-of gives a procedure from a point id to its place in ids, or #f.
;; Point ids are small whole numbers, so a vector finds them at once.
(define (index-of ids)
  (if (and (pair? ids) (every-small-id? ids))
      (let ((v (make-vector (+ 1 (apply max ids)) #f)))
        (let loop ((l ids) (i 0))
          (unless (null? l)
            (vector-set! v (car l) i)
            (loop (cdr l) (+ i 1))))
        (lambda (id)
          (and (fixnum? id) (>= id 0) (< id (vector-length v)) (vector-ref v id))))
      (let ((al (let loop ((l ids) (i 0) (out '()))
                  (if (null? l) out (loop (cdr l) (+ i 1) (cons (cons (car l) i) out))))))
        (lambda (id) (let ((p (assv id al))) (and p (cdr p)))))))

(define (every-small-id? ids)
  (let loop ((l ids))
    (or (null? l)
        (and (fixnum? (car l)) (>= (car l) 0) (< (car l) 1000000) (loop (cdr l))))))

(define (make-at xs index)
  (lambda (id)
    (let ((p (index id)))
      (unless p (rj-error "constraint names missing point ~a" id))
      (let ((i (* 2 p)))
        (cons (vector-ref xs i) (vector-ref xs (+ i 1)))))))

(define (points->vector points)
  (let* ((n (length points)) (v (make-vector (* 2 n) 0.0)))
    (let loop ((l points) (i 0))
      (if (null? l)
          v
          (begin
            (vector-set! v (* 2 i) (exact->inexact (cadr (car l))))
            (vector-set! v (+ 1 (* 2 i)) (exact->inexact (caddr (car l))))
            (loop (cdr l) (+ i 1)))))))

;; Solved values are rounded to a billionth of an inch, which keeps files free of
;; numerical dust such as 8.99e-18.
(define (tidy v) (+ 0.0 (/ (round (* v 1e9)) 1e9)))

(define (vector->points ids xs)
  (let loop ((l ids) (i 0))
    (if (null? l)
        '()
        (cons (list (car l) (tidy (vector-ref xs (* 2 i)))
                    (tidy (vector-ref xs (+ 1 (* 2 i)))))
              (loop (cdr l) (+ i 1))))))

(define (all-residuals cs at)
  (apply append (map (lambda (c) (residuals c at)) cs)))

(define (worst rs)
  (let loop ((l rs) (m 0.0))
    (if (null? l) m (loop (cdr l) (max m (abs (car l)))))))

;; One row of the Jacobian per residual, as a dense vector. Only variables of the
;; constraint's own points are differenced, so the cost stays low.
(define (jacobian cs xs index n)
  (let ((h 1e-6))
    (apply
     append
     (map
      (lambda (c)
        (let* ((at (make-at xs index))
               (base (residuals c at))
               (rows (map (lambda (r) (make-f64vector n 0.0)) base)))
          (for-each
           (lambda (id)
             (let ((i (* 2 (index id))))
               (for-each
                (lambda (k)
                  (let ((save (vector-ref xs k)))
                    (vector-set! xs k (+ save h))
                    (let ((up (residuals c at)))
                      (vector-set! xs k save)
                      (for-each
                       (lambda (row u b)
                         (f64vector-set! row k (+ (f64vector-ref row k)
                                               (/ (- u b) h))))
                       rows up base))))
                (list i (+ i 1)))))
           (dedupe-ids (constraint-points c)))
          rows))
      cs))))

(define (dedupe-ids l)
  (cond ((null? l) '())
        ((memv (car l) (cdr l)) (dedupe-ids (cdr l)))
        (else (cons (car l) (dedupe-ids (cdr l))))))

;; Rows are mostly zeros, so elimination goes only through the places of the
;; pivot row that are not. The places, from col on, in order.
(define (nonzeros row col)
  (let loop ((k (- (f64vector-length row) 1)) (out '()))
    (if (< k col)
        out
        (loop (- k 1) (if (fp= (f64vector-ref row k) 0.0) out (cons k out))))))

;; row - f * pivot, at the places given.
(define (take-row! row f pivot places)
  (let loop ((l places))
    (unless (null? l)
      (let ((k (car l)))
        (f64vector-set! row k (fp- (f64vector-ref row k) (fp* f (f64vector-ref pivot k)))))
      (loop (cdr l)))))

;; Solves the symmetric system A y = b, with a little damping already added to A.
(define (solve-linear a b)
  (let* ((n (vector-length b)))
    (do ((col 0 (+ col 1))) ((= col n))
      ;; The largest in the column, unless the diagonal comes near it: swapping
      ;; rows spoils the order they are in, which keeps them mostly zeros.
      (let ((p (let scan ((r (+ col 1)) (p col) (size (fpabs (f64vector-ref (vector-ref a col) col))))
                 (if (= r n)
                     (if (fp>= (fpabs (f64vector-ref (vector-ref a col) col)) (fp* 0.1 size)) col p)
                     (let ((v (fpabs (f64vector-ref (vector-ref a r) col))))
                       (if (fp> v size) (scan (+ r 1) r v) (scan (+ r 1) p size)))))))
        (let ((t (vector-ref a col)) (u (vector-ref b col)))
          (vector-set! a col (vector-ref a p))
          (vector-set! b col (vector-ref b p))
          (vector-set! a p t)
          (vector-set! b p u))
        (let* ((rc (vector-ref a col)) (d (f64vector-ref rc col)) (nz (nonzeros rc col)))
          (do ((r (+ col 1) (+ r 1))) ((= r n))
            (let* ((rr (vector-ref a r)) (e (f64vector-ref rr col)))
              (unless (fp= e 0.0)
                (let ((f (/ e d)))
                  (take-row! rr f rc nz)
                  (vector-set! b r (- (vector-ref b r)
                                      (* f (vector-ref b col)))))))))))
    (let ((y (make-vector n 0.0)))
      (do ((i (- n 1) (- i 1))) ((< i 0) y)
        (let ((ri (vector-ref a i)))
          (let loop ((k (+ i 1)) (s (vector-ref b i)))
            (if (= k n)
                (vector-set! y i (/ s (f64vector-ref ri i)))
                (loop (+ k 1)
                      (- s (* (f64vector-ref ri k) (vector-ref y k)))))))))))

;; The order to take m rows in when eliminating, as a vector: next always the
;; row sharing variables with fewest of those left, as each row taken joins
;; its neighbours to each other. Taken as they come, Oakfield's matrix filled
;; in, and one step of a drag took five times as long.
(define (elimination-order nz by-var m)
  (let ((near (make-vector m '())) (degree (make-vector m 0))
        (mark (make-vector m -1)) (order (make-vector m 0)))
    (do ((i 0 (+ i 1))) ((= i m))
      (vector-set! mark i i)
      (for-each (lambda (k)
                  (for-each (lambda (j)
                              (unless (eq? (vector-ref mark j) i)
                                (vector-set! mark j i)
                                (vector-set! near i (cons j (vector-ref near i)))))
                            (vector-ref by-var k)))
                (vector-ref nz i))
      (vector-set! degree i (length (vector-ref near i))))
    (do ((step 0 (+ step 1))) ((= step m) order)
      (let* ((v (let scan ((i 0) (best #f) (least (+ m 1)))
                  (cond ((= i m) best)
                        ((and (vector-ref degree i) (< (vector-ref degree i) least))
                         (scan (+ i 1) i (vector-ref degree i)))
                        (else (scan (+ i 1) best least)))))
             (joined (vector-ref near v)) (stamp (+ m step)))
        (vector-set! order step v)
        (vector-set! degree v #f)
        (for-each (lambda (j) (vector-set! mark j stamp)) joined)
        (for-each
         (lambda (j)
           (let ((now (let loop ((l (vector-ref near j)) (out '()))
                        (if (null? l)
                            (let add ((l joined) (out out))
                              (cond ((null? l) out)
                                    ((eq? (car l) j) (add (cdr l) out))
                                    (else (add (cdr l) (cons (car l) out)))))
                            (loop (cdr l)
                                  (if (or (eq? (car l) v) (eq? (vector-ref mark (car l)) stamp))
                                      out
                                      (cons (car l) out)))))))
             (vector-set! near j now)
             (vector-set! degree j (length now))))
         joined)))))

;; dx = W^-1 J^T (J W^-1 J^T + damping)^-1 (-r)
;; order-of is given a thunk for the order to take the rows in, so that one
;; solve can use the same for each of its steps.
;; Each row of J touches only a few variables, so J W^-1 J^T is built from the
;; rows that share a variable rather than by multiplying out every pair.
(define (min-norm-step rows rs inverse-weights damping order-of)
  (let* ((m (length rows))
         (jv (list->vector rows))
         (n (if (> m 0) (f64vector-length (car rows)) 0))
         ;; The variables each row touches, and the rows touching each variable.
         (nz (make-vector m '()))
         (by-var (make-vector n '()))
         (a (make-vector m #f))
         (b (make-vector m 0.0)))
    (do ((i (- m 1) (- i 1))) ((< i 0))
      (let ((ri (vector-ref jv i)))
        (do ((k (- n 1) (- k 1))) ((< k 0))
          (unless (= (f64vector-ref ri k) 0.0)
            (vector-set! nz i (cons k (vector-ref nz i)))
            (vector-set! by-var k (cons i (vector-ref by-var k)))))))
    (do ((i 0 (+ i 1))) ((= i m))
      (vector-set! a i (make-f64vector m 0.0)))
    (let ((order (order-of (lambda () (elimination-order nz by-var m)))) (place (make-vector m 0)) (rv (list->vector rs)))
      (do ((p 0 (+ p 1))) ((= p m))
        (vector-set! place (vector-ref order p) p))
      (do ((p 0 (+ p 1))) ((= p m))
        (let* ((i (vector-ref order p)) (ri (vector-ref jv i)) (ap (vector-ref a p)))
          (for-each
           (lambda (k)
             (let ((v (* (f64vector-ref ri k) (vector-ref inverse-weights k))))
               (for-each
                (lambda (j)
                  (let ((q (vector-ref place j)))
                    (f64vector-set! ap q (+ (f64vector-ref ap q) (* v (f64vector-ref (vector-ref jv j) k))))))
                (vector-ref by-var k))))
           (vector-ref nz i))
          (f64vector-set! ap p (+ (f64vector-ref ap p) damping))
          (vector-set! b p (- (vector-ref rv i)))))
      (let ((y (solve-linear a b)) (dx (make-vector n 0.0)))
        (do ((p 0 (+ p 1))) ((= p m) dx)
          (let* ((i (vector-ref order p)) (ri (vector-ref jv i)) (yi (vector-ref y p)))
            (for-each
             (lambda (k)
               (vector-set! dx k (+ (vector-ref dx k)
                                    (* yi (f64vector-ref ri k) (vector-ref inverse-weights k)))))
             (vector-ref nz i))))))))

(define (with-step xs dx s)
  (let* ((n (vector-length xs)) (out (make-vector n 0.0)))
    (do ((i 0 (+ i 1))) ((= i n) out)
      (vector-set! out i (+ (vector-ref xs i) (* s (vector-ref dx i)))))))

;; Largest residual of the constraints in these points.
(define (sketch-residual points cs)
  (let* ((known (keep-known cs))
         (ids (map car points))
         (at (make-at (points->vector points) (index-of ids))))
    (worst (all-residuals known at))))

(define (keep-known cs)
  (let loop ((l cs))
    (cond ((null? l) '())
          ((and (known-constraint? (car l)) (not (driven? (car l))))
           (cons (car l) (loop (cdr l))))
          (else (loop (cdr l))))))

;; Moves points as little as possible to satisfy cs. heavy lists point ids that
;; should resist moving. Returns (points . worst-residual).
;;
;; Heavy points still give way where nothing else can, as a dragged point held
;; to a line must. The damping must stay far below their weight, or each step
;; moves them only part of the way and the solve creeps instead of converging
;; in a few steps.
(define heavy-weight 1e-6)
(define damping 1e-14)

(define (sketch-solve points cs #!optional (heavy '()))
  (let* ((known (keep-known cs))
         (ids (map car points))
         (index (index-of ids))
         (n (* 2 (length ids)))
         (iw (make-vector n 1.0))
         (order #f)
         (order-of (lambda (find) (unless order (set! order (find))) order)))
    (for-each
     (lambda (id)
       (let ((p (index id)))
         (when p
           (vector-set! iw (* 2 p) heavy-weight)
           (vector-set! iw (+ 1 (* 2 p)) heavy-weight))))
     heavy)
    (let loop ((xs (points->vector points)) (step 0))
      (let* ((rs (all-residuals known (make-at xs index)))
             (now (worst rs)))
        (if (or (< now tolerance) (>= step max-steps) (null? known))
            (cons (vector->points ids xs) now)
            (let* ((rows (jacobian known xs index n))
                   (dx (min-norm-step rows rs iw damping order-of)))
              (let search ((s 1.0))
                (let* ((try (with-step xs dx s))
                       (r (worst (all-residuals known (make-at try index)))))
                  (cond ((< r now) (loop try (+ step 1)))
                        ((< s 1e-3) (cons (vector->points ids xs) now))
                        (else (search (/ s 2.0))))))))))))

;; The part of a sketch constraint c has to do with: the points it names, those
;; other constraints tie to them, and so on, with those constraints, both in
;; the order given. Returns (points . constraints), c not among them.
(define (sketch-group c points cs)
  (let* ((index (index-of (map car points)))
         (in (make-vector (length points) #f))
         (places (lambda (c) (keep-true (map index (constraint-points c)))))
         (tied (map (lambda (c) (cons c (places c))) (keep-known cs)))
         (mark! (lambda (ps) (for-each (lambda (p) (vector-set! in p #t)) ps)))
         (any-in? (lambda (ps) (let loop ((l ps)) (and (pair? l) (or (vector-ref in (car l)) (loop (cdr l))))))))
    (mark! (places c))
    (let grow ((out tied) (taken '()))
      ;; one pass over those still out, taking each that names a point in
      (let pass ((l out) (left '()) (now taken))
        (cond ((pair? l)
               (if (any-in? (cdar l))
                   (begin (mark! (cdar l)) (pass (cdr l) left (cons (caar l) now)))
                   (pass (cdr l) (cons (car l) left) now)))
              ((not (eq? now taken)) (grow (reverse left) now))
              (else
               (cons (let loop ((l points) (i 0) (out '()))
                       (cond ((null? l) (reverse out))
                             ((vector-ref in i) (loop (cdr l) (+ i 1) (cons (car l) out)))
                             (else (loop (cdr l) (+ i 1) out))))
                     (let loop ((l tied) (out '()))
                       (cond ((null? l) (reverse out))
                             ((any-in? (cdar l)) (loop (cdr l) (cons (caar l) out)))
                             (else (loop (cdr l) out)))))))))))

(define (keep-true l)
  (cond ((null? l) '()) ((car l) (cons (car l) (keep-true (cdr l)))) (else (keep-true (cdr l)))))

;;; --- analysis -------------------------------------------------------------
;;;
;;; Row reduction of the Jacobian, tracking how rows combine. A row reducing to
;;; zero depends on the rows that went into it, which names redundant or
;;; conflicting constraints.

;; Returns an alist: dof, rank, determined (point ids), dependent (lists of
;; constraint ids that together say the same thing twice). The last few are
;; kept: a sketch is asked about as each constraint goes on, again before the
;; next, and again to show it.
(define analyses-kept 4)
(define analyses '())                   ; (points constraints . analysis), newest first
(define (sketch-analyze points cs)
  (let find ((l analyses))
    (cond ((null? l)
           (let ((a (analyze points cs)))
             (set! analyses
               (cons (cons* points cs a)
                     (let first ((l analyses) (n (- analyses-kept 1)))
                       (if (or (null? l) (= n 0)) '() (cons (car l) (first (cdr l) (- n 1)))))))
             a))
          ((and (equal? points (caar l)) (equal? cs (cadar l))) (cddar l))
          (else (find (cdr l))))))

(define (cons* a b c) (cons a (cons b c)))

(define (analyze points cs)
  (let* ((known (keep-known cs))
         (ids (map car points))
         (index (index-of ids))
         (n (* 2 (length ids)))
         (xs (points->vector points))
         (owners (apply append
                        (map (lambda (c)
                               (map (lambda (r) (constraint-id c))
                                    (residuals c (make-at xs index))))
                             known)))
         (rows (list->vector (jacobian known xs index n)))
         (m (vector-length rows))
         (combo (make-vector m #f))
         (eps 1e-5)
         (pivots '()))
    (do ((i 0 (+ i 1))) ((= i m))
      (let ((c (make-f64vector m 0.0)))
        (f64vector-set! c i 1.0)
        (vector-set! combo i c)))
    (let loop ((col 0) (top 0))
      (when (and (< col n) (< top m))
        (let ((p (let scan ((r top) (best #f) (size eps))
                   (if (= r m)
                       best
                       (let ((v (abs (f64vector-ref (vector-ref rows r) col))))
                         (if (> v size)
                             (scan (+ r 1) r v)
                             (scan (+ r 1) best size)))))))
          (if (not p)
              (loop (+ col 1) top)
              (let ((t (vector-ref rows top)) (u (vector-ref combo top)))
                (vector-set! rows top (vector-ref rows p))
                (vector-set! combo top (vector-ref combo p))
                (vector-set! rows p t)
                (vector-set! combo p u)
                (let* ((rt (vector-ref rows top))
                       (ct (vector-ref combo top))
                       (rnz (nonzeros rt 0)) (cnz (nonzeros ct 0))
                       (d (f64vector-ref rt col)))
                  (do ((r 0 (+ r 1))) ((= r m))
                    (unless (= r top)
                      (let* ((rr (vector-ref rows r))
                             (f (/ (f64vector-ref rr col) d)))
                        (unless (= f 0.0)
                          (let ((cr (vector-ref combo r)))
                            (take-row! rr f rt rnz)
                            (take-row! cr f ct cnz)))))))
                (set! pivots (cons (cons top col) pivots))
                (loop (+ col 1) (+ top 1)))))))
    (let* ((rank (length pivots))
           (pivot-cols (map cdr pivots))
           (free-cols (let ((v (make-vector n #t)))
                        (for-each (lambda (k) (vector-set! v k #f)) pivot-cols)
                        v))
           (free-col? (lambda (k) (vector-ref free-cols k)))
           ;; A variable is settled if its pivot row touches no free variable.
           (settled
            (lambda (col)
              (let ((p (let find ((l pivots))
                         (cond ((null? l) #f)
                               ((= (cdar l) col) (car l))
                               (else (find (cdr l)))))))
                (and p
                     (let ((row (vector-ref rows (car p))))
                       (let scan ((k 0))
                         (cond ((= k n) #t)
                               ((and (free-col? k)
                                     (> (abs (f64vector-ref row k)) eps))
                                #f)
                               (else (scan (+ k 1))))))))))
           (determined
            (let loop ((l ids) (i 0) (out '()))
              (if (null? l)
                  (reverse out)
                  (loop (cdr l) (+ i 1)
                        (if (and (settled (* 2 i)) (settled (+ 1 (* 2 i))))
                            (cons (car l) out)
                            out)))))
           (dependent
            (let loop ((r rank) (out '()))
              (if (>= r m)
                  (reverse out)
                  (let* ((c (vector-ref combo r))
                         (names
                          (let scan ((k 0) (l owners) (acc '()))
                            (cond ((null? l) (dedupe-ids acc))
                                  ((> (abs (f64vector-ref c k)) eps)
                                   (scan (+ k 1) (cdr l) (cons (car l) acc)))
                                  (else (scan (+ k 1) (cdr l) acc))))))
                    (loop (+ r 1) (cons names out)))))))
      (list (cons 'dof (- n rank))
            (cons 'rank rank)
            (cons 'determined determined)
            (cons 'dependent dependent)))))

) ; module
