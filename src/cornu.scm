;;; cornu.scm - G2 Hermite easement solver. Pure Scheme, no UI.
;;;
;;; Curvature is a cubic polynomial of normalised arc length u in [0, 1]:
;;;   k(u) = k0 + a u + b u^2 + c u^3,    c fixed by k(1) = k1
;;;   th(u) = th0 + L (k0 u + a u^2/2 + b u^3/3 + c u^4/4)
;;; L, a and b are found from the end position and end heading by damped
;;; Newton iteration. Written from this statement, using no Spiro code.
;;; Inside this module angles are mathematical: radians, anticlockwise from +x.

(module rj-cornu
  (cornu-solve cornu-polyline cornu-solution-length cornu-solution-min-radius)

(import scheme (chicken base) (chicken condition))

(define pi 3.141592653589793)

(define (gauss-rule n)
  (let ((us (make-vector n)) (ws (make-vector n)))
    (do ((i 0 (+ i 1))) ((= i n))
      (let loop ((x (cos (/ (* pi (+ i 0.75)) (+ n 0.5)))) (iter 0))
        (let legendre ((j 1) (p1 1.0) (p2 0.0))
          (if (<= j n)
              (legendre (+ j 1)
                        (/ (- (* (- (* 2.0 j) 1.0) x p1) (* (- j 1.0) p2)) j)
                        p1)
              (let* ((dp (/ (* n (- (* x p1) p2)) (- (* x x) 1.0)))
                     (nx (- x (/ p1 dp))))
                (if (and (< iter 100) (> (abs (- nx x)) 1e-15))
                    (loop nx (+ iter 1))
                    (begin
                      (vector-set! us i (/ (+ nx 1.0) 2.0))
                      (vector-set! ws i (/ 1.0 (* (- 1.0 (* nx nx)) dp dp))))))))))
    (cons us ws)))

(define rule (gauss-rule 32))

(define (theta u th0 k0 L a b c)
  (+ th0 (* L u (+ k0 (* u (+ (/ a 2.0)
                              (* u (+ (/ b 3.0) (* u (/ c 4.0))))))))))

(define (displacement th0 k0 L a b c)
  (let ((us (car rule)) (ws (cdr rule)))
    (let loop ((i 0) (x 0.0) (y 0.0))
      (if (= i (vector-length us))
          (cons (* L x) (* L y))
          (let ((t (theta (vector-ref us i) th0 k0 L a b c))
                (w (vector-ref ws i)))
            (loop (+ i 1) (+ x (* w (cos t))) (+ y (* w (sin t)))))))))

;; Unknowns are scaled by the chord so the system is dimensionless.
(define (residual v th0 k0 k1 dx dy chord turn)
  (let* ((L (* (vector-ref v 0) chord))
         (a (/ (vector-ref v 1) chord))
         (b (/ (vector-ref v 2) chord))
         (c (- k1 k0 a b))
         (d (displacement th0 k0 L a b c)))
    (vector (/ (- (car d) dx) chord)
            (/ (- (cdr d) dy) chord)
            (- (theta 1.0 th0 k0 L a b c) turn))))

(define (norm-inf r)
  (max (abs (vector-ref r 0)) (abs (vector-ref r 1)) (abs (vector-ref r 2))))

;; Solves J d = r by Gaussian elimination with partial pivoting.
(define (solve3 j r)
  (let ((m (vector (vector-copy* (vector-ref j 0) (vector-ref r 0))
                   (vector-copy* (vector-ref j 1) (vector-ref r 1))
                   (vector-copy* (vector-ref j 2) (vector-ref r 2)))))
    (do ((col 0 (+ col 1))) ((= col 3))
      (let ((p col))
        (do ((row (+ col 1) (+ row 1))) ((= row 3))
          (when (> (abs (vector-ref (vector-ref m row) col))
                   (abs (vector-ref (vector-ref m p) col)))
            (set! p row)))
        (let ((tmp (vector-ref m col)))
          (vector-set! m col (vector-ref m p))
          (vector-set! m p tmp))
        (let ((rc (vector-ref m col)))
          (when (< (abs (vector-ref rc col)) 1e-14)
            (error "singular"))
          (do ((row (+ col 1) (+ row 1))) ((= row 3))
            (let* ((rr (vector-ref m row))
                   (f (/ (vector-ref rr col) (vector-ref rc col))))
              (do ((k col (+ k 1))) ((= k 4))
                (vector-set! rr k (- (vector-ref rr k)
                                     (* f (vector-ref rc k))))))))))
    (let ((x (make-vector 3 0.0)))
      (do ((i 2 (- i 1))) ((< i 0) x)
        (let ((ri (vector-ref m i)))
          (let loop ((k (+ i 1)) (s (vector-ref ri 3)))
            (if (= k 3)
                (vector-set! x i (/ s (vector-ref ri i)))
                (loop (+ k 1) (- s (* (vector-ref ri k)
                                      (vector-ref x k)))))))))))

(define (vector-copy* v tail)
  (vector (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) tail))

(define (newton start th0 k0 k1 dx dy chord turn)
  (define (res v) (residual v th0 k0 k1 dx dy chord turn))
  (let loop ((v start) (r (res start)) (iter 0))
    (cond
     ((< (norm-inf r) 1e-10) v)
     ((>= iter 40) #f)
     (else
      (let* ((h 1e-7)
             (jc (lambda (i)
                   (let ((w (vector (vector-ref v 0) (vector-ref v 1)
                                    (vector-ref v 2))))
                     (vector-set! w i (+ (vector-ref w i) h))
                     (let ((rw (res w)))
                       (vector (/ (- (vector-ref rw 0) (vector-ref r 0)) h)
                               (/ (- (vector-ref rw 1) (vector-ref r 1)) h)
                               (/ (- (vector-ref rw 2) (vector-ref r 2)) h))))))
             (c0 (jc 0)) (c1 (jc 1)) (c2 (jc 2))
             (row (lambda (i) (vector (vector-ref c0 i) (vector-ref c1 i)
                                      (vector-ref c2 i))))
             (d (solve3 (vector (row 0) (row 1) (row 2)) r)))
        ;; Halve the step until the residual improves.
        (let search ((s 1.0))
          (if (< s 1e-4)
              #f
              (let* ((w (vector (- (vector-ref v 0) (* s (vector-ref d 0)))
                                (- (vector-ref v 1) (* s (vector-ref d 1)))
                                (- (vector-ref v 2) (* s (vector-ref d 2)))))
                     (rw (and (> (vector-ref w 0) 0.999) (res w))))
                (if (and rw (< (norm-inf rw) (norm-inf r)))
                    (loop w rw (+ iter 1))
                    (search (/ s 2.0)))))))))))

(define (wrap-pi a)
  (let ((x (- a (* 2.0 pi (floor (/ (+ a pi) (* 2.0 pi)))))))
    x))

;; Bending energy of a solution; the fairest candidate has the lowest.
(define (energy v k0 k1 chord)
  (let* ((L (* (vector-ref v 0) chord))
         (a (/ (vector-ref v 1) chord))
         (b (/ (vector-ref v 2) chord))
         (c (- k1 k0 a b))
         (us (car rule)) (ws (cdr rule)))
    (let loop ((i 0) (e 0.0))
      (if (= i (vector-length us))
          (* L e)
          (let* ((u (vector-ref us i))
                 (k (+ k0 (* u (+ a (* u (+ b (* u c))))))))
            (loop (+ i 1) (+ e (* (vector-ref ws i) k k))))))))

;; Result: #(L a b c turn scaled-unknowns), or #f if nothing converged.
;; guess is an earlier result; it makes dragging much faster.
(define (solve-cornu x0 y0 th0 k0 x1 y1 th1 k1 #!optional guess)
  (let* ((dx (- x1 x0)) (dy (- y1 y0))
         (chord (sqrt (+ (* dx dx) (* dy dy))))
         (finish
          (lambda (v turn)
            (let* ((L (* (vector-ref v 0) chord))
                   (a (/ (vector-ref v 1) chord))
                   (b (/ (vector-ref v 2) chord)))
              (vector L a b (- k1 k0 a b) turn v chord))))
         (try (lambda (start turn)
                (handle-exceptions e #f
                  (newton start th0 k0 k1 dx dy chord turn)))))
    (cond
     ((< chord 1e-6) #f)
     ((and guess
           (let* ((old (vector-ref guess 5))
                  (scale (/ chord (vector-ref guess 6)))
                  (start (vector (vector-ref old 0)
                                 (* (vector-ref old 1) scale)
                                 (* (vector-ref old 2) scale)))
                  (v (try start (vector-ref guess 4))))
             (and v (finish v (vector-ref guess 4))))))
     (else
      (let ((base (wrap-pi (- th1 th0))) (best #f) (best-e 0.0))
        (for-each
         (lambda (wind)
           (let ((turn (+ th0 base wind)))
             (for-each
              (lambda (scale)
                (let* ((L0 (* chord scale))
                       (mean-k (/ (- turn th0) L0))
                       (a0 (* 6.0 (- mean-k (/ (+ k0 k1) 2.0))))
                       (start (vector scale
                                      (* (+ a0 (- k1 k0)) chord)
                                      (* (- a0) chord)))
                       (v (try start turn)))
                  (when v
                    (let ((e (energy v k0 k1 chord)))
                      (when (or (not best) (< e best-e))
                        (set! best (finish v turn))
                        (set! best-e e))))))
              '(1.0 1.2 1.6 2.5))))
         (list 0.0 (* 2.0 pi) (* -2.0 pi)))
        best)))))

;; Flattens a solution to a list of (x . y). n is the output point count.
(define (cornu-points s x0 y0 th0 k0 n)
  (let* ((L (vector-ref s 0)) (a (vector-ref s 1))
         (b (vector-ref s 2)) (c (vector-ref s 3))
         (sub 8) (steps (* n sub)) (du (/ 1.0 steps)))
    (let loop ((i 0) (x x0) (y y0) (t th0) (out (list (cons x0 y0))))
      (if (= i steps)
          (reverse out)
          (let* ((u1 (* (+ i 1) du))
                 (t1 (theta u1 th0 k0 L a b c))
                 (m (* 0.5 (+ t t1)))
                 (nx (+ x (* L du (cos m))))
                 (ny (+ y (* L du (sin m)))))
            (loop (+ i 1) nx ny t1
                  (if (= 0 (modulo (+ i 1) sub))
                      (cons (cons nx ny) out)
                      out)))))))

;; Smallest radius along the curve, or 0 for a dead straight.
(define (cornu-min-radius s k0)
  (let ((a (vector-ref s 1)) (b (vector-ref s 2)) (c (vector-ref s 3)))
    (let loop ((i 0) (m 0.0))
      (if (> i 64)
          (if (> m 1e-9) (/ 1.0 m) 0.0)
          (let* ((u (/ i 64.0))
                 (k (abs (+ k0 (* u (+ a (* u (+ b (* u c)))))))))
            (loop (+ i 1) (max m k)))))))

;;; --- interface in file terms ----------------------------------------------
;;;
;;; An end is (x y angle radius cx cy): compass degrees pointing out of the
;;; track, with radius 0 for straight. End 0 is left against its angle.

(define (deg->rad d) (/ (* d pi) 180.0))

(define (signed-curvature px py travel r cx cy)
  (if (= r 0.0)
      0.0
      (let ((hx (sin travel)) (hy (cos travel))
            (vx (- cx px)) (vy (- cy py)))
        (if (> (- (* hx vy) (* hy vx)) 0.0) (/ 1.0 r) (/ -1.0 r)))))

;; Returns an opaque solution, or #f. guess is an earlier solution, which makes
;; solving while dragging about fifty times faster.
(define (cornu-solve e0 e1 #!optional guess)
  (let* ((x0 (car e0)) (y0 (cadr e0)) (x1 (car e1)) (y1 (cadr e1))
         (t0 (deg->rad (+ (caddr e0) 180.0)))
         (t1 (deg->rad (caddr e1)))
         (k0 (signed-curvature x0 y0 t0 (list-ref e0 3)
                               (list-ref e0 4) (list-ref e0 5)))
         (k1 (signed-curvature x1 y1 t1 (list-ref e1 3)
                               (list-ref e1 4) (list-ref e1 5)))
         (th0 (- (/ pi 2.0) t0))
         (th1 (- (/ pi 2.0) t1))
         (s (solve-cornu x0 y0 th0 k0 x1 y1 th1 k1
                         (and guess (car guess)))))
    (and s (list s x0 y0 th0 k0 x1 y1))))

;; The curve is worked out from its start, so its far end can miss the end
;; asked for by a few millionths; that end is put exactly where it belongs, so
;; that a curve ending on another track meets it there and does not cross it.
(define (cornu-polyline sol n)
  (let ((pts (cornu-points (car sol) (cadr sol) (caddr sol)
                           (list-ref sol 3) (list-ref sol 4) n)))
    (if (and (> (length sol) 6) (pair? pts))
        (let loop ((l pts))
          (if (null? (cdr l))
              (list (cons (list-ref sol 5) (list-ref sol 6)))
              (cons (car l) (loop (cdr l)))))
        pts)))

(define (cornu-solution-length sol) (vector-ref (car sol) 0))
(define (cornu-solution-min-radius sol)
  (cornu-min-radius (car sol) (list-ref sol 4)))

) ; module
