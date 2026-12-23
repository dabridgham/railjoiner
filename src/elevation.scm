;;; elevation.scm - heights of track, solved from the heights and grades set.
;;; Pure Scheme, no UI.
;;;
;;; Track is a graph: nodes are the points pieces meet at, edges the pieces,
;;; each with its length along the track. Heights are railhead heights in
;;; inches above the standard's (Free-moN's 50 in), so flat track is 0.
;;;
;;; Some heights are set (fixed) and some pieces' grades. Between them track
;;; runs at an even grade: the solve keeps the grade as nearly the same as it
;;; can wherever track runs through a point, from one piece into the next. At
;;; a turnout's points each route leaving carries on the grade of the track
;;; leading in, unless a grade or height set further on says otherwise; a
;;; dead end carries on as it came. With nothing set, track is flat.
;;;
;;; It is a least-squares problem, linear in the heights: what is set is held
;;; with a heavy weight, and anything set that cannot hold with the rest is
;;; told rather than forced.

(module rj-elevation
  (solve-heights height-conflict)

(import scheme (chicken base))

(define heavy 1e6)                      ; the weight of what is set
(define grade-pull 1e-6)                ; toward level, where nothing decides
(define height-pull 1e-6)               ; toward 0, where nothing anchors
(define conflict 1e-3)                  ; inches off before set values disagree

;; Gaussian elimination with partial pivoting, in place. a is a vector of rows.
(define (solve-linear! a b n)
  (do ((col 0 (+ col 1))) ((= col n))
    (let ((p (let scan ((r col) (best col))
               (cond ((= r n) best)
                     ((> (abs (vector-ref (vector-ref a r) col))
                         (abs (vector-ref (vector-ref a best) col)))
                      (scan (+ r 1) r))
                     (else (scan (+ r 1) best))))))
      (let ((t (vector-ref a col))) (vector-set! a col (vector-ref a p)) (vector-set! a p t))
      (let ((t (vector-ref b col))) (vector-set! b col (vector-ref b p)) (vector-set! b p t))
      (let* ((row (vector-ref a col)) (d (vector-ref row col)))
        (unless (= d 0.0)
          (do ((r (+ col 1) (+ r 1))) ((= r n))
            (let* ((other (vector-ref a r)) (f (/ (vector-ref other col) d)))
              (unless (= f 0.0)
                (do ((k col (+ k 1))) ((= k n))
                  (vector-set! other k (- (vector-ref other k) (* f (vector-ref row k)))))
                (vector-set! b r (- (vector-ref b r) (* f (vector-ref b col)))))))))))
  (let ((x (make-vector n 0.0)))
    (do ((i (- n 1) (- i 1))) ((< i 0) x)
      (let* ((row (vector-ref a i))
             (s (let loop ((k (+ i 1)) (s (vector-ref b i)))
                  (if (= k n) s (loop (+ k 1) (- s (* (vector-ref row k) (vector-ref x k))))))))
        (vector-set! x i (if (= (vector-ref row i) 0.0) 0.0 (/ s (vector-ref row i))))))))

;; nodes: a list of keys, compared with equal?.
;; edges: a list of (a b length), a and b nodes.
;; pairs: a list of (v i j) or (v i j weight): track runs through node v
;; from edge i into edge j, holding its grade with that weight (1 unless
;; given).
;; fixed: a list of (node height tag).
;; grades: a list of (i percent tag), the grade of edge i rising from its a to b.
;; Returns (heights . conflicts): ((node . height) ...), and the tags of what
;; was set but does not hold.
(define (solve-heights nodes edges pairs fixed grades)
  (let* ((n (length nodes))
         (index (let loop ((l nodes) (i 0) (out '()))
                  (if (null? l) out (loop (cdr l) (+ i 1) (cons (cons (car l) i) out)))))
         (ix (lambda (node) (cdr (assoc node index))))
         (ev (list->vector edges))
         (len (lambda (i) (max 0.05 (caddr (vector-ref ev i)))))
         (a (make-vector n #f))
         (b (make-vector n 0.0)))
    (do ((i 0 (+ i 1))) ((= i n)) (vector-set! a i (make-vector n 0.0)))
    ;; Adds w (r . x - t)^2, r given as ((index . coefficient) ...).
    (define (add! r t w)
      (for-each
       (lambda (p)
         (let ((row (vector-ref a (car p))))
           (for-each (lambda (q)
                       (vector-set! row (car q) (+ (vector-ref row (car q)) (* w (cdr p) (cdr q)))))
                     r)
           (vector-set! b (car p) (+ (vector-ref b (car p)) (* w (cdr p) t)))))
       r))
    ;; The grade of edge i rising from its a to b, as coefficients per inch.
    (define (grade-row i)
      (let ((e (vector-ref ev i)) (l (len i)))
        (if (equal? (car e) (cadr e))
            '()
            (list (cons (ix (car e)) (/ -1.0 l)) (cons (ix (cadr e)) (/ 1.0 l))))))
    ;; The grade of edge i in the direction leaving node v.
    (define (grade-from i v)
      (let ((r (grade-row i)))
        (if (equal? (car (vector-ref ev i)) v) r (map (lambda (p) (cons (car p) (- (cdr p)))) r))))
    (define (scale r k) (map (lambda (p) (cons (car p) (* k (cdr p)))) r))
    ;; Track joined to no height set anywhere is held near 0, so it does
    ;; not float; track that is is left to its heights.
    (let ((group (make-vector n #f)))
      (define (root i) (let ((g (vector-ref group i))) (if g (let ((r (root g))) (vector-set! group i r) r) i)))
      (for-each (lambda (e) (let ((a (root (ix (car e)))) (b (root (ix (cadr e)))))
                                     (unless (= a b) (vector-set! group a b))))
                edges)
      (let ((anchored (map (lambda (f) (root (ix (car f)))) fixed)))
        (do ((i 0 (+ i 1))) ((= i n))
          (unless (memv (root i) anchored) (add! (list (cons i 1.0)) 0.0 height-pull)))))
    (do ((i 0 (+ i 1))) ((= i (vector-length ev)))
      (add! (grade-row i) 0.0 (* grade-pull (len i))))
    ;; Running through v from i into j, the grade into v along i is the
    ;; grade leaving v along j: their sum leaving v is 0.
    (for-each (lambda (p)
                (let ((v (car p)) (i (cadr p)) (j (caddr p))
                      (w (if (pair? (cdddr p)) (cadddr p) 1.0)))
                  (add! (append (grade-from i v) (grade-from j v)) 0.0 w)))
              pairs)
    (for-each (lambda (f) (add! (list (cons (ix (car f)) 1.0)) (cadr f) heavy)) fixed)
    ;; A grade, held as the rise over the edge, in inches.
    (for-each (lambda (g)
                (let ((i (car g)))
                  (add! (scale (grade-row i) (len i)) (* (len i) (/ (cadr g) 100.0)) heavy)))
              grades)
    (let* ((x (solve-linear! a b n))
           (h (lambda (node) (vector-ref x (ix node))))
           (heights (map (lambda (node) (cons node (vector-ref x (ix node)))) nodes))
           (off-fixed (let loop ((l fixed) (out '()))
                        (cond ((null? l) out)
                              ((> (abs (- (h (caar l)) (cadar l))) conflict)
                               (loop (cdr l) (cons (caddr (car l)) out)))
                              (else (loop (cdr l) out)))))
           (off-grades (let loop ((l grades) (out '()))
                         (if (null? l)
                             out
                             (let* ((e (vector-ref ev (caar l)))
                                    (rise (- (h (cadr e)) (h (car e)))))
                               (loop (cdr l)
                                     (if (> (abs (- rise (* (len (caar l)) (/ (cadar l) 100.0))))
                                            conflict)
                                         (cons (caddr (car l)) out)
                                         out)))))))
      (cons heights (reverse (append off-grades off-fixed))))))

;; Whether two heights differ enough to be told apart.
(define (height-conflict a b) (> (abs (- a b)) conflict))

) ; module
