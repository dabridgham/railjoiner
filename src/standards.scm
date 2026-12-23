;;; standards.scm - checks a module against its modular standard.
;;; Pure Scheme, no UI. Free-moN rules are from "Standards and Recommendations",
;;; version 20230206 (free-mon.net), and "S" numbers below follow its sections.
;;;
;;; An issue is (level where text). issue differs from a rule, suggestion differs
;;; from a recommendation, and note needs a person to judge. Main line rules are
;;; notes, because the model does not yet know which track is main line.
;;;
;;; Builders are often loose about these on purpose, so issues only point things
;;; out: they never block anything, and the wording should stay matter-of-fact.

(module rj-standards
  (module-issues nearest-edge outline-edges)

(import scheme (chicken base) (chicken format) (chicken string)
        rj-node rj-geometry rj-model)

(define min-width 12.0)                 ; S1.1
(define fascia-clearance 4.0)           ; S2
(define straight-run 4.0)               ; S2
(define double-spacing 1.125)           ; S2
(define min-radius 22.0)                ; S2, main line
(define max-grade 2.0)                  ; S2, main line, percent
(define height-step 0.75)               ; S1.2: graded modules' ends differ by these
(define max-height 12.0)                ; S1.2: 62 in, above the nominal 50 in
(define level-tolerance 0.005)          ; inches
(define spacing-tolerance 0.03)
(define square-tolerance 1.0)           ; degrees
(define inside 0.001)


(define (angle-gap a b)
  (let ((d (- a b)))
    (abs (- d (* 360.0 (floor (/ (+ d 180.0) 360.0)))))))

;; An outline without the corners it runs straight through. Each corner left
;; out lies on the edge that takes its place, so a fine curve stays one.
(define (without-idle-corners ring)
  (let ((on? (lambda (between a b)
               (let loop ((l between))
                 (or (null? l) (and (< (segment-distance (car l) a b) straight-enough) (loop (cdr l)))))))
        (last-of (lambda (l) (list-ref l (- (length l) 1)))))
    (if (< (length ring) 4)
        ring
        ;; Begun at a corner that turns, so that no edge is cut where the list starts.
        (let* ((start (let loop ((l ring) (prev (last-of ring)) (n 0))
                        (cond ((null? l) 0)
                              ((on? (list (car l)) prev (if (null? (cdr l)) (car ring) (cadr l)))
                               (loop (cdr l) (car l) (+ n 1)))
                              (else n))))
               (l (append (list-tail ring start) (take-first ring start)))
               (closed (append (cdr l) (list (car l)))))
          (let loop ((l closed) (from (car l)) (between '()) (out (list (car l))))
            (cond ((null? (cdr l)) (if (< (length out) 3) ring (reverse out)))
                  ((on? (cons (car l) between) from (cadr l))
                   (loop (cdr l) from (cons (car l) between) out))
                  (else (loop (cdr l) (car l) '() (cons (car l) out)))))))))

(define (take-first l n) (if (= n 0) '() (cons (car l) (take-first (cdr l) (- n 1)))))
(define straight-enough 0.005)          ; inches

;; Merges chords of an outline that lie along one straight edge, so that an
;; edge broken up by import still measures as one.
(define (outline-edges ring)
  (let* ((outline (without-idle-corners ring))
         (closed (append outline (list (car outline))))
         (pairs (let loop ((p closed) (out '()))
                  (if (null? (cdr p))
                      (reverse out)
                      (loop (cdr p) (cons (list (car p) (cadr p)) out))))))
    pairs))

(define (nearest-edge outline pos)
  (let loop ((e (outline-edges outline)) (best #f) (best-d 1e30))
    (if (null? e)
        best
        (let ((d (segment-distance pos (car (car e)) (cadr (car e)))))
          (if (< d best-d)
              (loop (cdr e) (car e) d)
              (loop (cdr e) best best-d))))))

(define (edge-normal-angle edge)
  (let* ((a (car edge)) (b (cadr edge))
         (dx (- (car b) (car a))) (dy (- (cadr b) (cadr a))))
    ;; Either normal will do; the caller compares modulo 180 degrees.
    (/ (* 180.0 (atan dy (- dx))) pi)))

(define (track-items m)
  (mapcat (lambda (s)
            (keep (lambda (x)
                    (and (pair? x)
                         (memq (car x) '(straight curve cornu bezier turnout))))
                  (cdr s)))
          (module-sections m)))

(define (item-by-id items id)
  (let ((f (keep (lambda (t) (equal? (value t 'id) id)) items)))
    (and (pair? f) (car f))))

;; The end of a track nearest a point.
(define (end-near item pos)
  (let loop ((e (entries item 'end)) (best #f) (best-d 1e30))
    (if (null? e)
        best
        (let ((d (dist (args (car e) 'pos) pos)))
          (if (< d best-d) (loop (cdr e) (car e) d) (loop (cdr e) best best-d))))))

;; The end straight across from this one, and its distance, as (end . length),
;; or #f. An end opposite it, along the line between them, covers plain straights,
;; Cornu curves laid straight, sectional pieces imported as turnouts, and the
;; through route of a real turnout.
(define (straight-across item end)
  (let ((a (args end 'pos)))
    (let loop ((c (entries item 'end)))
      (if (null? c)
          #f
          (let* ((other (car c))
                 (b (args other 'pos))
                 (len (dist a b)))
            (if (and (> len 0.0)
                     (let ((bearing (/ (* 180.0 (atan (- (car a) (car b))
                                                      (- (cadr a) (cadr b))))
                                       pi)))
                       (and (< (angle-gap (value end 'angle) bearing) 0.2)
                            (< (angle-gap (value other 'angle)
                                          (+ bearing 180.0))
                               0.2))))
                (cons other len)
                (loop (cdr c))))))))

;; Straight distance inward from an end, following connected straight track.
(define (straight-run-from items item start-end)
  (let loop ((item item) (end start-end) (total 0.0) (seen '()))
    (let ((across (straight-across item end)))
      (if (or (not across) (memv (value item 'id) seen))
          total
          (let* ((other (car across))
                 (sofar (+ total (cdr across)))
                 (to (value other 'to #f))
                 (next (and to (item-by-id items to))))
            (if (or (not next) (>= sofar straight-run))
                sofar
                (loop next (end-near next (args other 'pos)) sofar
                      (cons (value item 'id) seen))))))))

(define (where e) (sprintf "Endplate ~a" (value e 'name)))

;;; Heights are railhead heights above the standard's 50 in, at each track
;;; end as `elevation`, 0 where there is none.

(define (end-height e) (value e 'elevation 0.0))

(define (item-length item)
  (let ((t (keep (lambda (pl) (eq? (car pl) 't)) (item-polylines item))))
    (if (pair? t)
        (let loop ((l (cddr (car t))) (sum 0.0))
          (if (or (null? l) (null? (cdr l))) sum (loop (cdr l) (+ sum (dist (car l) (cadr l))))))
        0.0)))

;; How far from level the track runs within 4 in of an endplate end, in
;; inches: following each piece to its other end, and on through `to`.
(define (level-run-off items item start-end)
  (let ((z0 (end-height start-end)))
    (let loop ((item item) (end start-end) (sofar 0.0) (worst 0.0) (seen '()))
      (let* ((others (keep (lambda (e) (not (eq? e end))) (entries item 'end)))
             (other (and (= (length others) 1) (car others)))
             (len (item-length item)))
        (if (or (not other) (memv (value item 'id) seen) (<= len 0.0))
            worst
            (let* ((zin (end-height end)) (zout (end-height other))
                   (far (if (>= (+ sofar len) straight-run)
                            (+ zin (* (- zout zin) (/ (- straight-run sofar) len)))
                            zout))
                   (worst (max worst (abs (- zin z0)) (abs (- far z0))))
                   (to (value other 'to #f))
                   (next (and to (item-by-id items to))))
              (if (or (not next) (>= (+ sofar len) straight-run))
                  worst
                  (loop next (end-near next (args other 'pos)) (+ sofar len) worst
                        (cons (value item 'id) seen)))))))))

(define (grade-issues items)
  (mapcat
   (lambda (t)
     (let ((ends (entries t 'end)))
       (if (and (memq (car t) '(straight curve cornu bezier)) (= (length ends) 2))
           (let* ((len (item-length t))
                  (g (if (> len 0.0)
                         (* 100.0 (/ (abs (- (end-height (cadr ends)) (end-height (car ends)))) len))
                         0.0)))
             (if (> g (+ max-grade 0.005))
                 (list (list 'note (sprintf "Track ~a" (value t 'id))
                             (sprintf "Grade ~a% is over 2%, if this is main line" (round2 g))))
                 '()))
           '())))
   items))

(define (round2 x) (/ (round (* x 100.0)) 100.0))

;; S1.2: the high end a multiple of 3/4 in above the low end, and no
;; higher than 62 in from the floor.
(define (height-issues m items)
  (let* ((plates (module-endplates m))
         (heights (map (lambda (e)
                         (let ((ends (filter-map* (lambda (x) x)
                                                  (plate-ends e (lambda (id) (item-by-id items id))))))
                           (and (pair? ends) (end-height (car ends)))))
                       plates))
         (known (filter-map* (lambda (x) x) heights))
         (low (if (pair? known) (apply min known) 0.0)))
    (mapcat
     (lambda (e z)
       (if (not z)
           '()
           (let* ((up (- z low))
                  (steps (/ up height-step)))
             (append
              (if (> (abs (- steps (round steps))) (/ 0.01 height-step))
                  (list (list 'issue (where e)
                              (sprintf "The standard asks for endplates a multiple of 3/4 in apart in height; this is ~a in above the lowest"
                                       (round3 up))))
                  '())
              (if (> z (+ max-height level-tolerance))
                  (list (list 'issue (where e)
                              (sprintf "The standard allows railhead at most 62 in from the floor; this is ~a in"
                                       (round3 (+ 50.0 z)))))
                  '())))))
     plates heights)))

(define (endplate-issues m items e)
  (let* ((w (where e))
         (pos (args e 'pos))
         (sections (keep (lambda (s) (equal? (value s 'name) (value e 'section)))
                         (module-sections m)))
         (outline (if (pair? sections)
                      (section-polygon (entry m 'sketch) (car sections))
                      '()))
         (edge (and (>= (length outline) 2) (nearest-edge outline pos)))
         (tracks (filter-map* (lambda (t) (item-by-id items (cadr t)))
                              (entries e 'track)))
         (ends (filter-map* (lambda (x) x)
                            (plate-ends e (lambda (id) (item-by-id items id)))))
         (positions (map (lambda (x) (args x 'pos)) ends)))
    (append
     (if (entry e 'proposed)
         (list (list 'note w "Proposed during import; please confirm"))
         '())
     (if (null? tracks)
         (list (list 'issue w "No track crosses this endplate"))
         '())
     (if (> (length tracks) 2)
         (list (list 'issue w "The standard allows single or double track here"))
         '())
     (if (= (length positions) 2)
         (let ((d (dist (car positions) (cadr positions))))
           (if (> (abs (- d double-spacing)) spacing-tolerance)
               (list (list 'issue w
                           (sprintf "The standard asks for 1.125 in double track spacing; this is ~a in"
                                    (round3 d))))
               '()))
         '())
     (if edge
         (let ((width (dist (car edge) (cadr edge))))
           (append
            (if (< (+ width inside) min-width)
                (list (list 'issue w
                            (sprintf "The standard asks for at least 12 in of width; this is ~a in"
                                     (round3 width))))
                '())
            (mapcat
             (lambda (p)
               (let ((clear (min (dist p (car edge)) (dist p (cadr edge)))))
                 (if (< (+ clear inside) fascia-clearance)
                     (list (list 'issue w
                                 (sprintf "The standard asks for 4 in from the fascia; this is ~a in"
                                          (round3 clear))))
                     '())))
             positions)
            (let* ((normal (edge-normal-angle edge))
                   (a (value e 'angle))
                   (off (min (angle-gap a normal)
                             (angle-gap a (+ normal 180.0)))))
              (if (> off square-tolerance)
                  (list (list 'issue w
                              (sprintf "The standard asks for track square to the endplate; this is ~a degrees off"
                                       (round3 off))))
                  '()))))
         (list (list 'note w "No outline, so width and clearances are unchecked")))
     (if (and (= (length ends) 2)
              (> (abs (- (end-height (car ends)) (end-height (cadr ends)))) level-tolerance))
         (list (list 'issue w "The two tracks are at different heights here"))
         '())
     (mapcat
      (lambda (t x)
        (let ((off (level-run-off items t x)))
          (if (> off level-tolerance)
              (list (list 'issue w
                          (sprintf "The standard asks for level track for 4 in from the endplate; this changes ~a in"
                                   (round3 off))))
              '())))
      tracks ends)
     (mapcat
      (lambda (t x)
        (let ((run (straight-run-from items t x)))
          (if (< (+ run inside) straight-run)
              (list (list 'issue w
                          (sprintf "The standard asks for 4 in of straight track; this is ~a in"
                                   (round3 run))))
              '())))
      tracks ends))))

(define (filter-map* proc l)
  (let loop ((l l) (out '()))
    (if (null? l)
        (reverse out)
        (let ((v (proc (car l))))
          (loop (cdr l) (if v (cons v out) out))))))

(define (round3 x) (/ (round (* x 1000.0)) 1000.0))

(define (radius-issues items)
  (mapcat
   (lambda (t)
     (let ((r (case (car t)
                ((curve) (abs (value t 'radius)))
                ((cornu bezier) (geometry-min-radius t))
                (else #f))))
       (if (and r (< r min-radius))
           (list (list 'note (sprintf "Track ~a" (value t 'id))
                       (sprintf "Radius ~a in is under 22 in, if this is main line"
                                (round3 r))))
           '())))
   items))

(define (free-mon-issues m)
  (let ((items (track-items m)))
    (append
     (if (null? (module-endplates m))
         (list (list 'note "Module" "No endplates yet"))
         '())
     (mapcat (lambda (e) (endplate-issues m items e)) (module-endplates m))
     (height-issues m items)
     (radius-issues items)
     (grade-issues items))))

;; Issues for a module under its own standard.
(define (module-issues m)
  (if (eq? (value m 'standard) 'free-mon)
      (free-mon-issues m)
      (list (list 'note "Module"
                  (sprintf "No checks for standard ~a" (value m 'standard))))))

) ; module
