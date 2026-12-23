;;; checks.scm - what a layout's planner should know, found from the layout:
;;; endplates left open or nearly meeting, tracks that do not line up across a
;;; joint, modules over each other or over the venue's walls and obstructions,
;;; narrow aisles, MSS runs, and the totals and inventory. Pure Scheme, no UI.
;;;
;;; Each check is (level where text marks), as a module's are. Marks say where
;;; it is, as an alist of (instances names), (plates (instance plate) ...),
;;; (points (x y) ...), (spans (x1 y1 x2 y2) ...) and (polys points ...).

(module rj-checks
  (layout-checks layout-pinches layout-figures layout-inventory
   layout-aisle default-aisle default-narrowest narrowest-way layout-units length-text
   module-mainline pair-tracks)

(import scheme (chicken base) (chicken format) (chicken string)
        rj-sexp rj-node rj-geometry rj-model rj-layout rj-venue)

(define (any? pred l) (and (pair? l) (or (pred (car l)) (any? pred (cdr l)))))

;; Aisles narrower than this are pointed out, unless the layout says otherwise.
(define default-aisle 36.0)             ; inches
;; A gap narrower than this is no way through, so not an aisle: modules set back
;; to back, or a module against a wall. The settings may say otherwise.
(define default-narrowest 12.0)
(define narrowest-way (make-parameter default-narrowest))
;; Endplates this near and this square to each other, but not meeting, were
;; probably meant to.
(define near-reach 2.0)
(define near-turn 10.0)
;; Tracks this near across a joint are the same track out of line, not a stub.
(define out-of-line 1.0)
(define met 0.01)
;; How far one thing must reach into another to overlap it.
(define overlap-depth 0.05)
;; More than this many of one kind are told as one.
(define gather-over 5)

(define (layout-aisle s) (value s 'aisle default-aisle))

;; The units a layout's lengths are told in: its venue's, or feet.
(define (layout-units s)
  (let ((v (layout-venue s))) (if v (value v 'display-units 'feet) 'feet)))

;;; --- words ------------------------------------------------------------------

;; v to at most this many places, without trailing zeros.
(define (num v places)
  (let* ((k (expt 10 places))
         (n (inexact->exact (floor (+ (* (abs v) k) 0.5))))
         (whole (quotient n k))
         (frac (let pad ((t (number->string (remainder n k))))
                 (if (< (string-length t) places) (pad (string-append "0" t)) t)))
         (frac (let strip ((t frac))
                 (if (and (> (string-length t) 0)
                          (char=? (string-ref t (- (string-length t) 1)) #\0))
                     (strip (substring t 0 (- (string-length t) 1)))
                     t))))
    (string-append (if (and (< v 0) (> n 0)) "-" "")
                   (number->string whole)
                   (if (string=? frac "") "" (string-append "." frac)))))

;; A length in inches, as the venue's units show it: 2' 10.5", 0.86 m.
(define (length-text v units)
  (case units
    ((metres) (string-append (num (* v 0.0254) 2) " m"))
    ((inch) (string-append (num v 1) " in"))
    (else
     (let* ((a (abs v))
            (ft (inexact->exact (floor (/ a 12.0))))
            (in (/ (floor (+ (* 10.0 (- a (* 12.0 ft))) 0.5)) 10.0))
            (ft (if (>= in 12.0) (+ ft 1) ft))
            (in (if (>= in 12.0) 0.0 in)))
       (string-append (if (< v 0) "-" "")
                      (cond ((= ft 0) (string-append (num in 1) "\""))
                            ((= in 0.0) (sprintf "~a'" ft))
                            (else (sprintf "~a' ~a\"" ft (num in 1)))))))))

;; A small length, such as a gap at a joint: inches, or millimetres.
(define (small-text v units)
  (if (eq? units 'metres)
      (string-append (num (* v 25.4) 1) " mm")
      (string-append (num v 2) " in")))

(define (plural n one many) (if (= n 1) one (sprintf "~a ~a" n many)))

;; Several checks of one kind told as one, when there are many.
(define (gather items level text)
  (if (> (length items) gather-over)
      (list (list level "Layout" (sprintf text (length items))
                  (merge-marks (map cadddr items))))
      items))

(define (merge-marks ms)
  (let ((keys '(instances plates points spans polys)))
    (keep (lambda (k) (pair? (cdr k)))
          (map (lambda (key)
                 (cons key (mapcat (lambda (m) (let ((e (assq key m))) (if e (cdr e) '()))) ms)))
               keys))))

;;; --- plane helpers ------------------------------------------------------------

(define (wrap180 a) (- a (* 360.0 (floor (/ (+ a 180.0) 360.0)))))

(define (bbox pts)
  (let loop ((l pts) (x0 +inf.0) (y0 +inf.0) (x1 -inf.0) (y1 -inf.0))
    (if (null? l)
        (vector x0 y0 x1 y1)
        (let ((x (caar l)) (y (cadar l)))
          (loop (cdr l) (min x0 x) (min y0 y) (max x1 x) (max y1 y))))))

(define (boxes-near? a b reach)
  (and (<= (vector-ref a 0) (+ (vector-ref b 2) reach))
       (<= (vector-ref b 0) (+ (vector-ref a 2) reach))
       (<= (vector-ref a 1) (+ (vector-ref b 3) reach))
       (<= (vector-ref b 1) (+ (vector-ref a 3) reach))))

(define (in-box? b p reach)
  (and (<= (- (vector-ref b 0) reach) (car p) (+ (vector-ref b 2) reach))
       (<= (- (vector-ref b 1) reach) (cadr p) (+ (vector-ref b 3) reach))))

;; A polygon's sides as (a b), closing it, without any of no length.
(define (sides poly)
  (if (null? poly)
      '()
      (let loop ((l poly) (out '()))
        (if (null? l)
            (reverse out)
            (let ((a (car l)) (b (if (null? (cdr l)) (car poly) (cadr l))))
              (loop (cdr l) (if (> (dist a b) 1e-9) (cons (list a b) out) out)))))))

;; Where sides a-b and c-d cross each other, well away from their ends and not
;; lying along each other; #f if they do not.
(define (crossing a b c d)
  (let* ((rx (- (car b) (car a))) (ry (- (cadr b) (cadr a)))
         (sx (- (car d) (car c))) (sy (- (cadr d) (cadr c)))
         (lr (sqrt (+ (* rx rx) (* ry ry)))) (ls (sqrt (+ (* sx sx) (* sy sy))))
         (den (- (* rx sy) (* ry sx))))
    (and (> (abs den) (* 0.01 lr ls))
         (let* ((qx (- (car c) (car a))) (qy (- (cadr c) (cadr a)))
                (t (/ (- (* qx sy) (* qy sx)) den))
                (u (/ (- (* qx ry) (* qy rx)) den))
                (et (/ overlap-depth lr)) (eu (/ overlap-depth ls)))
           (and (< et t (- 1.0 et)) (< eu u (- 1.0 eu))
                (list (+ (car a) (* t rx)) (+ (cadr a) (* t ry))))))))

(define (edge-distance p ss)
  (foldl (lambda (best s) (min best (segment-distance p (car s) (cadr s)))) +inf.0 ss))

;; A point of one polygon well inside another, or a place where their sides
;; cross: somewhere the two overlap, or #f.
(define (overlap-at pa sa pb sb)
  (or (let loop ((l sa))
        (and (pair? l)
             (or (let inner ((m sb))
                   (and (pair? m)
                        (or (crossing (caar l) (cadar l) (caar m) (cadar m))
                            (inner (cdr m)))))
                 (loop (cdr l)))))
      (deep-point pa pb sb)
      (deep-point pb pa sa)
      ;; Laid flush, as modules of one width are, neither has a corner inside
      ;; the other nor a side crossing it.
      (deep-point (inner-points pa (* 1.5 overlap-depth)) pb sb)
      (deep-point (inner-points pb (* 1.5 overlap-depth)) pa sa)))

(define (deep-point pts poly ss)
  (let loop ((l pts))
    (and (pair? l)
         (if (and (point-in-polygon? (car l) poly)
                  (> (edge-distance (car l) ss) overlap-depth))
             (car l)
             (loop (cdr l))))))

;;; --- what the checks work from ------------------------------------------------

;; Everything the checks look at, found once per layout: a layout is never
;; changed, only replaced, so the last one's answers are kept.
(define-record-type survey
  (make-survey checks pinches figures inventory)
  survey?
  (checks survey-checks)
  (pinches survey-pinches)
  (figures survey-figures)
  (inventory survey-inventory))

(define last-layout #f)
(define last-survey #f)
(define last-gap #f)                    ; the narrowest way through it was made with

(define (survey-of s)
  (if (and (eq? s last-layout) (eqv? last-gap (narrowest-way)))
      last-survey
      (let ((v (make-survey* s)))
        (set! last-layout s)
        (set! last-gap (narrowest-way))
        (set! last-survey v)
        v)))

(define (layout-checks s) (survey-checks (survey-of s)))
;; Each aisle narrower than the layout's aisle width, at its narrowest, as
;; (width (x y) (x y)).
(define (layout-pinches s) (survey-pinches (survey-of s)))
(define (layout-figures s) (survey-figures (survey-of s)))
(define (layout-inventory s) (survey-inventory (survey-of s)))

;; A section placed: (instance section polygon sides box).
(define (outline i name poly)
  (let ((ss (sides poly))) (list i name poly ss (bbox poly))))
(define (o-instance o) (car o))
(define (o-poly o) (caddr o))
(define (o-sides o) (cadddr o))
(define (o-box o) (list-ref o 4))

(define (make-survey* s)
  (let* ((units (layout-units s))
         (places (layout-places s))
         (modules (map (lambda (p) (cons (value p 'instance) (placed-module s p))) places))
         ;; A separable module is placed as pieces; counted, it is one module,
         ;; its first piece placed standing for it, with all its pieces.
         (group-of (map (lambda (p) (cons (value p 'instance) (place-group p))) places))
         (wholes (let loop ((ps places) (out '()))
                   (if (null? ps)
                       (reverse out)
                       (let ((g (place-group (car ps))))
                         (loop (cdr ps)
                               (if (assoc g out)
                                   out
                                   (cons (list g (placed-module s (car ps))
                                               (map car (keep (lambda (e) (equal? (cdr e) g)) group-of)))
                                         out)))))))
         (plates (layout-plates s))
         (joins (find-connections s))
         (outer (keep (lambda (c) (not (equal? (cdr (assoc (caar c) group-of))
                                               (cdr (assoc (caadr c) group-of)))))
                      joins))
         (outlines (map (lambda (o) (outline (car o) (cadr o) (caddr o)))
                        (placed-outlines s)))
         (venue (layout-venue s))
         (areas (if venue (venue-areas venue) '()))
         (rooms (map (lambda (a) (outline "" (car a) (cadr a)))
                     (keep (lambda (a) (not (caddr a))) areas)))
         (blocks (map (lambda (a) (outline "" (car a) (cadr a)))
                      (keep caddr areas)))
         (strokes (if venue (venue-strokes venue) '()))
         (wall? (wall-test strokes))
         (partitions (lone-walls strokes (append rooms blocks)))
         (pinches (find-pinches outlines rooms blocks (layout-aisle s) wall? partitions)))
    (make-survey
     (append (plate-checks plates joins units)
             (overlap-checks outlines)
             (venue-checks outlines rooms blocks wall? partitions)
             (pinch-checks pinches (layout-aisle s) units)
             (mss-checks wholes outer group-of)
             (power-checks wholes))
     pinches
     (figures modules wholes outer units)
     (inventory (map (lambda (w) (cons (car w) (cadr w))) wholes)))))

;; The walls that close off no area, a partition or a room left open at its
;; doorway say, as sides.
(define (lone-walls strokes areas)
  (let ((round (mapcat o-sides areas)))
    (keep (lambda (s)
            (not (< (edge-distance (list (/ (+ (caar s) (caadr s)) 2.0) (/ (+ (cadar s) (cadadr s)) 2.0)) round)
                    overlap-depth)))
          (mapcat (lambda (k)
                    (if (eq? (car k) 'edge)
                        (let loop ((l (cadr k)) (out '()))
                          (if (or (null? l) (null? (cdr l)))
                              (reverse out)
                              (loop (cdr l) (if (> (dist (car l) (cadr l)) 1e-9) (cons (list (car l) (cadr l)) out) out))))
                        '()))
                  strokes))))

;; Whether a side of a room is a wall, rather than the boundary of the space
;; allotted: it is a boundary when it lies along a line marked so.
(define (wall-test strokes)
  (let ((lines (map cadr (keep (lambda (k) (eq? (car k) 'boundary)) strokes))))
    (lambda (side)
      (not (any? (lambda (pl)
                   (let ((on? (lambda (p)
                                (let loop ((l pl))
                                  (and (pair? (cdr l))
                                       (or (< (segment-distance p (car l) (cadr l)) overlap-depth)
                                           (loop (cdr l))))))))
                     (and (on? (car side)) (on? (cadr side))
                          (on? (list (/ (+ (caar side) (caadr side)) 2.0)
                                     (/ (+ (cadar side) (cadadr side)) 2.0))))))
                 lines)))))

;;; --- endplates ------------------------------------------------------------------

(define (plate-key p) (list (car p) (cadr p)))
(define (p-pos p) (caddr p))
(define (p-angle p) (cadddr p))
(define (p-tracks p) (list-ref p 4))
(define (p-real? p) (list-ref p 5))

(define (plate-checks plates joins units)
  (let* ((joined (mapcat (lambda (c) c) joins))
         (open (keep (lambda (p) (not (member (plate-key p) joined))) plates))
         (near (near-misses open))
         (near-keys (mapcat (lambda (n) (list (plate-key (car n)) (plate-key (cadr n)))) near))
         (alone (keep (lambda (p) (not (member (plate-key p) near-keys))) open)))
    (append
     (gather (map (lambda (n) (near-check n units)) near)
             'issue "~a pairs of endplates nearly meet")
     (let ((found (mapcat (lambda (c) (joint-checks c plates units)) joins))
           (of (lambda (level l) (keep (lambda (k) (eq? (car k) level)) l))))
       (append (gather (of 'issue found) 'issue "~a tracks are out of line at joints")
               (gather (of 'note found) 'note "~a joints leave tracks that end there")))
     (gather (map (lambda (p)
                    (list 'note (car p) (sprintf "Endplate ~a joins nothing" (cadr p))
                          (list (list 'plates (plate-key p)) (cons 'points (p-tracks p)))))
                  alone)
             'note "~a endplates join nothing"))))

;; Open endplates of different modules, nearly face to face with a track of
;; each nearly meeting: (a b gap turn), nearest first, each endplate once.
(define (near-misses open)
  (let* ((pairs
          (mapcat
           (lambda (a)
             (mapcat
              (lambda (b)
                (if (string<? (car a) (car b))
                    (let ((turn (abs (wrap180 (- (p-angle a) (+ (p-angle b) 180.0)))))
                          (gap (smallest (mapcat (lambda (p) (map (lambda (q) (dist p q))
                                                                   (p-tracks b)))
                                                  (p-tracks a)))))
                      (if (and (< turn near-turn) (< gap near-reach))
                          (list (list a b gap turn))
                          '()))
                    '()))
              open))
           open)))
    (let loop ((l (sort-on pairs caddr)) (used '()) (out '()))
      (cond ((null? l) (reverse out))
            ((or (member (plate-key (caar l)) used) (member (plate-key (cadar l)) used))
             (loop (cdr l) used out))
            (else (loop (cdr l)
                        (cons (plate-key (caar l)) (cons (plate-key (cadar l)) used))
                        (cons (car l) out)))))))

(define (near-check n units)
  (let ((a (car n)) (b (cadr n)) (gap (caddr n)) (turn (cadddr n)))
    (list 'issue (car a)
          (sprintf "Endplate ~a nearly meets ~a's endplate ~a: ~a apart~a. Dropped near it, the module lines up"
                   (cadr a) (car b) (cadr b) (small-text gap units)
                   (if (> turn 0.05) (sprintf " and ~a° out of square" (num turn 1)) ""))
          (list (list 'instances (car a) (car b))
                (list 'plates (plate-key a) (plate-key b))
                (cons 'points (append (p-tracks a) (p-tracks b)))))))

;; The tracks at a joint: as many on each side, and each meeting one.
(define (joint-checks c plates units)
  (let* ((find (lambda (k) (let ((f (keep (lambda (p) (equal? (plate-key p) k)) plates)))
                             (and (pair? f) (car f)))))
         (a (find (car c))) (b (find (cadr c))))
    (if (not (and a b (p-real? a) (p-real? b)))
        '()
        (let* ((few (if (<= (length (p-tracks a)) (length (p-tracks b))) a b))
               (many (if (eq? few a) b a))
               (pairs (pair-tracks (p-tracks few) (p-tracks many)))
               (askew (keep (lambda (pr) (< met (caddr pr) out-of-line)) pairs))
               (stubs (keep (lambda (t) (not (any? (lambda (pr) (and (equal? (cadr pr) t)
                                                                      (< (caddr pr) out-of-line)))
                                                    pairs)))
                            (p-tracks many)))
               (where (sprintf "~a and ~a" (car a) (car b)))
               (plates (list 'plates (plate-key a) (plate-key b))))
          (append
           (map (lambda (pr)
                  (list 'issue where
                        (sprintf "A track is ~a out of line at the joint" (small-text (caddr pr) units))
                        (list plates (list 'points (car pr) (cadr pr)))))
                askew)
           (if (null? stubs)
               '()
               (list (list 'note where
                           (sprintf "~a meet ~a; ~a at the joint"
                                    (plural (length (p-tracks many)) "One track" "tracks")
                                    (length (p-tracks few))
                                    (if (= (length stubs) 1) "one ends" (sprintf "~a end" (length stubs))))
                           (list plates (cons 'points stubs))))))))))

;; Each of few with one of many, (p q gap), the nearest two paired first.
(define (pair-tracks few many)
  (let loop ((l (sort-on (mapcat (lambda (p) (map (lambda (q) (list p q (dist p q))) many)) few) caddr))
             (out '()))
    (if (null? l)
        (reverse out)
        (let ((pr (car l)))
          (loop (keep (lambda (x) (not (or (eq? (car x) (car pr)) (eq? (cadr x) (cadr pr))))) (cdr l))
                (cons pr out))))))

(define (sort-on l key)
  (if (or (null? l) (null? (cdr l)))
      l
      (let* ((pivot (key (car l)))
             (lo (keep (lambda (x) (< (key x) pivot)) (cdr l)))
             (hi (keep (lambda (x) (>= (key x) pivot)) (cdr l))))
        (append (sort-on lo key) (list (car l)) (sort-on hi key)))))

;;; --- overlaps -------------------------------------------------------------------

;; Modules over each other, once for each pair.
(define (overlap-checks outlines)
  (let loop ((l outlines) (seen '()) (out '()))
    (if (null? l)
        (gather (reverse out) 'issue "~a pairs of modules overlap")
        (let* ((a (car l))
               (hits (keep (lambda (b)
                             (and (not (equal? (o-instance a) (o-instance b)))
                                  (not (member (pair-of a b) seen))
                                  (boxes-near? (o-box a) (o-box b) 0.0)
                                  (overlap-at (o-poly a) (o-sides a) (o-poly b) (o-sides b))))
                           (cdr l)))
               (new (let dedupe ((h hits) (keys '()) (acc '()))
                      (cond ((null? h) (reverse acc))
                            ((member (pair-of a (car h)) keys) (dedupe (cdr h) keys acc))
                            (else (dedupe (cdr h) (cons (pair-of a (car h)) keys)
                                          (cons (car h) acc)))))))
          (loop (cdr l)
                (append (map (lambda (b) (pair-of a b)) new) seen)
                (append (reverse
                         (map (lambda (b)
                                (list 'issue (o-instance a)
                                      (sprintf "Overlaps ~a" (o-instance b))
                                      (list (list 'instances (o-instance a) (o-instance b))
                                            (list 'points (overlap-at (o-poly a) (o-sides a)
                                                                      (o-poly b) (o-sides b))))))
                              new))
                        out))))))

(define (pair-of a b)
  (let ((x (o-instance a)) (y (o-instance b)))
    (if (string<? x y) (list x y) (list y x))))

;; Modules over an obstruction, or through or beyond a wall. Past the
;; boundary of the space, where there is no wall, is only noted.
(define (venue-checks outlines rooms blocks wall? partitions)
  (let ((instances (unique (map o-instance outlines))))
    (append
     (gather
      (mapcat
       (lambda (i)
         (let ((mine (keep (lambda (o) (equal? (o-instance o) i)) outlines)))
           (let ((over (keep (lambda (b)
                               (any? (lambda (o) (and (boxes-near? (o-box o) (o-box b) 0.0)
                                                      (overlap-at (o-poly o) (o-sides o)
                                                                  (o-poly b) (o-sides b))))
                                     mine))
                             blocks)))
             (if (null? over)
                 '()
                 (list (list 'issue i "Stands over an obstruction"
                             (list (list 'instances i) (cons 'polys (map o-poly over)))))))))
       instances)
      'issue "~a modules stand over obstructions")
     (if (and (null? rooms) (null? partitions))
         '()
         (let ((found
          (mapcat
           (lambda (i)
             (let* ((mine (keep (lambda (o) (equal? (o-instance o) i)) outlines))
                    (pts (mapcat o-poly mine))
                    (edges (mapcat o-sides rooms))
                    (outside (if (null? rooms) '() (keep (lambda (p)
                                     (and (not (any? (lambda (r) (point-in-polygon? p (o-poly r))) rooms))
                                          (> (edge-distance p edges) overlap-depth)))
                                   pts)))
                    (crosses (lambda (sides)
                               (any? (lambda (o)
                                       (any? (lambda (s)
                                               (any? (lambda (w) (crossing (car s) (cadr s) (car w) (cadr w)))
                                                     sides))
                                             (o-sides o)))
                                     mine)))
                    (walls (append partitions (keep wall? edges)))
                    (through-wall (crosses walls))
                    (through (or through-wall (crosses edges))))
               (cond ((and (pair? outside) (= (length outside) (length pts)) (not through))
                      (list (list 'note i "Is outside the room" (list (list 'instances i)))))
                     (through-wall
                      (list (list 'issue i "Runs through a wall"
                                  (list (list 'instances i) (cons 'points outside)))))
                     ((or through (pair? outside))
                      (list (list 'note i "Runs past the edge of the space"
                                  (list (list 'instances i) (cons 'points outside)))))
                     (else '()))))
           instances)))
           (append
            (gather (keep (lambda (k) (eq? (car k) 'issue)) found)
                    'issue "~a modules run through a wall")
            (gather (keep (lambda (k) (eq? (car k) 'note)) found)
                    'note "~a modules are outside the room or past the edge of the space")))))))

(define (unique l)
  (let loop ((l l) (out '()))
    (cond ((null? l) (reverse out))
          ((member (car l) out) (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

;;; --- aisles -------------------------------------------------------------------
;;
;; A pinch point is where floor narrows between two things and widens again on
;; either side: a circle across the gap touches both, at opposite ends of its
;; diameter, with nothing inside it. The inside of a corner, which only
;; narrows, has none. Each pair of sides gives at most one place where they
;; come nearest; those that pass are kept, the narrowest of each run along the
;; same two things.

;; A side as a vector: x1 y1 x2 y2 owner nx ny, n being the way it faces
;; open floor: out of a module or obstruction, into a room.
(define (side-vec s owner way)
  (let* ((dx (- (caadr s) (caar s))) (dy (- (cadadr s) (cadar s)))
         (len (sqrt (+ (* dx dx) (* dy dy)))))
    (vector (caar s) (cadar s) (caadr s) (cadadr s) owner
            (/ (* way dy) len) (/ (* way (- dx)) len))))

;; The sides of these outlines, facing out, or in when inward is true.
(define (outline-sides outlines owner inward #!optional (wanted? (lambda (s) #t)))
  (mapcat (lambda (o)
            (let ((way (* (if (> (polygon-area (o-poly o)) 0.0) 1.0 -1.0) (if inward -1.0 1.0))))
              (map (lambda (s) (side-vec s (or owner (o-instance o)) way))
                   (keep wanted? (o-sides o)))))
          ;; A section not yet closed off has no shape.
          (keep (lambda (o) (pair? (o-poly o))) outlines)))

;; Whether q lies on the open side of side a, at p.
(define (facing? a p q)
  (>= (+ (* (- (car q) (car p)) (vector-ref a 5)) (* (- (cadr q) (cadr p)) (vector-ref a 6)))
      (* -0.01 (dist p q))))

;; Aisles are measured to walls, not to the boundary of the space, which
;; people walk past. Only those beside a module count: a gap between two parts
;; of the room, such as bleachers and a wall, is the venue's own business.
(define (find-pinches outlines rooms blocks aisle wall? partitions)
  (let* ((mine (outline-sides outlines #f #f))
         (nm (length mine))
         (sides (list->vector
                 (append mine
                         (outline-sides rooms "wall" #t wall?)
                         (outline-sides blocks "obstruction" #f)
                         ;; A wall on its own has floor either side of it.
                         (map (lambda (s) (side-vec s "wall" 1.0)) partitions)
                         (map (lambda (s) (side-vec s "wall" -1.0)) partitions))))
         (n (vector-length sides)))
    (if (< n 2)
        '()
        (let* ((pad (/ aisle 2.0))
               (grid (make-grid sides aisle pad))
               (free? (lambda (p)
                        (and (not (any? (lambda (o) (and (in-box? (o-box o) p 0.0)
                                                          (point-in-polygon? p (o-poly o))))
                                        outlines))
                             (not (any? (lambda (o) (and (in-box? (o-box o) p 0.0)
                                                          (point-in-polygon? p (o-poly o))))
                                        blocks))
                             (or (null? rooms)
                                 (any? (lambda (o) (point-in-polygon? p (o-poly o))) rooms)))))
               (boxes (grid-boxes grid))
               ;; The square each grown box starts in.
               (ci (vector-map* (lambda (b) (cell-x grid (vector-ref b 0))) boxes))
               (cj (vector-map* (lambda (b) (cell-y grid (vector-ref b 1))) boxes))
               (nx (grid-nx grid))
               (found '()))
          ;; Sides are filed by their boxes grown by half an aisle, so two within
          ;; an aisle of each other share a square; each pair is tried only in
          ;; the first square they share.
          (do ((c 0 (+ c 1))) ((= c (vector-length (grid-cells grid))))
            (let outer ((l (vector-ref (grid-cells grid) c)))
              (when (pair? l)
                (let ((i (car l)))
                  (for-each
                   (lambda (j)
                     (let ((bi (vector-ref boxes i)) (bj (vector-ref boxes j)))
                       (when (and (or (< i nm) (< j nm))
                                  (= c (+ (max (vector-ref ci i) (vector-ref ci j))
                                          (* nx (max (vector-ref cj i) (vector-ref cj j)))))
                                  (boxes-near? bi bj 0.0))
                         (let* ((a (vector-ref sides i)) (b (vector-ref sides j))
                                (pq (closest-points a b))
                                (p (car pq)) (q (cadr pq))
                                (w (dist p q)))
                           (when (and (>= w (narrowest-way)) (< w aisle)
                                      (facing? a p q) (facing? b q p))
                             (let ((m (list (/ (+ (car p) (car q)) 2.0) (/ (+ (cadr p) (cadr q)) 2.0))))
                               (when (and (clear-circle? grid sides m (/ w 2.0) i j)
                                          (free? m))
                                 (set! found (cons (list w p q (owners a b) m a b) found)))))))))
                   (cdr l)))
                (outer (cdr l)))))
          (map (lambda (f) (list (car f) (cadr f) (caddr f)))
               (sort-on (narrowest-runs found aisle) car))))))

(define (owners a b)
  (let ((x (vector-ref a 4)) (y (vector-ref b 4)))
    (if (string<? x y) (list x y) (list y x))))

;; The narrowest of each run of pinches between the same two things, a run
;; being those measured about the same way whose middles lie within an aisle's
;; width of the next. Along an even aisle they may be farther apart: those as
;; wide as each other, beside the same side, are of one run too. Around a
;; corner, the aisle on each side is its own.
;; Measured within 30 degrees of the same way, either way along.
(define (same-way? f g)
  (let* ((d (lambda (h) (let ((p (cadr h)) (q (caddr h)))
                          (list (- (car q) (car p)) (- (cadr q) (cadr p))))))
         (a (d f)) (b (d g)))
    (> (abs (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
       (* 0.866 (sqrt (+ (* (car a) (car a)) (* (cadr a) (cadr a))))
          (sqrt (+ (* (car b) (car b)) (* (cadr b) (cadr b))))))))

(define (narrowest-runs found aisle)
  (let loop ((l (sort-on found car)) (runs '()))
    (if (null? l)
        (map middle-of-narrowest runs)
        (let* ((f (car l))
               (near? (lambda (run) (and (equal? (cadddr (car run)) (cadddr f))
                                         (any? (lambda (g) (and (or (< (dist (list-ref g 4) (list-ref f 4)) aisle)
                                                                    (and (< (abs (- (car g) (car f))) 0.05)
                                                                         (or (memq (list-ref f 5) (list-tail g 5))
                                                                             (memq (list-ref f 6) (list-tail g 5)))))
                                                                (same-way? f g)))
                                               run))))
               (joining (keep near? runs))
               (others (keep (lambda (r) (not (near? r))) runs)))
          ;; The narrowest stays at the head of its run, since l is narrowest first.
          (loop (cdr l)
                (cons (if (null? joining)
                          (list f)
                          (append (concat (sort-on joining (lambda (r) (car (car r)))))
                                  (list f)))
                      others))))))

;; Of the places in a run as narrow as its narrowest, the one nearest the
;; middle of them: along an even aisle, halfway.
(define (middle-of-narrowest run)
  (let* ((w (smallest (map car run)))
         (even (keep (lambda (f) (< (car f) (+ w 0.05))) run))
         (n (exact->inexact (length even)))
         (c (list (/ (apply + (map (lambda (f) (car (list-ref f 4))) even)) n)
                  (/ (apply + (map (lambda (f) (cadr (list-ref f 4))) even)) n))))
    (foldl (lambda (best f) (if (< (dist (list-ref f 4) c) (dist (list-ref best 4) c)) f best))
           (car even) (cdr even))))

;; The nearest points of two sides, as ((x y) (x y)). Sides lying along each
;; other give the middle of where they overlap.
(define (closest-points a b)
  (let* ((ax (vector-ref a 0)) (ay (vector-ref a 1))
         (d1x (- (vector-ref a 2) ax)) (d1y (- (vector-ref a 3) ay))
         (bx (vector-ref b 0)) (by (vector-ref b 1))
         (d2x (- (vector-ref b 2) bx)) (d2y (- (vector-ref b 3) by))
         (rx (- ax bx)) (ry (- ay by))
         (aa (+ (* d1x d1x) (* d1y d1y)))
         (e (+ (* d2x d2x) (* d2y d2y)))
         (f (+ (* d2x rx) (* d2y ry)))
         (c (+ (* d1x rx) (* d1y ry)))
         (bb (+ (* d1x d2x) (* d1y d2y)))
         (den (- (* aa e) (* bb bb)))
         (clamp (lambda (v) (max 0.0 (min 1.0 v))))
         (at-a (lambda (s) (list (+ ax (* s d1x)) (+ ay (* s d1y)))))
         (at-b (lambda (t) (list (+ bx (* t d2x)) (+ by (* t d2y)))))
         (on-b (lambda (p) (clamp (/ (+ (* (- (car p) bx) d2x) (* (- (cadr p) by) d2y)) e)))))
    (if (<= den (* 1e-9 aa e))
        ;; Parallel: where b's ends fall along a, and the middle of the overlap.
        (let* ((t0 (/ (+ (* (- bx ax) d1x) (* (- by ay) d1y)) aa))
               (t1 (/ (+ (* (- (+ bx d2x) ax) d1x) (* (- (+ by d2y) ay) d1y)) aa))
               (lo (max 0.0 (min t0 t1))) (hi (min 1.0 (max t0 t1))))
          (if (<= lo hi)
              (let ((p (at-a (/ (+ lo hi) 2.0))))
                (list p (at-b (on-b p))))
              (let* ((p (at-a (if (< (max t0 t1) 0.0) 0.0 1.0))))
                (list p (at-b (on-b p))))))
        (let* ((s (clamp (/ (- (* bb f) (* c e)) den)))
               (t (/ (+ (* bb s) f) e)))
          (cond ((< t 0.0) (let ((s (clamp (/ (- c) aa)))) (list (at-a s) (at-b 0.0))))
                ((> t 1.0) (let ((s (clamp (/ (- bb c) aa)))) (list (at-a s) (at-b 1.0))))
                (else (list (at-a s) (at-b t))))))))

;; Sides filed by the squares of a grid that their boxes, grown by pad, cover.
(define-record-type grid
  (make-grid* x0 y0 size nx ny cells boxes)
  grid?
  (x0 grid-x0) (y0 grid-y0) (size grid-size) (nx grid-nx) (ny grid-ny) (cells grid-cells)
  (boxes grid-boxes))

(define (side-box s pad)
  (vector (- (min (vector-ref s 0) (vector-ref s 2)) pad) (- (min (vector-ref s 1) (vector-ref s 3)) pad)
          (+ (max (vector-ref s 0) (vector-ref s 2)) pad) (+ (max (vector-ref s 1) (vector-ref s 3)) pad)))

(define (make-grid sides cell pad)
  (let* ((n (vector-length sides))
         (boxes (let ((v (make-vector n)))
                  (do ((i 0 (+ i 1))) ((= i n) v)
                    (vector-set! v i (side-box (vector-ref sides i) pad)))))
         (over (lambda (k pick)
                 (let loop ((i 1) (best (vector-ref (vector-ref boxes 0) k)))
                   (if (= i n) best (loop (+ i 1) (pick best (vector-ref (vector-ref boxes i) k)))))))
         (x0 (over 0 min)) (y0 (over 1 min)) (x1 (over 2 max)) (y1 (over 3 max))
         ;; Kept to a sensible number of squares, however spread out.
         (size (max cell (/ (max (- x1 x0) (- y1 y0)) 400.0)))
         (nx (+ 1 (inexact->exact (floor (/ (- x1 x0) size)))))
         (ny (+ 1 (inexact->exact (floor (/ (- y1 y0) size)))))
         (cells (make-vector (* nx ny) '()))
         (g (make-grid* x0 y0 size nx ny cells boxes)))
    ;; Filed from the last, so each square lists its sides in order.
    (do ((i (- n 1) (- i 1))) ((< i 0) g)
      (let ((b (vector-ref boxes i)))
        (for-cells g (vector-ref b 0) (vector-ref b 1) (vector-ref b 2) (vector-ref b 3)
                   (lambda (c) (vector-set! cells c (cons i (vector-ref cells c)))))))))

(define (cell-x g x) (max 0 (min (- (grid-nx g) 1) (inexact->exact (floor (/ (- x (grid-x0 g)) (grid-size g)))))))
(define (cell-y g y) (max 0 (min (- (grid-ny g) 1) (inexact->exact (floor (/ (- y (grid-y0 g)) (grid-size g)))))))
(define (vector-map* f v)
  (let* ((n (vector-length v)) (out (make-vector n)))
    (do ((i 0 (+ i 1))) ((= i n) out) (vector-set! out i (f (vector-ref v i))))))

(define (for-cells g x0 y0 x1 y1 proc)
  (let ((i0 (cell-x g x0)) (i1 (cell-x g x1)) (j1 (cell-y g y1)))
    (do ((j (cell-y g y0) (+ j 1))) ((> j j1))
      (do ((i i0 (+ i 1))) ((> i i1))
        (proc (+ i (* j (grid-nx g))))))))

;; Nothing but sides i and j comes inside the circle about m. A side may be
;; looked at more than once, which does no harm.
(define (clear-circle? grid sides m r i j)
  (let* ((limit (- r (max 0.2 (* 0.01 r))))
         (limit2 (* limit limit))
         (mx (car m)) (my (cadr m))
         (cells (grid-cells grid)))
    (call/cc
     (lambda (return)
       (for-cells grid (- mx r) (- my r) (+ mx r) (+ my r)
                  (lambda (c)
                    (for-each (lambda (k)
                                (unless (or (= k i) (= k j)
                                            (>= (side-distance2 (vector-ref sides k) mx my) limit2))
                                  (return #f)))
                              (vector-ref cells c))))
       #t))))

;; The square of the distance from (x, y) to a side.
(define (side-distance2 s x y)
  (let* ((ax (vector-ref s 0)) (ay (vector-ref s 1))
         (dx (- (vector-ref s 2) ax)) (dy (- (vector-ref s 3) ay))
         (len2 (+ (* dx dx) (* dy dy)))
         (u (if (= len2 0.0) 0.0
                (max 0.0 (min 1.0 (/ (+ (* (- x ax) dx) (* (- y ay) dy)) len2)))))
         (ex (- x (+ ax (* u dx)))) (ey (- y (+ ay (* u dy)))))
    (+ (* ex ex) (* ey ey))))

(define (pinch-checks pinches aisle units)
  (gather
   (map (lambda (p)
          (list 'issue "Aisle"
                (sprintf "~a wide, under the ~a asked for" (length-text (car p) units)
                         (length-text aisle units))
                (list (list 'spans (append (cadr p) (caddr p))))))
        pinches)
   'issue "~a places where an aisle is narrower than asked for"))

;;; --- power ----------------------------------------------------------------------

(define (needs-power? m) (and m (eq? (value m 'needs-power #f) #t)))

;; Modules needing an outlet of their own, so as to place them near one.
(define (power-checks wholes)
  (gather
   (map (lambda (w)
          (list 'note (car w) "Needs its own power" (list (cons 'instances (caddr w)))))
        (keep (lambda (w) (needs-power? (cadr w))) wholes))
   'note "~a modules need their own power"))

;;; --- MSS ------------------------------------------------------------------------

;; MSS modules work together, so they are best in one run, and signal modules
;; within it are best spaced out.
;; A module placed as pieces is one module here, as when counted: wholes are
;; (group module instances), and joins between pieces of one are left out.
(define (mss-checks wholes joins group-of)
  (let* ((kind (lambda (g) (let ((w (assoc g wholes))) (and w (cadr w) (value (cadr w) 'mss #f)))))
         (pieces (lambda (gs) (mapcat (lambda (g) (caddr (assoc g wholes))) gs)))
         (mss (keep kind (map car wholes)))
         (group (lambda (i) (cdr (assoc i group-of))))
         (links (unique
                 (keep (lambda (l) (and (kind (car l)) (kind (cadr l))))
                       (map (lambda (c)
                              (let ((a (group (caar c))) (b (group (caadr c))))
                                (if (string<? a b) (list a b) (list b a))))
                            joins))))
         (runs (components mss links))
         (signals (keep (lambda (l) (and (eq? (kind (car l)) 'cascade) (eq? (kind (cadr l)) 'cascade)))
                        links)))
    (append
     (if (> (length runs) 1)
         (list (list 'note "MSS"
                     (sprintf "The MSS modules are in ~a separate runs" (length runs))
                     (list (cons 'instances (pieces mss)))))
         '())
     (gather
      (map (lambda (l)
             (list 'suggestion (car l)
                   (sprintf "A signal module next to another, ~a; spaced out, they give trains room between signals"
                            (cadr l))
                   (list (cons 'instances (pieces l)))))
           signals)
      'suggestion "~a pairs of signal modules are side by side; spaced out, they give trains room between signals"))))

;; The groups of these joined by links.
(define (components items links)
  (let loop ((todo items) (out '()))
    (if (null? todo)
        (reverse out)
        (let grow ((group (list (car todo))))
          (let ((more (unique
                       (keep (lambda (x) (not (member x group)))
                             (mapcat (lambda (l)
                                       (cond ((member (car l) group) (list (cadr l)))
                                             ((member (cadr l) group) (list (car l)))
                                             (else '())))
                                     links)))))
            (if (null? more)
                (loop (keep (lambda (x) (not (member x group))) todo) (cons group out))
                (grow (append group more))))))))

;;; --- figures --------------------------------------------------------------------

(define (track-length m)
  (apply + (map (lambda (item)
                  (apply + (map (lambda (p)
                                  (let loop ((l (cddr p)) (sum 0.0))
                                    (if (or (null? l) (null? (cdr l)))
                                        sum
                                        (loop (cdr l) (+ sum (dist (car l) (cadr l)))))))
                                (keep (lambda (p) (eq? (car p) 't)) (item-polylines item)))))
                (module-tracks m))))

;;; --- mainline -------------------------------------------------------------------
;;
;; A module's mainline is painted along its track. From one track of each
;; endplate in turn, paint follows the shortest way by track to another
;; endplate or to track already painted; an endplate whose track is painted
;; already adds nothing, so double track counts once. With nowhere to go, as
;; on a loop, paint runs until the track meets itself; on a dead end, to its
;; farthest end. The mainline is the length painted.

;; 0 to n-1.
(define (iota* n) (let loop ((i (- n 1)) (out '())) (if (< i 0) out (loop (- i 1) (cons i out)))))

;; Track ends this near are one place.
(define end-join 0.05)

;; The track as a graph: (points . edges), points a vector of (x y) and each
;; edge (a b length), a and b indexes into it. A turnout's routes are edges of
;; their own, meeting at the points.
(define (track-graph m)
  (let ((pts '()) (n 0) (edges '()))
    (define (node p)
      (let loop ((l pts) (i (- n 1)))
        (cond ((null? l) (set! pts (cons p pts)) (set! n (+ n 1)) (- n 1))
              ((< (dist (car l) p) end-join) i)
              (else (loop (cdr l) (- i 1))))))
    (for-each
     (lambda (item)
       (for-each
        (lambda (poly)
          (let ((l (cddr poly)))
            (when (and (pair? l) (pair? (cdr l)))
              (let ((len (let sum ((l l) (acc 0.0))
                           (if (null? (cdr l)) acc (sum (cdr l) (+ acc (dist (car l) (cadr l))))))))
                (when (> len 0.0)
                  (set! edges (cons (list (node (car l)) (node (car (reverse l))) len) edges)))))))
        (keep (lambda (p) (eq? (car p) 't)) (item-polylines item))))
     (module-tracks m))
    (cons (list->vector (reverse pts)) edges)))

;; The node nearest p, if one is within reach.
(define (node-at pts p)
  (let loop ((i 0) (best #f) (bd 0.5))
    (if (= i (vector-length pts))
        best
        (let ((d (dist (vector-ref pts i) p)))
          (if (< d bd) (loop (+ i 1) i d) (loop (+ i 1) best bd))))))

;; Shortest ways by track from the starts: (distance . previous), vectors, the
;; previous being the edge taken into each node, or #f.
(define (shortest n edges starts)
  (let ((d (make-vector n +inf.0)) (prev (make-vector n #f)) (done (make-vector n #f)))
    (for-each (lambda (s) (vector-set! d s 0.0)) starts)
    (let loop ()
      (let ((u (let pick ((i 0) (best #f))
                 (cond ((= i n) best)
                       ((and (not (vector-ref done i)) (< (vector-ref d i) +inf.0)
                             (or (not best) (< (vector-ref d i) (vector-ref d best))))
                        (pick (+ i 1) i))
                       (else (pick (+ i 1) best))))))
        (when u
          (vector-set! done u #t)
          (for-each (lambda (e)
                      (let ((v (cond ((= (car e) u) (cadr e)) ((= (cadr e) u) (car e)) (else #f))))
                        (when (and v (< (+ (vector-ref d u) (caddr e)) (vector-ref d v)))
                          (vector-set! d v (+ (vector-ref d u) (caddr e)))
                          (vector-set! prev v e))))
                    edges)
          (loop))))
    (cons d prev)))

;; The nodes on the way back from v to a start.
(define (way-back prev v)
  (let loop ((v v) (out (list v)))
    (let ((e (vector-ref prev v)))
      (if (not e)
          out
          (let ((u (if (= (car e) v) (cadr e) (car e))))
            (loop u (cons u out)))))))

(define (module-mainline m)
  (let* ((g (track-graph m)) (pts (car g)) (edges (cdr g)) (n (vector-length pts))
         (painted (make-vector n #f))
         (plates (map (lambda (e) (keep (lambda (x) x)
                                        (map (lambda (p) (node-at pts p)) (plate-track-points m e))))
                      (module-endplates m)))
         (paint! (lambda (nodes) (for-each (lambda (i) (vector-set! painted i #t)) nodes))))
    (let loop ((l plates) (total 0.0))
      (cond
       ((null? l) total)
       ((or (null? (car l)) (any? (lambda (i) (vector-ref painted i)) (car l)))
        (loop (cdr l) total))
       (else
        (let* ((starts (car l))
               (sp (shortest n edges starts)) (d (car sp)) (prev (cdr sp))
               (targets (keep (lambda (i)
                                (and (not (member i starts)) (< (vector-ref d i) +inf.0)
                                     (or (vector-ref painted i)
                                         (any? (lambda (other) (and (not (eq? other (car l)))
                                                                    (member i other)))
                                               plates))))
                              (iota* n)))
               (nearest (lambda (is) (foldl (lambda (b i) (if (< (vector-ref d i) (vector-ref d b)) i b))
                                            (car is) (cdr is)))))
          (if (pair? targets)
              (let ((t (nearest targets)))
                (paint! (way-back prev t))
                (loop (cdr l) (+ total (vector-ref d t))))
              (let ((closing (loop-closing edges d prev)))
                (if closing
                    (begin (paint! (append (way-back prev (car closing)) (way-back prev (cadr closing))))
                           (loop (cdr l) (+ total (caddr closing))))
                    (let ((reached (keep (lambda (i) (< (vector-ref d i) +inf.0)) (iota* n))))
                      (if (null? reached)
                          (loop (cdr l) total)
                          (let ((far (foldl (lambda (b i) (if (> (vector-ref d i) (vector-ref d b)) i b))
                                            (car reached) (cdr reached))))
                            (paint! (way-back prev far))
                            (loop (cdr l) (+ total (vector-ref d far)))))))))))))))

;; Where paint spreading from the starts first meets itself: the edge not on
;; the shortest ways that closes the smallest loop, as (u v painted), painted
;; being the way in plus the loop once round; #f if the track has no loop.
(define (loop-closing edges d prev)
  (let ((best #f))
    (for-each
     (lambda (e)
       (let ((u (car e)) (v (cadr e)))
         (when (and (< (vector-ref d u) +inf.0) (< (vector-ref d v) +inf.0)
                    (not (eq? (vector-ref prev u) e)) (not (eq? (vector-ref prev v) e)))
           (let* ((bu (way-back prev u)) (bv (way-back prev v))
                  ;; Where the two ways back part.
                  (fork (let common ((a bu) (b bv) (last #f))
                          (if (and (pair? a) (pair? b) (= (car a) (car b)))
                              (common (cdr a) (cdr b) (car a))
                              last)))
                  (meet (+ (vector-ref d u) (vector-ref d v) (caddr e)))
                  (painted (- meet (if fork (vector-ref d fork) 0.0))))
             (when (or (not best) (< meet (cadddr best)))
               (set! best (list u v painted meet)))))))
     edges)
    best))

;; Each module's track length, kept from one layout to the next: the modules
;; in a layout are the same from one change to the next unless one is updated.
(define track-lengths '())

;; The totals, as (label text): modules, owners, joins, track, and MSS.
(define (figures modules wholes joins units)
  (let* ((ms (keep cdr modules))
         (whole-ms (keep cadr wholes))
         (owners (unique (keep (lambda (o) o) (map (lambda (m) (value (cadr m) 'owner #f)) whole-ms))))
         (lengths (map (lambda (m)
                         (let ((known (assq (cdr m) track-lengths)))
                           (if known known (list (cdr m) (track-length (cdr m))
                                                 (module-mainline (cdr m))))))
                       ms))
         (track (begin (set! track-lengths lengths) (apply + (map cadr lengths))))
         (main (apply + (map caddr lengths)))
         (count (lambda (k) (length (keep (lambda (m) (eq? (value (cadr m) 'mss #f) k)) whole-ms)))))
    (append
     (list (list "Modules" (number->string (length wholes)))
           (list "Owners" (number->string (length owners)))
           (list "Joins" (number->string (length joins)))
           (list "Track" (length-text track (if (eq? units 'metres) 'metres 'feet)))
           (list "Mainline" (length-text main (if (eq? units 'metres) 'metres 'feet))))
     (if (> (+ (count 'crossover) (count 'cascade)) 0)
         (list (list "MSS" (sprintf "~a detection, ~a signal" (count 'crossover) (count 'cascade))))
         '())
     (let ((n (length (keep (lambda (m) (needs-power? (cadr m))) whole-ms))))
       (if (> n 0) (list (list "Power" (number->string n))) '())))))

;; Who brings what: (owner (instance module-name) ...), by owner, those with
;; no owner last as "".
(define (inventory modules)
  (let* ((owner (lambda (e) (if (cdr e) (value (cdr e) 'owner "") "")))
         (names (unique (map owner modules)))
         (named (sort-strings (keep (lambda (n) (not (string=? n ""))) names))))
    (map (lambda (o)
           (cons o (map (lambda (e) (list (car e) (if (cdr e) (or (module-name (cdr e)) "") "")))
                        (keep (lambda (e) (string=? (owner e) o)) modules))))
         (if (member "" names) (append named (list "")) named))))

(define (sort-strings l)
  (if (or (null? l) (null? (cdr l)))
      l
      (let ((p (car l)))
        (append (sort-strings (keep (lambda (x) (string-ci<? x p)) (cdr l)))
                (list p)
                (sort-strings (keep (lambda (x) (not (string-ci<? x p))) (cdr l)))))))
)
