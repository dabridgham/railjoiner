;;; venue.scm - the space a layout goes in. Pure Scheme, no UI.
;;;
;;; A venue is drawn as a module's outline is: its sketch's edges are walls, and
;;; each area they close off is a section. An area inside another is an
;;; obstruction, such as a pillar or a stage; the rest are rooms. Construction
;;; lines mark doors and anything else worth seeing. Labels are text placed for
;;; orientation. Sketch edits are rj-edit's; these are what only a venue has.

(module rj-venue
  (new-venue venue-areas venue-strokes set-display-units
   add-label move-label set-label-text set-label-size delete-label
   default-label-size)

(import scheme (chicken base) (chicken format)
        rj-sexp rj-node rj-geometry rj-model)

;; A rectangular room, width by depth inches, its corner at the origin. Its
;; walls are held square, but its sizes are measured, not held: a venue is
;; usually known by a few sizes and starts free drawn, so any of them can be
;; made driving when it is known.
(define (new-venue name width depth #!optional (units 'feet))
  (let ((corners (list (list 0.0 0.0) (list width 0.0)
                       (list width depth) (list 0.0 depth))))
    (make-venue
     name
     units: units
     sketch: (cons 'sketch
                   (append
                    (map (lambda (id p) (cons 'point (cons id p))) '(1 2 3 4) corners)
                    (list '(line 1 1 2 edge) '(line 2 2 3 edge)
                          '(line 3 3 4 edge) '(line 4 4 1 edge)
                          '(constraint 1 fixed 1 0.0 0.0)
                          '(constraint 2 horizontal 1 2)
                          '(constraint 3 vertical 2 3)
                          '(constraint 4 horizontal 3 4)
                          '(constraint 5 vertical 4 1)
                          (list 'constraint 6 'length 1 2 width 'driven)
                          (list 'constraint 7 'length 2 3 depth 'driven)
                          '(edges-make-sections #t))))
     sections: (list (list 'section (list 'name "Room")
                           (list 'corners 1 2 3 4)
                           (cons 'outline corners))))))

;; Each area as (name polygon obstruction?), largest first. An area lying
;; inside a larger one is an obstruction.
(define (venue-areas v)
  (let* ((sk (entry v 'sketch))
         (areas (map (lambda (s)
                       (let ((poly (section-polygon sk s)))
                         (list (value s 'name) poly (abs (polygon-area poly)))))
                     (entries v 'section)))
         (inside? (lambda (a b)
                    (and (not (eq? a b))
                         (> (caddr b) (caddr a))
                         (pair? (cadr a)) (pair? (cadr b))
                         ;; By points inside it: the middle of one that
                         ;; wraps round another, a corridor say, is not.
                         (let ((ps (inner-points (cadr a) 0.1)))
                           (and (pair? ps)
                                (let all ((l ps)) (or (null? l) (and (point-in-polygon? (car l) (cadr b)) (all (cdr l)))))))))))
    (map (lambda (a)
           (list (car a) (cadr a)
                 (let any ((l areas))
                   (and (pair? l) (or (inside? a (car l)) (any (cdr l)))))))
         (sort-by-area areas))))

(define (sort-by-area l)
  (if (null? l)
      '()
      (let ((big (foldl (lambda (b x) (if (> (caddr x) (caddr b)) x b)) (car l) (cdr l))))
        (cons big (sort-by-area (keep (lambda (x) (not (eq? x big))) l))))))

;; Every line and arc of the sketch as (kind points), kind being edge, a wall;
;; boundary, an edge of the space allotted that is no wall; or construction,
;; whatever else was drawn to show where things are.
(define (venue-strokes v)
  (let* ((sk (entry v 'sketch))
         (pts (if sk (map cdr (entries sk 'point)) '()))
         (xy (lambda (id) (let ((p (assv id pts))) (and p (cdr p)))))
         ;; A wall, the boundary of the space, or a construction line.
         (kind (lambda (marks) (cond ((not (memq 'edge marks)) 'construction)
                                     ((memq 'boundary marks) 'boundary)
                                     (else 'edge)))))
    (if (not sk)
        '()
        (append
         (keep (lambda (x) x)
               (map (lambda (l)
                      (let ((a (xy (list-ref l 2))) (b (xy (list-ref l 3))))
                        (and a b (list (kind (list-tail l 4)) (list a b)))))
                    (entries sk 'line)))
         (keep (lambda (x) x)
               (map (lambda (l)
                      (let ((c (xy (list-ref l 2))) (a (xy (list-ref l 3))) (b (xy (list-ref l 4))))
                        (and c a b (list (kind (list-tail l 5))
                                         (append (list a) (arc-points c a b) (list b))))))
                    (entries sk 'arc)))))))

;; feet or metres.
(define (set-display-units v units)
  (unless (memq units '(feet metres)) (rj-error "a venue is shown in feet or metres"))
  (set-entry v 'display-units units))

;;; --- labels ---------------------------------------------------------------
;;;
;;; Labels are numbered from 0 in file order. size is the height of the text in
;;; inches, so it keeps its place in the drawing at any zoom.

(define default-label-size 12.0)

(define (add-label v text x y #!optional (size default-label-size))
  (when (string=? text "") (rj-error "a label needs some text"))
  (add-entry v (list 'label (list 'text text) (list 'pos x y) (list 'size size))))

(define (label-ref v i)
  (let ((ls (venue-labels v)))
    (unless (and (exact-integer? i) (< -1 i (length ls))) (rj-error "no such label"))
    (list-ref ls i)))

;; Replaces label i with (f label); #f removes it.
(define (change-label v i f)
  (let ((target (label-ref v i)))
    (let loop ((l v))
      (cond ((null? l) '())
            ((eq? (car l) target)
             (let ((new (f target))) (if new (cons new (cdr l)) (cdr l))))
            (else (cons (car l) (loop (cdr l))))))))

(define (move-label v i x y)
  (change-label v i (lambda (lab) (set-entry lab 'pos x y))))

(define (set-label-text v i text)
  (when (string=? text "") (rj-error "a label needs some text; Delete removes it"))
  (change-label v i (lambda (lab) (set-entry lab 'text text))))

(define (set-label-size v i size)
  (unless (> size 0.0) (rj-error "a label needs a size above nothing"))
  (change-label v i (lambda (lab) (set-entry lab 'size size))))

(define (delete-label v i) (change-label v i (lambda (lab) #f)))

) ; module
