;;; edit.scm - operations on a module. Pure Scheme, no UI.
;;;
;;; Each returns a new document, or signals rj-error if the request cannot be
;;; met. Editing an item removes its xtc-source, since those lines no longer
;;; describe it; export will then write it from the model. Only a change of
;;; links keeps them: export rewrites just the end lines whose link changed.

(module rj-edit
  (find-track open-ends new-module
   place-object move-object move-objects move-points points-turned turn-holders delete-object object-id object-end-points sketch-objects object-hidden-ids object-place
   confirm-endplate confirm-all-endplates rename-endplate delete-endplate
   rename-section
   add-endplate-at add-endplate-on-edge set-endplate-offset plate-offset-of plate-midpoint? angle-shown
   open-edges crossing-edges edges-make-sections? straighten-arc delete-corner
   stacked-tracks tie-points doubled-lines point-uses
   cornu-end-solve move-cornu-end set-cornu-end
   flex-solve add-flex delete-track legacy-flex? flex-place item-geometry-points
   add-tangent-arc add-cornu-track set-track set-kind set-kinds sketch-cornus
   track-line? track-arc? edge-line? edge-arc? line-kind arc-kind track-leads
   boundary-line? boundary-arc? set-boundary joint-separable? set-separable
   move-outline-vertex insert-outline-vertex delete-outline-vertex
   split-section merge-sections
   ensure-sketch sync-outlines weld-points settle-sides sketch-summary dragged-points move-sketch-point with-points
   add-constraint add-dimension set-driven delete-constraint set-dimension
   sketch-lines anchors-of find-snap add-line delete-line
   snap-kind snap-x snap-y move-point-snapped
   sketch-arcs add-arc make-arc delete-arc arc-pull
   delete-many track-junctions scale-gauge scale-ratio set-module-text
   drawing-line? drawing-arc? shape-colour-of set-colour fill-at sketch-fills fill-shapes
   sketch-circles drawing-circle? circle-kind add-circle delete-circle set-width shape-width-of
   rotate-labels move-labels label-places
   add-rectangle drawing-item? imported-track adopt-track
   add-height height-conflicts track-heights sync-heights track-piece-ends
   track-crossovers crossing-level-tolerance find-object object-piece?)

(import scheme (chicken base) (chicken condition) (chicken format) (chicken sort)
        (chicken string)
        rj-sexp rj-node rj-geometry rj-cornu rj-sketch rj-model rj-elevation)

(define track-tags '(straight curve cornu bezier turnout turntable))
(define (track? x) (and (pair? x) (memq (car x) track-tags)))

(define (all-track m)
  (mapcat (lambda (s) (keep track? (cdr s))) (module-sections m)))

;; Pairs of tracks that run on top of each other for an inch or more, as
;; (id id (x y)) with a place where they do. Turnout routes share only a short
;; stretch at the points, too short to count; nor do the routes of one turnout.
(define stack-tolerance 0.002)
(define stack-length 1.0)
(define stack-step 0.125)

(define (stacked-tracks m)
  (let* ((lines (mapcat (lambda (t)
                          (map (lambda (pl) (cons (value t 'id) (cddr pl)))
                               (keep (lambda (pl) (and (eq? (car pl) 't) (pair? (cddr pl))))
                                     (item-polylines t))))
                        (all-track m))))
    (if (null? lines)
        '()
        (let* ((segs (mapcat (lambda (l)
                               (if (null? (cddr l))
                                   '()
                                   (map (lambda (a b) (list (car l) a b))
                                        (reverse (cdr (reverse (cdr l)))) (cddr l))))
                             lines))
               (all (mapcat cdr lines))
               (x0 (smallest (map car all))) (y0 (smallest (map cadr all)))
               (x1 (largest (map car all))) (y1 (largest (map cadr all)))
               ;; A grid of cells, each listing the segments near it.
               (size (max 2.0 (sqrt (/ (* (- x1 x0 -1.0) (- y1 y0 -1.0)) 40000.0))))
               (nx (+ 1 (inexact->exact (floor (/ (- x1 x0) size)))))
               (ny (+ 1 (inexact->exact (floor (/ (- y1 y0) size)))))
               (grid (make-vector (* nx ny) '()))
               (cell (lambda (v lo n) (max 0 (min (- n 1) (inexact->exact (floor (/ (- v lo) size))))))))
          (for-each
           (lambda (sg)
             (let ((a (cadr sg)) (b (caddr sg)))
               (do ((i (cell (- (min (car a) (car b)) stack-tolerance) x0 nx) (+ i 1)))
                   ((> i (cell (+ (max (car a) (car b)) stack-tolerance) x0 nx)))
                 (do ((j (cell (- (min (cadr a) (cadr b)) stack-tolerance) y0 ny) (+ j 1)))
                     ((> j (cell (+ (max (cadr a) (cadr b)) stack-tolerance) y0 ny)))
                   (let ((k (+ i (* j nx))))
                     (vector-set! grid k (cons sg (vector-ref grid k))))))))
           segs)
          (let loop ((ids (let dedupe ((l (map car lines)) (out '()))
                            (cond ((null? l) (reverse out))
                                  ((member (car l) out) (dedupe (cdr l) out))
                                  (else (dedupe (cdr l) (cons (car l) out))))))
                     (done '()) (out '()))
            (if (null? ids)
                (reverse out)
                (let* ((id (car ids))
                       (samples (mapcat (lambda (l) (if (equal? (car l) id) (sample-polyline (cdr l)) '()))
                                        lines))
                       ;; ((other . hits) ...), hits in reverse order of sampling.
                       (hits
                        (foldl
                         (lambda (acc p)
                           (let* ((near-ids
                                   (let walk ((l (vector-ref grid (+ (cell (car p) x0 nx)
                                                                     (* nx (cell (cadr p) y0 ny)))))
                                              (got '()))
                                     (cond ((null? l) got)
                                           ((or (equal? (caar l) id) (member (caar l) got)
                                                (member (caar l) done))
                                            (walk (cdr l) got))
                                           ((< (segment-distance p (cadar l) (caddar l)) stack-tolerance)
                                            (walk (cdr l) (cons (caar l) got)))
                                           (else (walk (cdr l) got))))))
                             (foldl (lambda (acc o)
                                      (let ((e (assoc o acc)))
                                        (if e
                                            (begin (set-cdr! e (cons p (cdr e))) acc)
                                            (cons (list o p) acc))))
                                    acc near-ids)))
                         '() samples))
                       (found (keep (lambda (h) (>= (* stack-step (- (length (cdr h)) 1)) stack-length))
                                    hits)))
                  (loop (cdr ids) (cons id done)
                        (append (reverse (map (lambda (h)
                                                (list id (car h)
                                                      (list-ref (cdr h) (quotient (length (cdr h)) 2))))
                                              found))
                                out)))))))))

;; Points every stack-step along a polyline, its ends included.
(define (sample-polyline pl)
  (if (null? (cdr pl))
      pl
      (cons (car pl)
            (mapcat (lambda (a b)
                      (let ((n (max 1 (inexact->exact (ceiling (/ (dist a b) stack-step))))))
                        (let loop ((i 1) (out '()))
                          (if (> i n)
                              (reverse out)
                              (let ((f (/ i n)))
                                (loop (+ i 1)
                                      (cons (list (+ (car a) (* f (- (car b) (car a))))
                                                  (+ (cadr a) (* f (- (cadr b) (cadr a)))))
                                            out)))))))
                    (reverse (cdr (reverse pl))) (cdr pl)))))

(define (find-track m id)
  (let ((f (keep (lambda (t) (equal? (value t 'id) id)) (all-track m))))
    (when (null? f) (rj-error "no track ~a" id))
    (car f)))

(define (section-of m id)
  (let ((f (keep (lambda (s)
                   (pair? (keep (lambda (t) (and (track? t)
                                                 (equal? (value t 'id) id)))
                                (cdr s))))
                 (module-sections m))))
    (value (car f) 'name)))

;; Every unconnected track end, as (id index pos angle kind).
;; Ends joined to nothing. An end of sketch track meeting two or more others,
;; as at a turnout's points, has no one end to name in to, but is not open.
(define (open-ends m)
  (let* ((tracks (all-track m))
         (sketch-ends (mapcat (lambda (t)
                                (if (entry t 'sketch)
                                    (map (lambda (e) (args e 'pos)) (entries t 'end))
                                    '()))
                              tracks))
         (meeting? (lambda (t e)
                     (and (entry t 'sketch)
                          (> (length (keep (lambda (p) (< (dist p (args e 'pos)) near))
                                           sketch-ends))
                             2)))))
  (mapcat
   (lambda (t)
     (let loop ((e (entries t 'end)) (i 0) (out '()))
       (cond ((null? e) (reverse out))
             ((or (entry (car e) 'to) (meeting? t (car e))) (loop (cdr e) (+ i 1) out))
             (else
              (loop (cdr e) (+ i 1)
                    (cons (list (value t 'id) i (args (car e) 'pos)
                                (value (car e) 'angle) (car t))
                          out))))))
   tracks)))

(define (update-endplate m name proc)
  (unless (pair? (keep (lambda (e) (equal? (value e 'name) name))
                       (module-endplates m)))
    (rj-error "no endplate ~a" name))
  (replace-entries m 'endplate
                   (lambda (e)
                     (if (equal? (value e 'name) name) (proc e) e))))

(define (confirm-endplate m name)
  (update-endplate m name (lambda (e) (remove-entries e 'proposed))))

(define (confirm-all-endplates m)
  (replace-entries m 'endplate (lambda (e) (remove-entries e 'proposed))))

(define (rename-endplate m name new-name)
  (when (string=? new-name "") (rj-error "an endplate needs a name"))
  (when (and (not (string=? name new-name))
             (pair? (keep (lambda (e) (equal? (value e 'name) new-name))
                          (module-endplates m))))
    (rj-error "there is already an endplate ~a" new-name))
  (update-endplate m name (lambda (e) (set-entry e 'name new-name))))

;; A section's name is used by its endplates and joints too, which follow it.
(define (rename-section m name new-name)
  (let ((names (map (lambda (s) (value s 'name)) (module-sections m))))
    (unless (member name names) (rj-error "no section ~a" name))
    (when (string=? new-name "") (rj-error "a section needs a name"))
    (cond ((string=? name new-name) m)
          ((member new-name names) (rj-error "there is already a section ~a" new-name))
          (else
           (let ((to (lambda (n) (if (equal? n name) new-name n))))
             (replace-entries
              (replace-entries
               (replace-entries m 'section
                                (lambda (s) (set-entry s 'name (to (value s 'name)))))
               'endplate (lambda (e) (if (entry e 'section)
                                         (set-entry e 'section (to (value e 'section)))
                                         e)))
              'joint (lambda (j) (apply set-entry j 'sections (map to (args j 'sections))))))))))

;; Whether the joint between these two sections, in either order, is marked
;; separable: there the module may be pulled apart in a layout.
(define (joint-separable? m two)
  (let ((rev (list (cadr two) (car two))))
    (any? (lambda (j) (and (eq? (value j 'separable #f) #t)
                           (let ((s (args j 'sections))) (or (equal? s two) (equal? s rev)))))
          (entries m 'joint))))

;; Marks the joint between sections a and b separable, or not.
(define (set-separable m a b on)
  (let ((two (list a b)) (rev (list b a)))
    (unless (any? (lambda (j) (let ((s (args j 'sections))) (or (equal? s two) (equal? s rev))))
                  (entries m 'joint))
      (rj-error "no joint between ~a and ~a" a b))
    (replace-entries m 'joint
                     (lambda (j)
                       (let ((s (args j 'sections)))
                         (cond ((not (or (equal? s two) (equal? s rev))) j)
                               (on (set-entry j 'separable #t))
                               (else (remove-entries j 'separable))))))))

(define (delete-endplate m name)
  (update-endplate m name (lambda (e) #f)))

(define (next-plate-name m)
  (let ((used (map (lambda (e) (value e 'name)) (module-endplates m))))
    (let loop ((i 0))
      (let ((n (if (< i 26)
                   (string (integer->char (+ 65 i)))
                   (sprintf "E~a" (+ i 1)))))
        (if (member n used) (loop (+ i 1)) n)))))

(define (nth-end item index)
  (let ((e (entries item 'end)))
    (unless (< -1 index (length e))
      (rj-error "track ~a has no end ~a" (value item 'id) index))
    (list-ref e index)))

(define (add-endplate-at m id index)
  (let* ((t (find-track m id))
         (e (nth-end t index))
         (p (args e 'pos)))
    (when (entry e 'to)
      (rj-error "track ~a is connected at that end" id))
    ;; Track in the sketch carries its endplate with it, by the point it ends at.
    (let ((point (sketch-end-at m t p)))
      (if point
          (sync-outlines
           (add-entry m (list 'endplate
                              (list 'name (next-plate-name m))
                              (list 'section (section-of m id))
                              (cons 'pos p)
                              (list 'angle (value e 'angle))
                              (list 'point point))))
          (add-entry m (list 'endplate
                             (list 'name (next-plate-name m))
                             (list 'section (section-of m id))
                             (cons 'pos p)
                             (list 'angle (value e 'angle))
                             (list 'track id)))))))

;; The sketch point at p that the piece an item mirrors ends at, or #f.
(define (sketch-end-at m item p)
  (let* ((key (args item 'sketch))
         (ids (cond ((not (pair? key)) '())
                    ((eq? (car key) 'object) (object-end-ids m))
                    (else (mapcat (lambda (pc) (if (equal? (piece-key pc) (list (car key) (cadr key)))
                                                   (list (piece-a pc) (piece-b pc))
                                                   '()))
                                  (track-pieces m)))))
         (at (keep (lambda (id) (< (dist (cdr (point-ref (sketch-points m) id)) p) 0.002)) ids)))
    (and (pair? at) (car at))))

;;; --- Cornu ends -----------------------------------------------------------

(define (end->solver e)
  (let ((p (args e 'pos)) (c (args e 'center)))
    (list (car p) (cadr p) (value e 'angle) (value e 'radius 0.0)
          (if (pair? c) (car c) 0.0)
          (if (pair? c) (cadr c) 0.0))))

;; The same end moved to (x y). A radius centre moves with it.
(define (moved-end-spec e x y)
  (let* ((s (end->solver e))
         (dx (- x (car s))) (dy (- y (cadr s))))
    (list x y (caddr s) (cadddr s)
          (+ (list-ref s 4) dx) (+ (list-ref s 5) dy))))

(define (check-open-cornu t e)
  (unless (eq? (car t) 'cornu)
    (rj-error "track ~a is not a Cornu curve" (value t 'id)))
  (when (entry e 'to)
    (rj-error "that end of track ~a is connected" (value t 'id))))

;; Solves with one open end moved. Returns the solution, or #f if no curve fits.
(define (cornu-end-solve m id index x y #!optional guess)
  (let* ((t (find-track m id))
         (ends (entries t 'end))
         (e (nth-end t index)))
    (check-open-cornu t e)
    (let ((spec (moved-end-spec e x y)))
      (if (= index 0)
          (cornu-solve spec (end->solver (cadr ends)) guess)
          (cornu-solve (end->solver (car ends)) spec guess)))))

(define (flat-polyline sol)
  (map (lambda (p) (list (car p) (cdr p))) (cornu-polyline sol 96)))

;; The end node for a solver spec, keeping anything else the end holds.
(define (spec->end e spec)
  (let* ((a (set-entry (set-entry e 'pos (car spec) (cadr spec))
                       'angle (caddr spec)))
         (r (cadddr spec)))
    (if (= r 0.0)
        (remove-entries (remove-entries a 'radius) 'center)
        (set-entry (set-entry a 'radius r)
                   'center (list-ref spec 4) (list-ref spec 5)))))

(define (replace-track m id new)
  (replace-entries
   m 'section
   (lambda (s)
     (map (lambda (x)
            (if (and (track? x) (equal? (value x 'id) id)) new x))
          s))))

(define (edit-track m id proc)
  (replace-track m id (remove-entries (proc (find-track m id)) 'xtc-source)))

;; Changes only an item's links, so keeps its lines.
(define (relink-track m id proc)
  (replace-track m id (proc (find-track m id))))

;; Replaces one end of a Cornu curve and its geometry.
(define (rebuild-cornu m id index spec sol)
  (let ((count -1))
    (edit-track
     m id
     (lambda (t)
       (set-entry
        (replace-entries t 'end
                         (lambda (x)
                           (set! count (+ count 1))
                           (if (= count index) (spec->end x spec) x)))
        'geometry (cons 'track-polyline (flat-polyline sol)))))))

;; Moves one open end, along with any endplate that stood on it.
(define (move-cornu-end m id index x y #!optional guess)
  (let* ((t (find-track m id))
         (e (nth-end t index))
         (sol (cornu-end-solve m id index x y guess)))
    (unless sol (rj-error "no easement fits there"))
    (let ((old-pos (args e 'pos))
          (m1 (rebuild-cornu m id index (moved-end-spec e x y) sol)))
      (replace-entries
       m1 'endplate
       (lambda (p)
         (if (and (member (list 'track id) (cdr p))
                  (= 1 (length (entries p 'track)))
                  (< (dist (args p 'pos) old-pos) 0.001))
             (set-entry p 'pos x y)
             p))))))

;; Sets an open end's angle and radius. A positive radius curves to the left as
;; you look out of the track, and 0 is straight.
(define (set-cornu-end m id index angle radius)
  (let* ((t (find-track m id))
         (e (nth-end t index))
         (p (args e 'pos))
         (a (rad angle))
         (hx (sin a)) (hy (cos a))
         (side (if (< radius 0.0) -1.0 1.0))
         (r (abs radius))
         (spec (list (car p) (cadr p) angle r
                     (+ (car p) (* side r (- hy)))
                     (+ (cadr p) (* side r hx))))
         (ends (entries t 'end)))
    (check-open-cornu t e)
    (let ((sol (if (= index 0)
                   (cornu-solve spec (end->solver (cadr ends)))
                   (cornu-solve (end->solver (car ends)) spec))))
      (unless sol (rj-error "no easement fits that angle and radius"))
      (rebuild-cornu m id index spec sol))))

;;; --- new track ------------------------------------------------------------
;;;
;;; A flex end is an alist from the UI: either ("id" . n) ("end" . k) for an open
;;; end to join, or ("x" . x) ("y" . y) for a free point.

(define (flex-field spec key)
  (let ((p (assoc key spec))) (and p (cdr p))))

(define (joined? spec) (and (flex-field spec "id") #t))

(define (wrap-angle a)
  (- a (* 360.0 (floor (/ a 360.0)))))

(define (bearing from to)
  (/ (* 180.0 (atan (- (car to) (car from)) (- (cadr to) (cadr from)))) pi))

;; Radius and centre of the track at one of its ends, so that a new easement
;; can match its curvature.
(define (end-curve t e)
  (cond ((eq? (car t) 'curve)
         (cons (abs (value t 'radius)) (args t 'center)))
        ((entry e 'radius)
         (cons (value e 'radius) (args e 'center)))
        (else (list 0.0 0.0 0.0))))

;; (pos travel-direction radius cx cy), where travel is the way a train leaves
;; this end into the new track, or #f for a free point.
(define (flex-anchor m spec)
  (if (joined? spec)
      (let* ((t (find-track m (flex-field spec "id")))
             (e (nth-end t (flex-field spec "end"))))
        (when (entry e 'to)
          (rj-error "that end of track ~a is connected" (value t 'id)))
        (append (list (args e 'pos) (exact->inexact (value e 'angle)))
                (end-curve t e)))
      (list (list (exact->inexact (flex-field spec "x"))
                  (exact->inexact (flex-field spec "y")))
            #f 0.0 0.0 0.0)))

;; Two solver end specs. A free end takes the mirror of the fixed end's heading
;; about the chord, which gives a natural single bend rather than an S.
(define (flex-specs m a b)
  (anchor-specs (flex-anchor m a) (flex-anchor m b)))

(define (anchor-specs aa ab)
  (let* ((pa (car aa)) (pb (car ab))
         (chord (bearing pa pb))
         (ta (or (cadr aa)
                 (if (cadr ab)
                     (- (* 2.0 chord) (+ (cadr ab) 180.0))
                     chord)))
         (tb (if (cadr ab)
                 (+ (cadr ab) 180.0)
                 (if (cadr aa) (- (* 2.0 chord) (cadr aa)) chord))))
    (list (append (list (car pa) (cadr pa) (wrap-angle (+ ta 180.0)))
                  (cddr aa))
          (append (list (car pb) (cadr pb) (wrap-angle tb))
                  (cddr ab)))))

;; Returns (solution e0 e1), or #f if no easement fits.
(define (flex-solve m a b #!optional guess)
  (let* ((s (flex-specs m a b))
         (sol (cornu-solve (car s) (cadr s) guess)))
    (and sol (list sol (car s) (cadr s)))))

(define (next-track-id m)
  (let ((ids (mapcat (lambda (s)
                       (mapcat (lambda (x)
                                 (if (and (pair? x) (list? x) (entry x 'id))
                                     (list (value x 'id))
                                     '()))
                               (cdr s)))
                     (module-sections m))))
    (+ 1 (apply max 0 (append (other-ids m) ids)))))

(define (spec->new-end spec)
  (spec->end (list 'end (list 'pos 0.0 0.0) (list 'angle 0.0)) spec))

(define (section-at m p #!optional (polys (section-polygons m)))
  (let ((f (keep (lambda (s) (and (>= (length (cadr s)) 3) (point-in-polygon? p (cadr s))
                                  (not (any? (lambda (h) (point-in-polygon? p h)) (caddr s)))))
                 polys)))
    (if (pair? f) (caar f) (value (car (module-sections m)) 'name))))

;; ((name polygon holes) ...) for every section, for asking section-at many times.
(define (section-polygons m)
  (map (lambda (s) (list (value s 'name) (section-polygon (sketch-of m) s)
                         (section-holes (sketch-of m) s)))
       (module-sections m)))

(define (connect-end m spec new-id)
  (if (joined? spec)
      (let ((count -1) (index (flex-field spec "end")))
        (relink-track
         m (flex-field spec "id")
         (lambda (t)
           (replace-entries t 'end
                            (lambda (x)
                              (set! count (+ count 1))
                              (if (= count index)
                                  (set-entry x 'to new-id)
                                  x))))))
      m))

;; Flex track joining imported track stays an item, as before; any other is a
;; Cornu curve in the sketch.
(define (legacy-flex? m a b)
  (pair? (keep (lambda (spec)
                 (and (joined? spec)
                      (not (entry (find-track m (flex-field spec "id")) 'sketch))))
               (list a b))))

;; A flex end as (x y tol) for placing a sketch point. An end of sketch track
;; lands on its point.
(define (flex-place m spec)
  (if (joined? spec)
      (let* ((t (find-track m (flex-field spec "id")))
             (e (nth-end t (flex-field spec "end"))))
        (when (entry e 'to)
          (rj-error "that end of track ~a is connected" (value t 'id)))
        (append (args e 'pos) (list 0.05)))
      (list (exact->inexact (flex-field spec "x"))
            (exact->inexact (flex-field spec "y"))
            (exact->inexact (or (flex-field spec "tol") 0.0)))))

(define (add-flex m a b #!optional guess)
  (when (and (joined? a) (joined? b)
             (equal? (flex-field a "id") (flex-field b "id"))
             (equal? (flex-field a "end") (flex-field b "end")))
    (rj-error "a track cannot join an end to itself"))
  (if (legacy-flex? m a b)
      (add-item-flex m a b guess)
      (add-cornu-track m (flex-place m a) (flex-place m b))))

(define (add-item-flex m a b guess)
  (when (and (joined? a) (joined? b)
             (equal? (flex-field a "id") (flex-field b "id"))
             (equal? (flex-field a "end") (flex-field b "end")))
    (rj-error "a track cannot join an end to itself"))
  (let ((r (flex-solve m a b guess)))
    (unless r (rj-error "no easement fits there"))
    (let* ((sol (car r))
           (id (next-track-id m))
           (join (lambda (e spec)
                   (if (joined? spec)
                       (set-entry e 'to (flex-field spec "id"))
                       e)))
           (e0 (join (spec->new-end (cadr r)) a))
           (e1 (join (spec->new-end (caddr r)) b))
           (item (list 'cornu (list 'id id) e0 e1
                       (cons 'geometry
                             (list (cons 'track-polyline (flat-polyline sol))))))
           (mid (item-anchor item)))
      (add-track (connect-end (connect-end m a id) b id)
                 (section-at m mid) item))))

(define (delete-track m id)
  (let ((t (find-track m id)))
    (if (entry t 'sketch)
        (let ((ref (args t 'sketch)))
          (case (car ref)
            ((line) (delete-line m (cadr ref)))
            ((arc) (delete-arc m (cadr ref)))
            ((object) (delete-object m (cadr ref)))
            (else (delete-cornu m (cadr ref)))))
        (delete-item-track m id))))

(define (delete-item-track m id)
  (let* ((clear
          (lambda (t)
            (if (pair? (keep (lambda (e) (eqv? (value e 'to #f) id))
                             (entries t 'end)))
                (replace-entries t 'end
                                 (lambda (e)
                                   (if (eqv? (value e 'to #f) id)
                                       (remove-entries e 'to)
                                       e)))
                t)))
         (m1 (replace-entries
              m 'section
              (lambda (s)
                (let loop ((l s))
                  (cond ((null? l) '())
                        ((and (track? (car l))
                              (equal? (value (car l) 'id) id))
                         (loop (cdr l)))
                        ((track? (car l))
                         (cons (clear (car l)) (loop (cdr l))))
                        (else (cons (car l) (loop (cdr l))))))))))
    (replace-entries m1 'endplate
                     (lambda (p)
                       (remove-entries* p (list 'track id))))))

(define (remove-entries* n e)
  (keep (lambda (x) (not (equal? x e))) n))

;;; --- creating modules and endplates ---------------------------------------

;; A new module starts as a blank sheet, its one section waiting for the
;; first loop of edges drawn. Given a size, it starts instead as a fully
;; constrained rectangle, its size changed by editing a dimension (as the
;; tests build modules).
(define (new-module name #!optional width depth)
  (if (not width)
      (add-entry (make-module name) '(sketch))
      (sized-module name width depth)))

(define (sized-module name width depth)
  (let ((corners (list (list 0.0 0.0) (list width 0.0)
                       (list width depth) (list 0.0 depth))))
    (upgrade-edges
     (add-entry
     (make-module
      name
      sections:
      (list (make-section "main"
                          (cons 'corners '(1 2 3 4))
                          (cons 'outline corners))))
     (cons 'sketch
           (append
            (map (lambda (id p) (cons 'point (cons id p)))
                 '(1 2 3 4) corners)
            (list '(constraint 1 fixed 1 0.0 0.0)
                  '(constraint 2 horizontal 1 2)
                  '(constraint 3 vertical 2 3)
                  '(constraint 4 horizontal 3 4)
                  '(constraint 5 vertical 4 1)
                  (list 'constraint 6 'length 1 2 width)
                  (list 'constraint 7 'length 2 3 depth))))))))

;; A centred, square endplate with its straight lead, as the standard asks.
(define lead-length 4.0)
(define track-spacing 1.125)            ; Free-moN S2, double track
(define fascia-clear 4.0)               ; Free-moN S2, track from the fascia

;; An edge that already has an endplate gets another track through it instead:
;; beside the outermost on the side of `at` (a clicked spot, if any), at the
;; standard spacing, and no nearer the fascia than the standard asks.
(define (add-endplate-on-edge m section index #!optional (at #f))
  (let* ((s (section-named m section))
         (o (args s 'outline))
         (n (length o)))
    (unless (< -1 index n) (rj-error "no such edge"))
    (when (and (entry s 'corners)
               (let ((ring (args s 'corners)))
                 (curved-edge m (list-ref ring index)
                              (list-ref ring (modulo (+ index 1) n)))))
      (rj-error "an endplate needs a straight edge"))
    (let ((there (plate-on-edge m section (list-ref o index)
                                (list-ref o (modulo (+ index 1) n)))))
      (cond ((not there) (new-endplate-on-edge m s section index))
            ((entry there 'point)
             (add-plate-track m s index there at))
            (else (rj-error "Endplate ~a is already on this edge"
                            (value there 'name)))))))

(define (plate-on-edge m section a b)
  (let ((f (keep (lambda (e)
                   (and (equal? (value e 'section) section)
                        (< (segment-distance (args e 'pos) a b) near)))
                 (module-endplates m))))
    (and (pair? f) (car f))))

(define (plate-points e) (args e 'point))

;; The constraint holding an endplate's tracks along edge a b, as an offset of
;; their middle from the edge's. Endplates made before there was one were held
;; by a midpoint; that is read as the same thing, an offset of zero.
(define (plate-offset cs ids ia ib)
  (let ((f (keep (lambda (c)
                   (and (eq? (constraint-kind c) 'offset)
                        (let ((p (constraint-points c)))
                          (and (memv (car p) ids) (memv (cadr p) ids)
                               (or (equal? (cddr p) (list ia ib))
                                   (equal? (cddr p) (list ib ia)))))))
                 cs)))
    (and (pair? f) (car f))))

(define (adopt-midpoint cs ids ia ib)
  (mapcat (lambda (c)
            (let ((p (constraint-points c)))
              (if (and (eq? (constraint-kind c) 'midpoint)
                       (memv (car p) ids)
                       (equal? (cdr p) (list ia ib)))
                  (let ((k (cadr c)))
                    (list (list 'constraint k 'on-line (car p) ia ib)
                          (list 'constraint (next-constraint-id cs) 'offset
                                (car p) (car p) ia ib 0.0)))
                  (list c))))
          cs))

;; The edge of its section an endplate stands on, as two corner ids.
(define (plate-edge-ids m e)
  (let* ((s (section-named m (value e 'section)))
         (ring (args s 'corners))
         (n (length ring))
         (points (sketch-points m))
         (xy (lambda (id) (cdr (assv id points)))))
    (let loop ((i 0))
      (cond ((= i n) (rj-error "Endplate ~a is not on an edge of its section"
                               (value e 'name)))
            ((< (segment-distance (args e 'pos) (xy (list-ref ring i))
                                  (xy (list-ref ring (modulo (+ i 1) n))))
                near)
             (list (list-ref ring i) (list-ref ring (modulo (+ i 1) n))))
            (else (loop (+ i 1)))))))

(define (add-plate-track m s index e at)
  (let* ((m1 (ensure-sketch m))
         (ring (args s 'corners))
         (ia (list-ref ring index))
         (ib (list-ref ring (modulo (+ index 1) (length ring))))
         (ids (plate-points e))
         (cs (adopt-midpoint (sketch-constraints m1) ids ia ib))
         (off (plate-offset cs ids ia ib))
         (points0 (sketch-points m1))
         (xy0 (lambda (id) (cdr (assv id points0))))
         (a (xy0 ia)) (b (xy0 ib))
         (len (dist a b))
         (ux (/ (- (car b) (car a)) len)) (uy (/ (- (cadr b) (cadr a)) len))
         (along (lambda (p) (+ (* (- (car p) (car a)) ux) (* (- (cadr p) (cadr a)) uy))))
         (ts (map (lambda (id) (along (xy0 id))) ids))
         (lo (apply min ts)) (hi (apply max ts))
         (low-id (list-ref ids (- (length ts) (length (memv lo ts)))))
         (high-id (list-ref ids (- (length ts) (length (memv hi ts)))))
         (fits (lambda (t) (<= (- fascia-clear near) t (+ (- len fascia-clear) near))))
         (want-high (if at
                        (>= (along at) (/ (+ lo hi) 2.0))
                        (>= (- len hi) lo)))
         ;; Held by an offset, the tracks there make room around their middle;
         ;; otherwise the new one goes on whichever side has room.
         (shift (lambda (high?) (if off (* (if high? -0.5 0.5) track-spacing) 0.0)))
         (try (lambda (high?)
                (let ((t (+ (if high? (+ hi track-spacing) (- lo track-spacing))
                            (shift high?))))
                  (and (fits t) (fits (+ lo (shift high?))) (fits (+ hi (shift high?)))
                       (list t (if high? high-id low-id) (shift high?) high?)))))
         (pick (or (try want-high) (try (not want-high))
                   (rj-error "There is no room for another track at least 4 in from the fascia")))
         (t (car pick)) (beside (cadr pick)) (moved (caddr pick)) (high? (cadddr pick))
         ;; Existing tracks and their leads slide along the edge to make room.
         (leads (keep (lambda (x) x) (map (lambda (id) (find-lead-inner m1 id)) ids)))
         (points (map (lambda (p)
                        (if (or (memv (car p) ids) (memv (car p) leads))
                            (list (car p) (+ (cadr p) (* moved ux)) (+ (caddr p) (* moved uy)))
                            p))
                      points0))
         (xy (lambda (id) (cdr (assv id points))))
         (q-xy (list (+ (car a) (* t ux)) (+ (cadr a) (* t uy))))
         ;; The new lead runs inward parallel to the one beside it.
         (bq (let ((l (find-lead-inner m1 beside)))
               (and l (xy l))))
         (bp (xy beside))
         (in (if bq
                 (let ((d (dist bp bq)))
                   (list (/ (- (car bq) (car bp)) d) (/ (- (cadr bq) (cadr bp)) d)))
                 (let ((sign (if (> (polygon-area (args s 'outline)) 0.0) 1.0 -1.0)))
                   (list (* sign (- uy)) (* sign ux)))))
         (r-xy (list (+ (car q-xy) (* lead-length (car in)))
                     (+ (cadr q-xy) (* lead-length (cadr in)))))
         (q (new-point-id points)) (r (+ q 1))
         (lines (sketch-lines m1))
         (lid (+ 1 (apply max 0 (map car lines))))
         (k (next-constraint-id cs))
         ;; The offset now spans the new outermost pair, its value unchanged.
         (cs1 (map (lambda (c)
                     (if (eq? c off)
                         (let ((p (constraint-points c)))
                           (like c (append (list 'constraint (cadr c) 'offset)
                                           (if high? (list low-id q) (list q high-id))
                                           (cddr p) (list (constraint-value c)))))
                         c))
                   cs)))
    ;; Track beyond the leads that slid follows them.
    (settled-round
     (replace-entries
      (rebuild-sketch
       m1 (append points (list (cons q q-xy) (cons r r-xy)))
       (append lines (list (list lid q r 'track)))
       (sketch-arcs m1)
       (append cs1 (list (list 'constraint k 'on-line q ia ib)
                         (list 'constraint (+ k 1) 'spacing beside q ia ib
                               (if high? track-spacing (- track-spacing)))
                         (list 'constraint (+ k 2) 'perpendicular q r ia ib)
                         (list 'constraint (+ k 3) 'length q r lead-length))))
      'endplate
      (lambda (x)
        (if (equal? (value x 'name) (value e 'name))
            (apply set-entry x 'point (append ids (list q)))
            x)))
     (append ids leads (list q r)))))

;; An endplate's offset constraint, or #f.
(define (plate-offset-of m e)
  (and (entry e 'point) (sketch-of m)
       (let ((edge (handle-exceptions x #f (plate-edge-ids m e))))
         (and edge (plate-offset (sketch-constraints m) (plate-points e)
                                 (car edge) (cadr edge))))))

;; Whether an endplate made before offsets is still held at its edge's middle.
(define (plate-midpoint? m e)
  (and (entry e 'point) (sketch-of m)
       (let ((edge (handle-exceptions x #f (plate-edge-ids m e))))
         (and edge
              (pair? (keep (lambda (c)
                             (and (eq? (constraint-kind c) 'midpoint)
                                  (memv (car (constraint-points c)) (plate-points e))
                                  (equal? (cdr (constraint-points c)) edge)))
                           (sketch-constraints m)))))))

;; Where an endplate's tracks sit along its edge: 'centre puts their middle on
;; the edge's middle, 'first puts its first track there instead. Any other
;; offset is a dimension, set like any other. One whose offset was deleted gets
;; it back.
(define (set-endplate-offset m name how)
  (let* ((m1 (ensure-sketch m))
         (f (keep (lambda (e) (equal? (value e 'name) name)) (module-endplates m1)))
         (_ (when (null? f) (rj-error "no endplate ~a" name)))
         (e (car f))
         (_ (unless (entry e 'point) (rj-error "Endplate ~a is not in the sketch" name)))
         (ids (plate-points e))
         (edge (plate-edge-ids m1 e))
         (ia (car edge)) (ib (cadr edge))
         (cs (adopt-midpoint (sketch-constraints m1) ids ia ib))
         (off (plate-offset cs ids ia ib))
         (points (sketch-points m1))
         (xy (lambda (id) (let ((p (cdr (assv id points)))) (cons (car p) (cadr p)))))
         ;; Measured along the edge the way the constraint runs, if there is one.
         (ea (if off (caddr (constraint-points off)) ia))
         (eb (if off (cadddr (constraint-points off)) ib))
         (along (lambda (id) (measure 'offset (list id id ea eb) xy)))
         (ts (map along ids))
         (lo (apply min ts)) (hi (apply max ts))
         (low-id (list-ref ids (- (length ts) (length (memv lo ts)))))
         (high-id (list-ref ids (- (length ts) (length (memv hi ts)))))
         (v (case how
              ((centre) 0.0)
              ((first) (- (/ (+ lo hi) 2.0) (car ts)))
              (else (rj-error "unknown placement ~a" how))))
         (new (list 'constraint (if off (cadr off) (next-constraint-id cs))
                    'offset low-id high-id ea eb v)))
    (solved-sketch m1 points
                   (if off
                       (map (lambda (c) (if (eq? c off) new c)) cs)
                       (append cs (list new)))
                   '())))

;; The far end of the track line leaving sketch point p, if there is one.
(define (find-lead-inner m p)
  (let ((f (keep (lambda (l) (and (track-line? l) (memv p (line-ids l))))
                 (sketch-lines m))))
    (and (pair? f)
         (let ((ids (line-ids (car f))))
           (if (eqv? (car ids) p) (cadr ids) (car ids))))))

(define (new-endplate-on-edge m s section index)
  (let* ((o (args s 'outline))
         (n (length o)))
    (let* ((a (list-ref o index))
           (b (list-ref o (modulo (+ index 1) n)))
           (len (dist a b))
           (mid (list (/ (+ (car a) (car b)) 2.0)
                      (/ (+ (cadr a) (cadr b)) 2.0)))
           (dx (/ (- (car b) (car a)) len))
           (dy (/ (- (cadr b) (cadr a)) len))
           ;; For an anticlockwise outline, outward is right of the edge.
           (sign (if (> (polygon-area o) 0.0) 1.0 -1.0))
           (nx (* sign dy)) (ny (* sign (- dx)))
           (out (wrap-angle (/ (* 180.0 (atan nx ny)) pi)))
           (id (next-track-id m))
           (inner (list (- (car mid) (* lead-length nx))
                        (- (cadr mid) (* lead-length ny))))
           (lead (list 'straight (list 'id id)
                       (list 'end (cons 'pos mid) (list 'angle out))
                       (list 'end (cons 'pos inner)
                             (list 'angle (wrap-angle (+ out 180.0)))))))
      (if (entry s 'corners)
          (sketch-endplate m section (list-ref (args s 'corners) index)
                           (list-ref (args s 'corners) (modulo (+ index 1) n))
                           mid inner out)
          (add-entry
           (add-track m section lead)
           (list 'endplate
                 (list 'name (next-plate-name m))
                 (list 'section section)
                 (cons 'pos mid)
                 (list 'angle out)
                 (list 'track id)))))))

;; In the sketch, the endplate stands on a point held on edge a b, at an offset
;; of zero from its middle, and its lead is track held square to the edge.
;; Deleting those constraints frees the endplate to move along or off the edge.
(define (sketch-endplate m section a b mid inner out)
  (let* ((m1 (ensure-sketch m))
         (points (sketch-points m1))
         (p (new-point-id points)) (q (+ p 1))
         (lines (sketch-lines m1))
         (lid (+ 1 (apply max 0 (map car lines))))
         (cs (sketch-constraints m1))
         (k (next-constraint-id cs)))
    (sync-outlines
     (add-entry
      (rebuild-sketch
       m1 (append points (list (cons p mid) (cons q inner)))
       (append lines (list (list lid p q 'track)))
       (sketch-arcs m1)
       (append cs (list (list 'constraint k 'on-line p a b)
                        (list 'constraint (+ k 1) 'offset p p a b 0.0)
                        (list 'constraint (+ k 2) 'perpendicular p q a b)
                        (list 'constraint (+ k 3) 'length p q lead-length))))
      (list 'endplate
            (list 'name (next-plate-name m1))
            (list 'section section)
            (cons 'pos mid)
            (list 'angle out)
            (list 'point p))))))

;;; --- the sketch -------------------------------------------------------------
;;;
;;; (sketch (point id x y) ... (constraint id kind ...) ...) holds the benchwork
;;; shape. A section lists its ring of point ids in (corners ...), and its
;;; (outline ...) is kept as solved coordinates, so that everything else can read
;;; a file without running the solver. Older modules get a sketch on first edit.

(define near 0.01)

(define (section-named m name)
  (let ((f (keep (lambda (s) (equal? (value s 'name) name))
                 (module-sections m))))
    (when (null? f) (rj-error "no section ~a" name))
    (car f)))

(define (sketch-of m) (entry m 'sketch))
(define (sketch-points m) (map cdr (entries (sketch-of m) 'point)))
(define (sketch-constraints m) (entries (sketch-of m) 'constraint))

;; Construction lines, as (id a b). They take part in constraints and snapping
;; but are never benchwork, so outlines, sections and output ignore them.
(define (sketch-lines m) (map cdr (entries (sketch-of m) 'line)))

;; Arcs, as (id centre a b), running anticlockwise around the centre from a to b.
;; An arc between two neighbouring corners of a section is that section's edge;
;; any other arc is construction geometry, or track.
(define (sketch-arcs m) (map cdr (entries (sketch-of m) 'arc)))

;; Lines and arcs marked track carry the symbol track after their points.
(define (line-ids l) (list (cadr l) (caddr l)))
(define (arc-ids a) (list (cadr a) (caddr a) (cadddr a)))
(define (track-line? l) (and (memq 'track (cdddr l)) #t))
(define (track-arc? a) (and (memq 'track (cddddr a)) #t))

;; Every line and arc drawn is one of three kinds: construction, which is never
;; built; track; or edge, which is benchwork. Track and edge are marked by the
;; symbol after the points; construction has no mark.
(define (edge-line? l) (and (memq 'edge (cdddr l)) #t))
(define (edge-arc? a) (and (memq 'edge (cddddr a)) #t))
(define (kind-of marks)
  (cond ((memq 'track marks) 'track) ((memq 'edge marks) 'edge)
        ((memq 'drawing marks) 'drawing) (else 'construction)))
(define (line-kind l) (kind-of (cdddr l)))
;; In a venue, an edge marked boundary is the edge of the space allotted,
;; not a wall: people can walk past it.
(define (boundary-line? l) (and (edge-line? l) (memq 'boundary (cdddr l)) #t))
(define (boundary-arc? a) (and (edge-arc? a) (memq 'boundary (cddddr a)) #t))
(define (arc-kind a) (kind-of (cddddr a)))
(define (kind-marks kind)
  (case kind
    ((track) '(track)) ((edge) '(edge)) ((drawing) '(drawing)) ((construction) '())
    (else (rj-error "a line is construction, track, edge or drawing, not ~a" kind))))

;; Cornu curves, as (id a b). They are always track, and take their shape from
;; the track they join.
(define (sketch-cornus m) (map cdr (entries (sketch-of m) 'cornu)))

(define (curved-edge m p q)
  (let ((f (keep (lambda (a) (same-edge? (cddr a) (list p q))) (sketch-arcs m))))
    (and (pair? f) (car f))))

;; What the solver sees: an arc's ends stay the same distance from its centre,
;; which it enforces as a constraint no one has to add or can delete.
(define (solver-constraints m)
  (append (map (lambda (a)
                 (list 'constraint (- (car a)) 'equal
                       (cadr a) (caddr a) (cadr a) (cadddr a)))
               (sketch-arcs m))
          (map object-rigid (sketch-objects m))
          (sketch-constraints m)))

(define (point-ref points id)
  (let ((p (assv id points)))
    (unless p (rj-error "no point ~a" id))
    p))

(define (on-segment? p a b)
  (and (< (segment-distance p a b) near)
       (> (dist p a) near) (> (dist p b) near)))

;; Adds point p to an outline wherever it lies on an edge.
(define (insert-touching o p)
  (if (pair? (keep (lambda (q) (< (dist q p) near)) o))
      o
      (let loop ((l o) (out '()))
        (if (null? l)
            (reverse out)
            (let* ((a (car l))
                   (b (if (null? (cdr l)) (car o) (cadr l))))
              (if (on-segment? p a b)
                  (append (reverse (cons a out)) (list p) (cdr l))
                  (loop (cdr l) (cons a out))))))))

(define (replace-sketch m points constraints)
  (rebuild-sketch m points (sketch-lines m) (sketch-arcs m) constraints))

(define (rebuild-sketch m points lines arcs constraints)
  (let* ((body (append (map (lambda (p) (cons 'point p)) points)
                       (map (lambda (l) (cons 'line l)) lines)
                       (map (lambda (a) (cons 'arc a)) arcs)
                       constraints))
         (extra (keep (lambda (x)
                        (not (and (pair? x)
                                  (memq (car x)
                                        '(point line arc constraint)))))
                      (cdr (sketch-of m)))))
    (set-sketch-node m (cons 'sketch (append body extra)))))

(define (set-sketch-node m node)
  (if (sketch-of m)
      (map (lambda (x) (if (and (pair? x) (eq? (car x) 'sketch)) node x)) m)
      (add-entry m node)))

;; Finds sections from the edges, then writes solved coordinates into outlines
;; and joint lines, and lays the track.
(define (sync-outlines m)
  (let ((m (weld-points m)))
    (sync-drawings (sync-heights (sync-track (sync-shapes (sync-sections (prune-plate-points (measure-driven m))))))
                   (drawing-ids m))))

;;; --- welding points held together -------------------------------------------
;;
;; Track, edges and drawings meet only where they share a point: turnouts,
;; sections and fills are all found that way. Two ends held together by a
;; coincident constraint, as a drop on a point or Shift-C makes, are made one
;; point, the constraint going with it, so that they meet. Construction keeps
;; its points apart, as constraints alone hold them. Two points a piece runs
;; between, or one placed object holds, are left as they are.

(define welded-kinds '(track edge drawing))

;; The kinds of the pieces ending at each point: ((id kind ...) ...).
(define (end-kinds m)
  (let ((table '()))
    (define (add! id kind)
      (when (memq kind welded-kinds)
        (let ((cell (assv id table)))
          (if cell
              (unless (memq kind (cdr cell)) (set-cdr! cell (cons kind (cdr cell))))
              (set! table (cons (list id kind) table))))))
    (for-each (lambda (l) (add! (cadr l) (line-kind l)) (add! (caddr l) (line-kind l))) (sketch-lines m))
    (for-each (lambda (a) (add! (caddr a) (arc-kind a)) (add! (cadddr a) (arc-kind a))) (sketch-arcs m))
    (for-each (lambda (c) (add! (cadr c) 'track) (add! (caddr c) 'track)) (sketch-cornus m))
    (for-each (lambda (id) (add! id 'track)) (object-end-ids m))
    table))

;; The first coincident constraint that ties two ends to be welded, or #f.
(define (weldable m)
  (let* ((kinds (end-kinds m))
         (joined? (lambda (p q)
                    (let ((between? (lambda (a b) (or (and (eqv? a p) (eqv? b q)) (and (eqv? a q) (eqv? b p))))))
                      (or (any? (lambda (l) (between? (cadr l) (caddr l))) (sketch-lines m))
                          ;; Nor an arc's centre to one of its ends.
                          (any? (lambda (a) (or (between? (caddr a) (cadddr a))
                                                (memv (cadr a) (list p q))))
                                (sketch-arcs m))
                          (any? (lambda (c) (between? (cadr c) (caddr c))) (sketch-cornus m))))))
         (one-body? (lambda (p q)
                      (any? (lambda (o) (and (memv p (object-points o)) (memv q (object-points o))))
                            (sketch-objects m)))))
    (let loop ((cs (sketch-constraints m)))
      (cond ((null? cs) #f)
            ((and (eq? (constraint-kind (car cs)) 'coincident)
                  (let* ((ids (constraint-points (car cs))) (p (car ids)) (q (cadr ids))
                         (kp (assv p kinds)) (kq (assv q kinds)))
                    (and kp kq (not (eqv? p q))
                         (any? (lambda (k) (memq k (cdr kq))) (cdr kp))
                         (not (joined? p q))
                         (not (one-body? p q)))))
             (car cs))
            (else (loop (cdr cs)))))))

(define (any? pred l) (and (pair? l) (or (pred (car l)) (any? pred (cdr l)))))

;; Makes drop the same point as keep, wherever it is named.
(define (merge-point m keep drop)
  (let* ((sub (lambda (id) (if (eqv? id drop) keep id)))
         (subs (lambda (l) (map sub l)))
         ;; A ring of corners never names a point twice running.
         (ring (lambda (l) (let loop ((l (subs l)) (out '()))
                             (cond ((null? l) (reverse out))
                                   ((and (pair? out) (eqv? (car l) (car out))) (loop (cdr l) out))
                                   (else (loop (cdr l) (cons (car l) out)))))))
         (constraint
          (lambda (c)
            (let ((kind (constraint-kind c)))
              (if (eq? kind 'rigid)
                  (append (list 'constraint (constraint-id c) kind (subs (cadddr c))) (cddddr c))
                  (let ((n (constraint-arity kind)))
                    (if (not n)
                        c
                        (append (list 'constraint (constraint-id c) kind)
                                (subs (constraint-points c))
                                (list-tail (cdddr c) n))))))))
         ;; Pairs of a constraint's points that, the same, leave it nothing to hold.
         (collapsed?
          (lambda (c)
            (let* ((ids (constraint-points c))
                   (same (lambda (i j) (eqv? (list-ref ids i) (list-ref ids j)))))
              (case (constraint-kind c)
                ((coincident horizontal vertical length radius) (same 0 1))
                ((parallel perpendicular equal angle offset spacing) (or (same 0 1) (same 2 3)))
                ((on-line distance midpoint) (or (same 1 2) (same 0 1) (same 0 2)))
                ((tangent perpendicular-arc) (same 2 3))
                (else #f)))))
         (sk (sketch-of m))
         (body (let loop ((l (cdr sk)) (seen '()) (out '()))
                 (if (null? l)
                     (reverse out)
                     (let ((x (car l)))
                       (cond ((not (pair? x)) (loop (cdr l) seen (cons x out)))
                             ((and (eq? (car x) 'point) (eqv? (cadr x) drop)) (loop (cdr l) seen out))
                             ((eq? (car x) 'line)
                              (loop (cdr l) seen (cons (append (list 'line (cadr x)) (subs (list (caddr x) (cadddr x)))
                                                               (cddddr x))
                                                       out)))
                             ((eq? (car x) 'arc)
                              (loop (cdr l) seen
                                    (cons (append (list 'arc (cadr x)) (subs (list (caddr x) (cadddr x) (list-ref x 4)))
                                                  (list-tail x 5))
                                          out)))
                             ((eq? (car x) 'circle)
                              (loop (cdr l) seen (cons (append (list 'circle (cadr x)) (subs (list (caddr x) (cadddr x)))
                                                               (cddddr x))
                                                       out)))
                             ((eq? (car x) 'cornu)
                              (loop (cdr l) seen (cons (append (list 'cornu (cadr x)) (subs (list (caddr x) (cadddr x)))
                                                               (cddddr x))
                                                       out)))
                             ((eq? (car x) 'object)
                              (loop (cdr l) seen
                                    (cons (map (lambda (y) (if (and (pair? y) (eq? (car y) 'points))
                                                               (cons 'points (subs (cdr y)))
                                                               y))
                                               x)
                                          out)))
                             ((and (eq? (car x) 'fill) (entry x 'corners))
                              (let ((now (ring (args x 'corners))))
                                (loop (cdr l) seen
                                      (cons (apply set-entry (if (= (length now) (length (args x 'corners)))
                                                                 x
                                                                 (remove-entries x 'sides))
                                                   'corners now)
                                            out))))
                             ((and (eq? (car x) 'constraint) (known-constraint? x))
                              (let* ((c (constraint x))
                                     (shape (cddr c)))
                                (if (or (collapsed? c) (member shape seen))
                                    (loop (cdr l) seen out)
                                    (loop (cdr l) (cons shape seen) (cons c out)))))
                             (else (loop (cdr l) seen (cons x out)))))))))
    (map (lambda (x)
           (cond ((not (pair? x)) x)
                 ((eq? (car x) 'sketch) (cons 'sketch body))
                 ((and (memq (car x) '(section joint)) (entry x 'corners))
                  (apply set-entry x 'corners (ring (args x 'corners))))
                 ((and (eq? (car x) 'endplate) (entry x 'point))
                  (apply set-entry x 'point (subs (args x 'point))))
                 (else x)))
         m)))

;; Welds every pair of ends held together, as above.
(define (weld-points m)
  (if (not (sketch-of m))
      m
      (let loop ((m m) (n 0))
        (let ((c (and (< n 10000) (weldable m))))
          (if c
              (let ((ids (constraint-points c)))
                (loop (merge-point m (min (car ids) (cadr ids)) (max (car ids) (cadr ids))) (+ n 1)))
              m)))))

;; A module or venue saved before sections kept their sides, where a line and
;; an arc join the same corners, has them found.
(define (settle-sides m)
  (if (not (edges-make-sections? m))
      m
      (let* ((pairs (map (lambda (e) (pair-key (caddr e) (cadddr e))) (edge-list m)))
             (doubled (keep (lambda (k) (> (length (keep (lambda (j) (equal? j k)) pairs)) 1)) pairs))
             (unsettled? (lambda (s) (and (not (entry s 'sides))
                                          (pair? (keep (lambda (k) (member k doubled))
                                                       (ring-keys (args s 'corners))))))))
        (if (and (pair? doubled)
                 (pair? (keep (lambda (s) (or (unsettled? s) (pair? (keep unsettled? (entries s 'hole)))))
                              (module-sections m))))
            (sync-outlines m)
            m))))

;; A constraint rebuilt from another keeps its driven mark.
(define (like old new) (if (driven? old) (append new '(driven)) new))

;; Driven dimensions take the sizes the sketch now has.
(define (measure-driven m)
  (if (or (not (sketch-of m)) (null? (keep driven? (sketch-constraints m))))
      m
      (let* ((pts (sketch-points m))
             (at (lambda (id) (let ((p (assv id pts)))
                                (and p (cons (cadr p) (caddr p))))))
             (fresh (lambda (c)
                      (let ((ids (constraint-points c)))
                        (if (and (driven? c) (not (height-kind? (constraint-kind c)))
                                 (every-point? at ids))
                            (append (list 'constraint (cadr c) (constraint-kind c))
                                    ids (list (measure (constraint-kind c) ids at))
                                    '(driven))
                            c)))))
        (replace-sketch m pts (map fresh (sketch-constraints m))))))

(define (every-point? at ids)
  (or (null? ids) (and (at (car ids)) (every-point? at (cdr ids)))))

;; An endplate stands on one point for each of its tracks. A point whose track
;; is gone leaves the endplate, and the sketch too if nothing else uses it.
;; Spacings that ran through it are joined up, the endplate's offset moves to
;; its outermost remaining tracks with its value kept, and the sketch is
;; solved again. An endplate keeps one point even with no track at all.
(define (prune-plate-points m)
  (if (not (sketch-of m))
      m
      (let* ((tracked (append (mapcat line-ids (keep track-line? (sketch-lines m)))
                              (mapcat (lambda (a) (list (caddr a) (cadddr a)))
                                      (keep track-arc? (sketch-arcs m)))
                              (mapcat cdr (sketch-cornus m))
                              (object-end-ids m)))
             (has-track? (lambda (p) (and (memv p tracked) #t)))
             (plan (map (lambda (e)
                          (let* ((ids (args e 'point))
                                 (keepers (keep has-track? ids)))
                            (cons e (if (null? keepers) (list (car ids)) keepers))))
                        (keep (lambda (e) (entry e 'point)) (module-endplates m))))
             (dropped (mapcat (lambda (x)
                                (keep (lambda (p) (not (memv p (cdr x)))) (args (car x) 'point)))
                              plan)))
        (if (null? dropped)
            m
            (let* ((points (sketch-points m))
                   (xy (lambda (id) (let ((p (cdr (point-ref points id))))
                                      (cons (car p) (cadr p)))))
                   (cs (foldl (lambda (cs x) (rejoin-plate cs (args (car x) 'point) (cdr x) xy))
                              (sketch-constraints m) plan))
                   (m1 (replace-entries
                        m 'endplate
                        (lambda (e)
                          (let ((x (keep (lambda (x) (equal? (value (car x) 'name) (value e 'name)))
                                         plan)))
                            (if (pair? x) (apply set-entry e 'point (cdar x)) e)))))
                   (used (append (drawn-point-ids m1) (ring-point-ids m1)
                                 (endplate-point-ids m1)))
                   (gone (keep (lambda (p) (not (memv p used))) dropped))
                   (points1 (keep (lambda (p) (not (memv (car p) gone))) points))
                   (cs1 (keep (lambda (c) (null? (keep (lambda (p) (uses-point? c p)) gone)))
                              cs))
                   (m2 (replace-sketch m1 points1 cs1))
                   (r (sketch-solve points1 (solver-constraints m2))))
              (if (> (cdr r) 1e-6)
                  m2
                  (replace-sketch m2 (car r) cs1)))))))

;; The constraints of an endplate that goes from standing on points `ids` to
;; just `keepers`: a spacing that ran from a kept track through a dropped one to
;; another kept track is joined up, and the offset spans the outermost kept.
(define (rejoin-plate cs ids keepers xy)
  (let* ((dropped (keep (lambda (p) (not (memv p keepers))) ids))
         (k0 (next-constraint-id cs))
         (spacing (lambda (p)
                    (mapcat (lambda (c)
                              (let ((q (constraint-points c)))
                                (cond ((not (memq (constraint-kind c) '(length spacing))) '())
                                      ((eqv? (car q) p) (list (cadr q)))
                                      ((eqv? (cadr q) p) (list (car q)))
                                      (else '()))))
                            cs)))
         ;; Kept tracks on either side of a run of dropped ones, found by
         ;; following spacings through the dropped points.
         (joins
          (let loop ((l dropped) (seen '()) (out '()))
            (if (null? l)
                out
                (if (memv (car l) seen)
                    (loop (cdr l) seen out)
                    (let walk ((todo (list (car l))) (run '()) (ends '()))
                      (cond ((null? todo)
                             (loop (cdr l) (append run seen)
                                   (if (= (length ends) 2) (cons ends out) out)))
                            ((memv (car todo) run) (walk (cdr todo) run ends))
                            (else
                             (let* ((p (car todo))
                                    (ns (keep (lambda (q) (memv q ids)) (spacing p))))
                               (walk (append (cdr todo) (keep (lambda (q) (memv q dropped)) ns))
                                     (cons p run)
                                     (append ends (keep (lambda (q) (and (memv q keepers)
                                                                         (not (memv q ends))))
                                                        ns)))))))))))
         (added (let loop ((l joins) (k k0))
                  (if (null? l)
                      '()
                      (let* ((a (caar l)) (b (cadar l))
                             (c (list 'constraint k 'length a b (measure 'length (list a b) xy))))
                        (cons (as-spacing cs c xy) (loop (cdr l) (+ k 1)))))))
         (respan
          (lambda (c)
            (let ((q (constraint-points c)))
              (if (and (eq? (constraint-kind c) 'offset)
                       (memv (car q) ids) (memv (cadr q) ids)
                       (or (memv (car q) dropped) (memv (cadr q) dropped)))
                  (let* ((ea (caddr q)) (eb (cadddr q))
                         (along (lambda (id) (measure 'offset (list id id ea eb) xy)))
                         (ts (map along keepers))
                         (lo (list-ref keepers (- (length ts) (length (memv (apply min ts) ts)))))
                         (hi (list-ref keepers (- (length ts) (length (memv (apply max ts) ts))))))
                    (like c (list 'constraint (cadr c) 'offset lo hi ea eb (constraint-value c))))
                  c)))))
    (append (map respan cs) added)))

(define (sync-shapes m)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (let ((p (point-ref points id)))
                            (list (cadr p) (caddr p)))))
         (sk (entry m 'sketch)) (sections (module-sections m)))
    (replace-entries
     (replace-entries
      m 'section
      (lambda (s)
        (if (entry s 'corners)
            ;; One whose edges no longer close keeps its corners as they were,
            ;; but for those since deleted.
            (let ((there (keep (lambda (id) (assv id points)) (args s 'corners))))
              (apply set-entry (if (= (length there) (length (args s 'corners)))
                                   s
                                   (apply set-entry (remove-entries s 'sides) 'corners there))
                     'outline (map xy there)))
            s)))
     'joint
     (lambda (j)
       (if (entry j 'corners)
           ;; Along an arc the line follows it, so track is cut on the joint.
           (let ((sides (joint-sides sk sections j)))
             (apply set-entry j 'line
                    (if (null? (keep caddr sides))
                        (map xy (args j 'corners))
                        (append (parameterize ((chord-degrees 2.0))
                                  (mapcat (lambda (side) (side-points side xy)) sides))
                                (list (xy (cadr (last-of sides))))))))
           j)))))

(define (new-point-id points)
  (+ 1 (apply max 0 (map car points))))

;; Gives a module a sketch from its outlines, sharing corners between sections,
;; with its outlines as edge lines.
(define (ensure-sketch m)
  (upgrade-spacings (upgrade-edges (sketch-from-outlines m))))

;; The line two points are both held on, as (a b), or #f.
(define (shared-line cs p q)
  (let* ((on (lambda (id)
               (map (lambda (c) (cdr (constraint-points c)))
                    (keep (lambda (c) (and (eq? (constraint-kind c) 'on-line)
                                           (eqv? (car (constraint-points c)) id)))
                          cs))))
         (f (keep (lambda (e) (pair? (keep (lambda (e2) (same-edge? e e2)) (on q))))
                  (on p))))
    (and (pair? f) (car f))))

;; A length between two points held on one line becomes a spacing along it,
;; which keeps the side each is on. Plain lengths are met as well with the two
;; the other way round, so a drag could fold one track over its neighbour.
(define (as-spacing cs c xy)
  (let* ((p (and (eq? (constraint-kind c) 'length) (constraint-points c)))
         (line (and p (shared-line cs (car p) (cadr p)))))
    (if (not line)
        c
        (let* ((ids (list (car p) (cadr p) (car line) (cadr line)))
               (now (measure 'spacing ids xy))
               (v (abs (constraint-value c))))
          (like c (append (list 'constraint (cadr c) 'spacing) ids
                          (list (if (< now 0.0) (- v) v))))))))

(define (upgrade-spacings m)
  (if (not (sketch-of m))
      m
      (let* ((cs (sketch-constraints m))
             (points (sketch-points m))
             (xy (lambda (id) (let ((p (cdr (point-ref points id)))) (cons (car p) (cadr p)))))
             (cs1 (map (lambda (c) (as-spacing cs c xy)) cs)))
        (if (equal? cs cs1) m (replace-sketch m points cs1)))))

(define (sketch-from-outlines m)
  (if (sketch-of m)
      m
      (let* ((sections (keep (lambda (s) (entry s 'outline))
                             (module-sections m)))
             (all (mapcat (lambda (s) (args s 'outline)) sections))
             (points '())
             (id-for
              (lambda (p)
                (let ((f (keep (lambda (q) (< (dist (cdr q) p) near)) points)))
                  (if (pair? f)
                      (caar f)
                      (let ((id (new-point-id points)))
                        (set! points (append points (list (cons id p))))
                        id)))))
             (with
              (replace-entries
               m 'section
               (lambda (s)
                 (if (entry s 'outline)
                     (let ((ring (foldl insert-touching (args s 'outline) all)))
                       (set-entry s 'corners)
                       (add-entry* s (cons 'corners (map id-for ring))))
                     s)))))
        (add-entry with
                   (cons 'sketch
                         (map (lambda (p) (cons 'point p)) points))))))

(define (add-entry* s e)
  (add-entry (remove-entries s (car e)) e))

;; The sketch solved with these points moved as little as can be; where it
;; cannot be, as it stands.
(define (settled-round m heavy)
  (handle-exceptions e
    (if (rj-error? e) (sync-outlines m) (abort e))
    (solved-sketch m (sketch-points m) (sketch-constraints m) heavy)))

;; Refuses an edit that brings a piece's two ends together, which leaves it no
;; length and no direction.
(define (refuse-flat before after)
  (let* ((flat (lambda (m)
                 (let ((xy (lambda (id) (cdr (point-ref (sketch-points m) id)))))
                   (append
                    (mapcat (lambda (l) (if (or (eqv? (cadr l) (caddr l)) (< (dist (xy (cadr l)) (xy (caddr l))) 1e-6))
                                            (list (list 'line (car l))) '()))
                            (sketch-lines m))
                    (mapcat (lambda (a) (if (or (eqv? (caddr a) (cadddr a)) (< (dist (xy (caddr a)) (xy (cadddr a))) 1e-6))
                                            (list (list 'arc (car a))) '()))
                            (sketch-arcs m))
                    (mapcat (lambda (c) (if (or (eqv? (cadr c) (caddr c)) (< (dist (xy (cadr c)) (xy (caddr c))) 1e-6))
                                            (list (list 'cornu (car c))) '()))
                            (sketch-cornus m))))))
         (now (flat after)))
    (when (pair? now)
      (let ((was (flat before)))
        (when (pair? (keep (lambda (x) (not (member x was))) now))
          (rj-error "that would bring the two ends of a line together"))))
    after))

(define (solved-sketch m points constraints heavy)
  (let* ((r (sketch-solve points
                          (append (keep negative-constraint?
                                        (solver-constraints m))
                                  constraints)
                          heavy)))
    (when (> (cdr r) 1e-6)
      (rj-error "the constraints cannot all be met"))
    (sync-outlines (refuse-flat m (replace-sketch m (car r) constraints)))))

;; Where every point goes if this one is dragged to (x y), as a new point list.
(define (dragged-points m id x y)
  (let* ((m1 (ensure-sketch m))
         (points (map (lambda (p)
                        (if (eqv? (car p) id) (list id x y) p))
                      (sketch-points m1)))
         (r (sketch-solve points (solver-constraints m1) (list id))))
    (point-ref points id)
    (and (<= (cdr r) 1e-6) (car r))))

;; The module with its sketch points replaced by solved ones, for drag previews.
(define (with-points m pts)
  (let ((m1 (ensure-sketch m)))
    (sync-outlines (replace-sketch m1 pts (sketch-constraints m1)))))

(define (move-sketch-point m id x y)
  (let ((m1 (ensure-sketch m)))
    (let ((pts (dragged-points m1 id x y)))
      (unless pts (rj-error "the constraints do not allow that"))
      (sync-outlines (refuse-flat m1 (replace-sketch m1 pts (sketch-constraints m1)))))))

(define (negative-constraint? c) (< (cadr c) 0))

(define (next-constraint-id cs)
  (+ 1 (apply max 0 (map cadr cs))))

(define (constraint-words cs ids)
  (string-intersperse
   (map (lambda (id)
          (let ((c (keep (lambda (x) (eqv? (cadr x) id)) cs)))
            (if (pair? c)
                (symbol->string (constraint-kind (car c)))
                "?")))
        ids)
   ", "))

;; ids follow the kind's order. For a dimension, value #f means the current size.
(define (add-constraint m kind ids #!optional value)
  (if (height-kind? kind)
      (car (add-height m kind ids value))
      (add-plan-constraint m kind ids value)))

;; True while many constraints are added as one edit, which makes the module's
;; items agree with its sketch once, at the end.
(define adding-many (make-parameter #f))

(define (add-plan-constraint m kind ids #!optional value)
  (let ((m1 (ensure-sketch m)))
    (unless (constraint-arity kind) (rj-error "unknown constraint ~a" kind))
    (unless (= (length ids) (constraint-arity kind))
      (rj-error "~a needs ~a points" kind (constraint-arity kind)))
    (for-each (lambda (i) (point-ref (sketch-points m1) i)) ids)
    (let* ((points (sketch-points m1))
           (stored (sketch-constraints m1))
           (cs (solver-constraints m1))
           (at (lambda (id) (let ((p (point-ref points id)))
                              (cons (cadr p) (caddr p)))))
           (tail (cond ((eq? kind 'fixed)
                        (let ((p (at (car ids)))) (list (car p) (cdr p))))
                       ((dimension-kind? kind)
                        (list (or value (measure kind ids at))))
                       (else '())))
           (id (next-constraint-id stored))
           (c (as-spacing cs (append (list 'constraint id kind) ids tail) at))
           (all (append cs (list c)))
           ;; Only what it is tied to can move, or be at odds with it.
           (group (sketch-group c points cs))
           (with-c (append (cdr group) (list c)))
           (before (cdr (assq 'rank (sketch-analyze (car group) (cdr group)))))
           (solved (sketch-solve (car group) with-c))
           (after (sketch-analyze (car solved) with-c))
           (moved (let loop ((l points) (new (car solved)))
                    (cond ((null? l) '())
                          ((and (pair? new) (eqv? (caar l) (caar new)))
                           (cons (car new) (loop (cdr l) (cdr new))))
                          (else (cons (car l) (loop (cdr l) new)))))))
      (let ((dep (keep (lambda (group) (memv id group))
                       (cdr (assq 'dependent after)))))
        ;; Checked first, so that one said to follow from the others holds.
        (when (> (cdr solved) 1e-6)
          (if (pair? dep)
              (rj-error "~a cannot be met with: ~a" kind (constraint-words all (car dep)))
              (rj-error "~a cannot be met with the others" kind)))
        ;; Two points already held to one line are half coincident: only where
        ;; they lie along it is new. That half is still wanted, and the solver
        ;; takes the repeated half as long as it agrees.
        (when (and (pair? dep)
                   (not (and (eq? kind 'coincident)
                             (> (cdr (assq 'rank after)) before))))
          (rj-error "~a already follows from: ~a"
                    kind (constraint-words all (car dep))))
        (when (<= (cdr (assq 'rank after)) before)
          (rj-error "~a adds nothing new" kind))
        ((if (adding-many) (lambda (m) m) sync-outlines)
         (refuse-flat m1 (replace-sketch m1 moved (append stored (list c)))))))))

;; Adds a dimension at its present size. One the sketch already settles is
;; added driven instead, to show the size without holding it, rather than
;; refused. Returns (module . driven?).
(define (add-dimension m kind ids)
  (if (height-kind? kind)
      (add-height m kind ids)
      (add-plan-dimension m kind ids)))

(define (add-plan-dimension m kind ids)
  (handle-exceptions e
    (if (and (rj-error? e) (dimension-kind? kind)
             (already-holds? (rj-error-message e)))
        (cons (add-driven m kind ids) #t)
        (abort e))
    (cons (add-constraint m kind ids) #f)))

(define (add-driven m kind ids)
  (let* ((m1 (ensure-sketch m))
         (points (sketch-points m1))
         (stored (sketch-constraints m1))
         (at (lambda (id) (let ((p (point-ref points id)))
                            (cons (cadr p) (caddr p)))))
         (c (as-spacing (solver-constraints m1)
                        (append (list 'constraint (next-constraint-id stored) kind)
                                ids (list (measure kind ids at)))
                        at)))
    (sync-outlines (replace-sketch m1 points (append stored (list (append c '(driven))))))))

;; Makes a dimension driven, or driving again at the size it now has. Driving,
;; it must add something the others do not already say.
(define (set-driven m id on)
  (let* ((m1 (ensure-sketch m))
         (stored (sketch-constraints m1))
         (f (keep (lambda (c) (eqv? (cadr c) id)) stored)))
    (when (null? f) (rj-error "no constraint ~a" id))
    (let* ((c (car f)) (kind (constraint-kind c)) (ids (constraint-points c))
           (plain (append (list 'constraint id kind) ids (list (constraint-value c)))))
      (unless (dimension-kind? kind) (rj-error "that has no dimension"))
      (cond ((eq? on (driven? c)) m1)
            ((and (height-kind? kind) (not on)) (set-height-driving m1 c))
            (on (sync-outlines
                 (replace-sketch m1 (sketch-points m1)
                                 (map (lambda (x) (if (eq? x c) (append plain '(driven)) x))
                                      stored))))
            (else
             (let* ((others (replace-sketch m1 (sketch-points m1)
                                            (keep (lambda (x) (not (eq? x c))) stored)))
                    (m2 (add-constraint others kind ids (constraint-value c)))
                    (new (car (reverse (sketch-constraints m2)))))
               (sync-outlines
                (replace-sketch m2 (sketch-points m2)
                                (map (lambda (x)
                                       (if (eq? x c) (cons 'constraint (cons id (cddr new))) x))
                                     stored)))))))))

;; Ties several points to one place, as one edit: each to the first by number,
;; which is the one that stays when they are made one point. Points already
;; tied, directly or through others, are passed over.
(define (tie-points m ids0)
  (when (< (length ids0) 2) (rj-error "pick two or more points to tie"))
  (let loop ((ids (sort ids0 <)) (l (cdr (sort ids0 <))) (m m) (added 0))
    (if (null? l)
        (if (= added 0) (rj-error "those points are already tied together") m)
        (let ((next (handle-exceptions e
                      (cond ((not (rj-error? e)) (abort e))
                            ((already-holds? (rj-error-message e)) #f)
                            (else (abort e)))
                      (add-constraint m 'coincident (list (car ids) (car l))))))
          (if next
              (loop ids (cdr l) next (+ added 1))
              (loop ids (cdr l) m added))))))

(define (delete-constraint m id)
  (let* ((m1 (ensure-sketch m))
         (cs (sketch-constraints m1)))
    (unless (pair? (keep (lambda (c) (eqv? (cadr c) id)) cs))
      (rj-error "no constraint ~a" id))
    (let ((m2 (replace-sketch m1 (sketch-points m1)
                              (keep (lambda (c) (not (eqv? (cadr c) id))) cs))))
      ;; A height or grade gone changes the heights of the track.
      (if (any? (lambda (c) (and (eqv? (cadr c) id) (known-constraint? c)
                                 (height-kind? (constraint-kind c))))
                cs)
          (sync-heights m2)
          m2))))

(define (set-dimension m id v)
  (let* ((m1 (ensure-sketch m))
         (f (keep (lambda (c) (eqv? (cadr c) id)) (sketch-constraints m1))))
    (if (and (pair? f) (known-constraint? (car f)) (height-kind? (constraint-kind (car f))))
        (if (driven? (car f))
            (rj-error "that dimension only measures; make it driving to set it")
            (set-height-value m1 (car f) v))
        (set-plan-dimension m1 id v))))

(define (set-plan-dimension m id v)
  (let* ((m1 (ensure-sketch m))
         (cs (sketch-constraints m1))
         (f (keep (lambda (c) (eqv? (cadr c) id)) cs)))
    (when (null? f) (rj-error "no constraint ~a" id))
    (let* ((c (car f)) (kind (constraint-kind c)))
      (unless (dimension-kind? kind) (rj-error "that has no dimension"))
      (when (driven? c)
        (rj-error "that dimension only measures; make it driving to set it"))
      (when (and (memq kind '(length radius)) (<= v 0.0))
        (rj-error "a length must be positive"))
      (when (and (eq? kind 'angle) (not (< 0.0 v 180.0)))
        (rj-error "An angle must be between 0 and 180 degrees"))
      ;; An offset, spacing or distance is shown without its sign, so a value typed keeps the side
      ;; it is on; a negative one moves it across.
      ;; An angle is given as shown, between the lines as they run from where
      ;; they meet, and keeps its sense.
      (when (and (eq? kind 'spacing) (< (abs v) near))
        (rj-error "a spacing must be more than nothing"))
      (let* ((v (cond ((and (memq kind '(offset spacing distance)) (< (constraint-value c) 0.0)) (- v))
                      ((eq? kind 'angle)
                       (let* ((turn (angle-turn m1 c))
                              (now (wrap180 (+ (constraint-value c) turn))))
                         (wrap180 (- (if (< now 0.0) (- v) v) turn))))
                      (else v)))
             (new (append (list 'constraint id kind) (constraint-points c)
                          (list v))))
        (solved-sketch m1 (sketch-points m1)
                       (map (lambda (x) (if (eq? x c) new x)) cs)
                       '())))))

;; An angle constraint is stored as the turn from one line's a->b direction to
;; the other's, which depends on the order of points no one sees. Shown, it is
;; the angle between the two lines as they run out from where they meet, toward
;; each line: 30 degrees between the ends of a wedge, not 150. This is how much
;; to add to the stored turn for that: 180 if just one line runs back toward
;; the meeting point, else 0, as also for parallel lines.
(define (angle-turn m c)
  (let* ((pts (sketch-points m))
         (xy (lambda (id) (cdr (assv id pts))))
         (p (map xy (constraint-points c)))
         (a (car p)) (b (cadr p)) (c0 (caddr p)) (d (cadddr p))
         (r1x (- (car b) (car a))) (r1y (- (cadr b) (cadr a)))
         (r2x (- (car d) (car c0))) (r2y (- (cadr d) (cadr c0)))
         (den (- (* r1x r2y) (* r1y r2x)))
         (ex (- (car c0) (car a))) (ey (- (cadr c0) (cadr a))))
    (if (< (abs den) (* 1e-9 (sqrt (+ (* r1x r1x) (* r1y r1y)))
                       (sqrt (+ (* r2x r2x) (* r2y r2y)))))
        0.0
        (let ((t (/ (- (* ex r2y) (* ey r2x)) den))
              (u (/ (- (* ex r1y) (* ey r1x)) den)))
          (if (eq? (> 0.5 t) (> 0.5 u)) 0.0 180.0)))))

(define (wrap180 a) (- a (* 360.0 (floor (/ (+ a 180.0) 360.0)))))

(define (angle-shown m c)
  (abs (wrap180 (+ (constraint-value c) (angle-turn m c)))))

;;; --- outlines and sections, in sketch terms ---------------------------------

(define (section-corners m name)
  (args (section-named m name) 'corners))

(define (corner-id m name index)
  (let ((o (section-corners m name)))
    (unless (< -1 index (length o)) (rj-error "no such corner"))
    (list-ref o index)))

(define (move-outline-vertex m name index x y)
  (let ((m1 (ensure-sketch m)))
    (move-sketch-point m1 (corner-id m1 name index) x y)))

(define (adjacent-in? ring a b)
  (let loop ((l ring))
    (if (null? l)
        #f
        (let ((p (car l)) (q (if (null? (cdr l)) (car ring) (cadr l))))
          (or (and (eqv? p a) (eqv? q b))
              (and (eqv? p b) (eqv? q a))
              (loop (cdr l)))))))

;; Constraints name points, not edges, so a new corner between two points leaves
;; them all meaning what they did. The new corner starts free.
(define (insert-outline-vertex m name index x y)
  (let* ((m1 (ensure-sketch m))
         (ring (section-corners m1 name))
         (a (corner-id m1 name index))
         (b (list-ref ring (modulo (+ index 1) (length ring))))
         (e (edge-between m1 a b))
         (points (sketch-points m1))
         (id (new-point-id points))
         (at (if (edge-centre e)
                 (on-circle (cdr (point-ref points (edge-centre e)))
                            (cdr (point-ref points a))
                            (list x y))
                 (list x y))))
    ;; A corner on an arc cuts it in two, about the same centre.
    (sync-outlines
     (split-edge-at (rebuild-sketch m1 (append points (list (cons id at)))
                                    (sketch-lines m1) (sketch-arcs m1)
                                    (sketch-constraints m1))
                    e id))))

;; The edge line or arc between two points.
(define (edge-between m a b)
  (let ((f (keep (lambda (e) (equal? (pair-key (caddr e) (cadddr e)) (pair-key a b)))
                 (edge-list m))))
    (when (null? f) (rj-error "no edge there"))
    (car f)))

(define (uses-point? c id)
  (and (constraint-arity (constraint-kind c))
       (memv id (constraint-points c))))

(define (delete-outline-vertex m name index)
  (let ((m1 (ensure-sketch m)))
    (delete-corner m1 (corner-id m1 name index))))

;; A corner between two straight edges, or two arcs about one centre, goes,
;; leaving one edge from neighbour to neighbour.
(define (delete-corner m id)
  (let* ((m1 (drop-doubled-at (ensure-sketch m) id))
         (at (keep (lambda (e) (or (eqv? (caddr e) id) (eqv? (cadddr e) id))) (edge-list m1)))
         (far (lambda (e) (if (eqv? (caddr e) id) (cadddr e) (caddr e)))))
    (unless (= (length at) 2)
      (rj-error (cond ((< (length at) 2) "that is not a corner between two edges")
                      ((> (length (keep (lambda (s) (memv id (args s 'corners)))
                                        (module-sections m1)))
                          1)
                       "that corner is shared with another section")
                      (else (sprintf "~a edges meet at that corner; take one away first"
                                     (length at))))))
    (let ((e1 (car at)) (e2 (cadr at)))
      (when (pair? (keep (lambda (e) (equal? (pair-key (caddr e) (cadddr e))
                                             (pair-key (far e1) (far e2))))
                         (edge-list m1)))
        (rj-error "an outline needs three corners"))
      (let* ((lines (keep (lambda (l) (not (and (edge-line? l)
                                                (memv (car l) (map cadr (keep (lambda (e) (eq? (car e) 'line)) at))))))
                          (sketch-lines m1)))
             (arcs (keep (lambda (a) (not (and (edge-arc? a)
                                               (memv (car a) (map cadr (keep (lambda (e) (eq? (car e) 'arc)) at))))))
                         (sketch-arcs m1)))
             (both-lines (and (not (edge-centre e1)) (not (edge-centre e2))))
             (both-arcs (and (edge-centre e1) (edge-centre e2)
                             (eqv? (edge-centre e1) (edge-centre e2))))
             (_ (unless (or both-lines both-arcs)
                  (rj-error "straighten the curve before taking out that corner")))
             ;; What both were, as the boundary of a space, the one is.
             (marks (let ((other (edge-marks m1 e2))) (keep (lambda (k) (member k other)) (edge-marks m1 e1))))
             (lines2 (if both-lines
                         (append lines (list (cons* (+ 1 (apply max 0 (map car (sketch-lines m1))))
                                                    (far e1) (far e2) marks)))
                         lines))
             ;; Arcs run anticlockwise: the one ending here comes first.
             (arcs2 (if both-arcs
                        (let ((in (if (eqv? (cadddr e1) id) e1 e2))
                              (out (if (eqv? (cadddr e1) id) e2 e1)))
                          (append arcs (list (cons (next-arc-id (sketch-arcs m1))
                                                   (cons* (edge-centre e1) (caddr in) (cadddr out) marks)))))
                        arcs))
             (m2 (rebuild-sketch m1 (sketch-points m1) lines2 arcs2 (sketch-constraints m1)))
             ;; A construction line may end here; it keeps the point and what binds it.
             (still (or (memv id (drawn-point-ids m2)) (memv id (endplate-point-ids m2)))))
        (sync-outlines
         (if still
             m2
             (replace-sketch m2
                             (keep (lambda (p) (not (eqv? (car p) id))) (sketch-points m2))
                             (keep (lambda (c) (not (uses-point? c id)))
                                   (sketch-constraints m2)))))))))

;; Everything that uses point id, so a point can say why it is there:
;; (section name), (line id kind), (arc id kind role), (cornu id),
;; (endplate name) and (constraint id kind), role being centre or end.
(define (point-uses m id)
  (let ((m1 (ensure-sketch m)))
    (append
     (map (lambda (s) (list 'section (value s 'name)))
          (keep (lambda (s) (memv id (args s 'corners))) (module-sections m1)))
     (map (lambda (l) (list 'line (car l) (line-kind l)))
          (keep (lambda (l) (memv id (list (cadr l) (caddr l)))) (sketch-lines m1)))
     (mapcat (lambda (a)
               (cond ((eqv? (cadr a) id) (list (list 'arc (car a) (arc-kind a) 'centre)))
                     ((memv id (list (caddr a) (cadddr a))) (list (list 'arc (car a) (arc-kind a) 'end)))
                     (else '())))
             (sketch-arcs m1))
     (map (lambda (c) (list 'cornu (car c)))
          (keep (lambda (c) (memv id (list (cadr c) (caddr c)))) (sketch-cornus m1)))
     (map (lambda (c) (list 'circle (car c) (circle-kind c)))
          (keep (lambda (c) (memv id (circle-ids c))) (sketch-circles m1)))
     (map (lambda (e) (list 'endplate (value e 'name)))
          (keep (lambda (e) (and (entry e 'point) (memv id (args e 'point))))
                (module-endplates m1)))
     (map (lambda (o) (list 'object (object-id o)))
          (keep (lambda (o) (memv id (object-points o))) (sketch-objects m1)))
     (map (lambda (c) (list 'constraint (constraint-id c) (constraint-kind c)))
          (keep (lambda (c) (uses-point? c id)) (sketch-constraints m1))))))

;; Lines and arcs of one kind lying exactly on one another: the same two ends,
;; and for arcs the same centre, so the same way round. Track is left to
;; stacked-tracks. ((line|arc kept extra) ...), the later drawn being the extra.
(define (doubled-lines m)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (cdr (point-ref points id))))
         (same? (lambda (a b) (or (eqv? a b) (< (dist (xy a) (xy b)) near))))
         (kind (lambda (marks) (kind-of marks)))
         (found
          (lambda (tag l same-shape? marks)
            (let loop ((l l) (out '()))
              (if (null? l)
                  (reverse out)
                  (loop (cdr l)
                        (append (reverse
                                 (map (lambda (q) (list tag (car (car l)) (car q)))
                                      (keep (lambda (q)
                                              (and (eq? (kind (marks (car l))) (kind (marks q)))
                                                   (same-shape? (car l) q)))
                                            (cdr l))))
                                out)))))))
    (append
     (found 'line
            (keep (lambda (l) (not (track-line? l))) (sketch-lines m))
            (lambda (p q) (or (and (same? (cadr p) (cadr q)) (same? (caddr p) (caddr q)))
                              (and (same? (cadr p) (caddr q)) (same? (caddr p) (cadr q)))))
            cdddr)
     (found 'arc
            (keep (lambda (a) (not (track-arc? a))) (sketch-arcs m))
            (lambda (p q) (and (same? (cadr p) (cadr q)) (same? (caddr p) (caddr q))
                               (same? (cadddr p) (cadddr q))))
            cddddr))))

;; The sketch without the extra of each doubled edge ending at point id.
(define (drop-doubled-at m id)
  (let* ((extra (keep (lambda (d)
                        (let ((x (if (eq? (car d) 'line)
                                     (assv (caddr d) (sketch-lines m))
                                     (assv (caddr d) (sketch-arcs m)))))
                          (and (if (eq? (car d) 'line) (edge-line? x) (edge-arc? x))
                               (memv id (if (eq? (car d) 'line)
                                            (list (cadr x) (caddr x))
                                            (list (caddr x) (cadddr x)))))))
                      (doubled-lines m)))
         (gone? (lambda (tag) (lambda (x) (any? (lambda (d) (and (eq? (car d) tag)
                                                                  (eqv? (caddr d) (car x))))
                                                 extra)))))
    (if (null? extra)
        m
        (rebuild-sketch m (sketch-points m)
                        (keep (lambda (l) (not ((gone? 'line) l))) (sketch-lines m))
                        (keep (lambda (a) (not ((gone? 'arc) a))) (sketch-arcs m))
                        (sketch-constraints m)))))

(define (edge-gap p o)
  (let loop ((l o) (best 1e30))
    (if (null? l)
        best
        (let ((b (if (null? (cdr l)) (car o) (cadr l))))
          (loop (cdr l) (min best (segment-distance p (car l) b)))))))

;; Cuts a section along the line between two of its corners: an edge between
;; them makes two areas, and so two sections.
(define (split-section m name i j)
  (let* ((m0 (ensure-sketch m))
         (s (section-named m0 name))
         (ring (args s 'corners))
         (n (length ring)))
    (unless (and (< -1 i n) (< -1 j n)) (rj-error "no such corner"))
    (when (or (= i j)
              (= (modulo (+ i 1) n) j)
              (= (modulo (+ j 1) n) i))
      (rj-error "pick two corners that are not next to each other"))
    (let ((lines (sketch-lines m0)))
      (sync-outlines
       (rebuild-sketch m0 (sketch-points m0)
                       (append lines (list (list (+ 1 (apply max 0 (map car lines)))
                                                 (list-ref ring i) (list-ref ring j) 'edge)))
                       (sketch-arcs m0) (sketch-constraints m0))))))

(define (ring-edges ring)
  (let loop ((l ring) (out '()))
    (if (null? l)
        (reverse out)
        (loop (cdr l)
              (cons (list (car l) (if (null? (cdr l)) (car ring) (cadr l)))
                    out)))))

(define (same-edge? e f)
  (or (and (eqv? (car e) (car f)) (eqv? (cadr e) (cadr f)))
      (and (eqv? (car e) (cadr f)) (eqv? (cadr e) (car f)))))

;; A corner on a straight run can go if the only constraints using it are about
;; direction, which carry over to the longer edge.
(define (direction-only? c id)
  (or (not (uses-point? c id))
      (memq (constraint-kind c) '(horizontal vertical parallel perpendicular))))

;; In each edge of a direction constraint, q gives way to the far neighbour.
(define (fold-corner c q p r)
  (let loop ((l (constraint-points c)) (out '()))
    (if (null? l)
        (append (list 'constraint (constraint-id c) (constraint-kind c))
                (reverse out))
        (let* ((a (car l)) (b (cadr l)))
          (loop (cddr l)
                (cons (cond ((eqv? b q) (if (eqv? a p) r p)) (else b))
                      (cons (cond ((eqv? a q) (if (eqv? b p) r p)) (else a))
                            out)))))))

(define (same-rule? a b)
  (and (eq? (constraint-kind a) (constraint-kind b))
       (equal? (constraint-points a) (constraint-points b))))

(define (without-repeats cs)
  (let loop ((l cs) (out '()))
    (cond ((null? l) (reverse out))
          ((and (constraint-arity (constraint-kind (car l)))
                (pair? (keep (lambda (x)
                               (and (constraint-arity (constraint-kind x))
                                    (same-rule? x (car l))))
                             out)))
           (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

;; Merges b into a by taking away the edges between them. The corners where
;; they met go too where they now sit on a straight run.
(define (merge-sections m a b)
  (when (equal? a b) (rj-error "pick two different sections"))
  (let* ((m0 (ensure-sketch m))
         (ra (args (section-named m0 a) 'corners))
         (rb (args (section-named m0 b) 'corners)))
    (when (or (null? ra) (null? rb))
      (rj-error "sections need outlines to merge"))
    (let* ((shared (keep (lambda (k) (member k (ring-keys rb))) (ring-keys ra)))
           (gone (keep (lambda (e) (member (pair-key (caddr e) (cadddr e)) shared))
                       (edge-list m0))))
      (when (null? gone) (rj-error "those sections do not share an edge"))
      (let* ((ends (dedupe (mapcat (lambda (e) (list (caddr e) (cadddr e))) gone)))
             (m1 (rebuild-sketch
                  m0 (sketch-points m0)
                  (keep (lambda (l) (not (memq (car l) (map cadr (keep (lambda (e) (eq? (car e) 'line)) gone)))))
                        (sketch-lines m0))
                  (keep (lambda (x) (not (memq (car x) (map cadr (keep (lambda (e) (eq? (car e) 'arc)) gone)))))
                        (sketch-arcs m0))
                  (sketch-constraints m0)))
             (m2 (sync-outlines m1)))
        (foldl (lambda (m id) (or (fold-straight-corner m id) m)) m2 ends)))))

;; Takes out a corner that two straight edges meet at in line, if nothing else
;; holds it there; #f if it must stay.
(define (fold-straight-corner m id)
  (let* ((points (sketch-points m))
         (p (assv id points))
         (at (keep (lambda (e) (or (eqv? (caddr e) id) (eqv? (cadddr e) id))) (edge-list m))))
    (and p (= (length at) 2)
         (not (edge-centre (car at))) (not (edge-centre (cadr at)))
         (let* ((far (lambda (e) (if (eqv? (caddr e) id) (cadddr e) (caddr e))))
                (xy (lambda (i) (cdr (point-ref points i)))))
           (and (< (segment-distance (xy id) (xy (far (car at))) (xy (far (cadr at)))) 0.002)
                (not (memv id (mapcat (lambda (l) (if (edge-line? l) '() (line-ids l))) (sketch-lines m))))
                (let* ((p (far (car at))) (r (far (cadr at)))
                       ;; Holding it on the run it sits in means nothing once it goes.
                       (on-run? (lambda (c)
                                  (and (known-constraint? c)
                                       (memq (constraint-kind c) '(on-line midpoint))
                                       (let ((ps (constraint-points c)))
                                         (and (eqv? (car ps) id)
                                              (equal? (pair-key (cadr ps) (caddr ps)) (pair-key p r)))))))
                       (cs (keep (lambda (c) (not (on-run? c))) (sketch-constraints m))))
                  (and (null? (keep (lambda (c) (not (direction-only? c id)))
                                    (keep known-constraint? cs)))
                       (delete-corner
                        (replace-sketch
                         m (sketch-points m)
                         (without-repeats
                          (map (lambda (c)
                                 (if (and (known-constraint? c) (uses-point? c id))
                                     (fold-corner c id p r)
                                     c))
                               cs)))
                        id))))))))

;;; --- sections from edges ----------------------------------------------------
;;;
;;; Edge lines and arcs are the benchwork. Every area they close off is a
;;; section: a section's corners, outline and its joints with others are only a
;;; record of what was found, rewritten after every edit. Found areas keep the
;;; names of the sections they share most edges with, so a section keeps its
;;; name, track and endplates as it is reshaped, split or merged. A section
;;; whose loop is broken stays, marked open, until it closes again; an edge that
;;; closes nothing off is open too. A module records that it works this way with
;;; (edges-make-sections #t) in its sketch; older ones are changed over on their
;;; first edit, their outlines turned into edge lines.

(define (edges-make-sections? m)
  (let ((sk (sketch-of m)))
    (and sk (pair? (keep (lambda (x) (and (pair? x) (eq? (car x) 'edges-make-sections)))
                         (cdr sk))))))

(define (pair-key a b) (if (< a b) (cons a b) (cons b a)))

(define (dedupe l)
  (let loop ((l l) (out '()))
    (cond ((null? l) (reverse out))
          ((member (car l) out) (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

;; Turns section outlines into edge lines, once.
(define (upgrade-edges m)
  ;; A part has no edges, so no sections are found from them.
  (if (or (not (sketch-of m)) (edges-make-sections? m) (eq? (car m) 'part))
      m
      (let* ((rings (keep pair? (map (lambda (s) (args s 'corners)) (module-sections m))))
             (pairs (dedupe (mapcat (lambda (r) (map (lambda (e) (pair-key (car e) (cadr e)))
                                                     (ring-edges r)))
                                    rings)))
             (arcs (sketch-arcs m))
             (arc-on (lambda (k) (keep (lambda (a) (equal? (pair-key (caddr a) (cadddr a)) k)) arcs)))
             (lines (sketch-lines m))
             (straight (keep (lambda (k) (null? (arc-on k))) pairs))
             (first-id (+ 1 (apply max 0 (map car lines))))
             (new-lines (let loop ((l straight) (id first-id))
                          (if (null? l)
                              '()
                              (cons (list id (car (car l)) (cdr (car l)) 'edge)
                                    (loop (cdr l) (+ id 1))))))
             (edge-arcs (mapcat arc-on pairs)))
        (rebuild-sketch
         (set-sketch-node
          m (append (sketch-of m) (list '(edges-make-sections #t))))
         (sketch-points m)
         (append lines new-lines)
         (map (lambda (a)
                (if (memq a edge-arcs)
                    (append (take-n a 4)
                            (keep (lambda (v) (not (memq v '(track edge)))) (list-tail a 4))
                            '(edge))
                    a))
              arcs)
         (sketch-constraints m)))))

;; Every edge, as (tag id a b centre); centre is #f for a line.
(define (edge-list m)
  (append (map (lambda (l) (list 'line (car l) (cadr l) (caddr l) #f))
               (keep edge-line? (sketch-lines m)))
          (map (lambda (a) (list 'arc (car a) (caddr a) (cadddr a) (cadr a)))
               (keep edge-arc? (sketch-arcs m)))))

(define (edge-centre e) (list-ref e 4))

;; Splits each edge where another edge ends partway along it, so that edges
;; meet only at their ends.
(define (split-edges m)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (cdr (point-ref points id))))
         (edges (edge-list m))
         (ends (dedupe (mapcat (lambda (e) (list (caddr e) (cadddr e))) edges)))
         (inside?
          (lambda (e n)
            (let ((a (xy (caddr e))) (b (xy (cadddr e))) (p (xy n)))
              (and (not (eqv? n (caddr e))) (not (eqv? n (cadddr e)))
                   (> (dist p a) near) (> (dist p b) near)
                   (if (edge-centre e)
                       (let ((c (xy (edge-centre e))))
                         (and (< (abs (- (dist c p) (dist c a))) near)
                              (< (circle-sweep c a p) (circle-sweep c a b))))
                       (< (segment-distance p a b) near))))))
         (hit (let loop ((l edges))
                (and (pair? l)
                     (let ((f (keep (lambda (n) (inside? (car l) n)) ends)))
                       (if (pair? f) (cons (car l) (car f)) (loop (cdr l))))))))
    (if hit
        (split-edges (split-edge-at m (car hit) (cdr hit)))
        m)))

;; What an edge, as edge-list gives it, is marked besides its points: edge, and
;; boundary if it is one.
(define (edge-marks m e)
  (if (eq? (car e) 'line)
      (cdddr (assv (cadr e) (sketch-lines m)))
      (cddddr (assv (cadr e) (sketch-arcs m)))))

(define (split-edge-at m e n)
  (let ((id (cadr e)) (a (caddr e)) (b (cadddr e)))
    (if (eq? (car e) 'line)
        (let ((lines (sketch-lines m)))
          (rebuild-sketch
           m (sketch-points m)
           (append (map (lambda (l) (if (eqv? (car l) id) (cons* id a n (edge-marks m e)) l)) lines)
                   (list (cons* (+ 1 (apply max 0 (map car lines))) n b (edge-marks m e))))
           (sketch-arcs m) (sketch-constraints m)))
        (let ((arcs (sketch-arcs m)) (c (edge-centre e)))
          (rebuild-sketch
           m (sketch-points m) (sketch-lines m)
           (append (map (lambda (x) (if (eqv? (car x) id) (cons id (cons* c a n (edge-marks m e))) x)) arcs)
                   (list (cons (next-arc-id arcs) (cons* c n b (edge-marks m e)))))
           (sketch-constraints m))))))

;; The angle, anticlockwise from east, at which edge e leaves point from. An
;; arc is taken a little way along, so that it sorts apart from a line it is
;; tangent to.
(define (edge-leaving e from xy)
  (let* ((a (caddr e)) (b (cadddr e))
         (p (xy from)))
    (if (not (edge-centre e))
        (let ((q (xy (if (eqv? from a) b a))))
          (atan (- (cadr q) (cadr p)) (- (car q) (car p))))
        (let* ((c (xy (edge-centre e)))
               (sweep (circle-sweep c (xy a) (xy b)))
               (t0 (+ (atan (- (cadr p) (cadr c)) (- (car p) (car c)))
                      (* 0.02 sweep (if (eqv? from a) 1.0 -1.0))))
               (r (dist c p))
               (q (list (+ (car c) (* r (cos t0))) (+ (cadr c) (* r (sin t0))))))
          (atan (- (cadr q) (cadr p)) (- (car q) (car p)))))))

;; Points along an edge from one end, that end included and the other not.
(define (edge-run e forward xy)
  (let ((a (caddr e)) (b (cadddr e)))
    (if (not (edge-centre e))
        (list (xy (if forward a b)))
        (let ((pts (cons (xy a) (arc-points (xy (edge-centre e)) (xy a) (xy b)))))
          (if forward pts (cons (xy b) (reverse (cdr pts))))))))

(define (signed-area pts)
  (let loop ((l pts) (sum 0.0))
    (if (null? l)
        (/ sum 2.0)
        (let ((p (car l)) (q (if (null? (cdr l)) (car pts) (cadr l))))
          (loop (cdr l) (+ sum (- (* (car p) (cadr q)) (* (car q) (cadr p)))))))))

;; The areas the edges close off, and the edges that close nothing off, as
;; (faces . open). A face is (ring keys), its corners anticlockwise and the
;; (tag . id) of each edge round it. Walking every edge both ways, turning as
;; sharply right as possible at each corner, goes round each area anticlockwise
;; and round the outside clockwise. An edge walked both ways in one round is a
;; spur or a bridge, bounding nothing; it is set aside and the rest walked again.
;; With outer, the clockwise rounds come too, as (faces open outers), each
;; (ring keys poly): the outside of each group of edges, which inside a
;; section is a hole in it.
(define (once-each edges xy)
  (let ((over? (lambda (e f)
                 (and (eq? (car e) (car f))
                      (if (edge-centre e)
                          (and (eqv? (caddr e) (caddr f)) (eqv? (cadddr e) (cadddr f))
                               (< (dist (xy (edge-centre e)) (xy (edge-centre f))) near))
                          (same-edge? (cddr e) (cddr f)))))))
    (let loop ((l edges) (out '()))
      (cond ((null? l) (reverse out))
            ((any? (lambda (e) (over? e (car l))) out) (loop (cdr l) out))
            (else (loop (cdr l) (cons (car l) out)))))))

(define (edge-faces m #!optional given outer)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (cdr (point-ref points id)))))
    ;; Of two edges drawn one over the other only the first goes round an area.
    (let again ((edges (once-each (or given (edge-list m)) xy)) (open '()))
      (let* ((v (list->vector edges))
             (n (vector-length v))
             (start (lambda (h) (let ((e (vector-ref v (car h)))) (if (cdr h) (caddr e) (cadddr e)))))
             (end (lambda (h) (let ((e (vector-ref v (car h)))) (if (cdr h) (cadddr e) (caddr e)))))
             (angle (lambda (h) (edge-leaving (vector-ref v (car h)) (start h) xy)))
             (halves (let loop ((i 0) (out '()))
                       (if (= i n) out (loop (+ i 1) (cons (cons i #t) (cons (cons i #f) out))))))
             (table (let loop ((l halves) (t '()))
                      (if (null? l)
                          t
                          (let* ((h (car l)) (p (start h)) (row (assv p t))
                                 (o (cons (angle h) h)))
                            (loop (cdr l)
                                  (if row
                                      (map (lambda (r) (if (eq? r row) (cons p (cons o (cdr r))) r)) t)
                                      (cons (list p o) t)))))))
             (next (lambda (h)
                     (let* ((back (cons (car h) (not (cdr h))))
                            (theta (angle back))
                            (outs (cdr (assv (end h) table)))
                            (below (keep (lambda (o) (< (car o) (- theta 1e-9))) outs))
                            (pool (if (pair? below) below outs)))
                       (cdr (foldl (lambda (best o) (if (> (car o) (car best)) o best))
                                   (car pool) (cdr pool))))))
             (seen (make-vector (* 2 n) #f))
             (slot (lambda (h) (+ (* 2 (car h)) (if (cdr h) 0 1))))
             (cycles (let loop ((l halves) (out '()))
                       (cond ((null? l) out)
                             ((vector-ref seen (slot (car l))) (loop (cdr l) out))
                             (else
                              (let walk ((h (car l)) (cyc '()) (k 0))
                                (if (or (vector-ref seen (slot h)) (> k (* 2 n)))
                                    (loop (cdr l) (cons (reverse cyc) out))
                                    (begin (vector-set! seen (slot h) #t)
                                           (walk (next h) (cons h cyc) (+ k 1)))))))))
             (bridges (dedupe (mapcat (lambda (cyc)
                                        (keep (lambda (i) (and (member (cons i #t) cyc)
                                                               (member (cons i #f) cyc)))
                                              (map car cyc)))
                                      cycles))))
        (if (pair? bridges)
            (again (let loop ((i 0) (l edges))
                     (cond ((null? l) '())
                           ((memv i bridges) (loop (+ i 1) (cdr l)))
                           (else (cons (car l) (loop (+ i 1) (cdr l))))))
                   (append open (map (lambda (i) (vector-ref v i)) bridges)))
            (let* ((rounds (map (lambda (cyc)
                                  (let ((poly (mapcat (lambda (h) (edge-run (vector-ref v (car h)) (cdr h) xy))
                                                      cyc)))
                                    (list (signed-area poly)
                                          (map start cyc)
                                          (map (lambda (h) (let ((e (vector-ref v (car h))))
                                                             (cons (car e) (cadr e))))
                                               cyc)
                                          poly)))
                                (reverse cycles)))
                   (faces ((if given (lambda (m faces) faces) drop-holes)
                           m (map cdr (keep (lambda (r) (> (car r) 1e-9)) rounds)))))
              (if outer
                  (list faces open (map cdr (keep (lambda (r) (< (car r) -1e-9)) rounds)))
                  (cons faces open))))))))

;; Faces as (ring keys holes): each clockwise round of edges, an outer
;; boundary, lying in a face is a hole in the smallest that holds it. Of the
;; faces within a hole, those holding no track go, being the hole itself.
;; Takes faces as (ring keys) and rounds as (ring keys poly). Each hole is
;; (ring keys).
(define (section-holes-found m sketch faces rounds)
  (let* ((poly (lambda (f)
                 (let ((ring (car f)))
                   (section-polygon sketch (list 'section (cons 'corners ring) (cons 'sides (face-sides f))
                                                 (cons 'outline (map (lambda (id) (cdr (point-ref (sketch-points m) id)))
                                                                     ring)))))))
         (polys (map poly faces))
         (area (lambda (p) (abs (signed-area p))))
         (near? (lambda (p q) (< (segment-distance-to-ring p q) 1e-6)))
         ;; The smallest face holding a round, sharing none of its edges.
         (home (lambda (r)
                 (let loop ((fs faces) (ps polys) (best #f) (best-area #f))
                   (if (null? fs)
                       best
                       (let ((f (car fs)) (p (car ps)))
                         (if (and (not (any? (lambda (k) (member k (cadr f))) (cadr r)))
                                  (point-in-polygon? (car (caddr r)) p)
                                  (or (not best-area) (< (area p) best-area)))
                             (loop (cdr fs) (cdr ps) f (area p))
                             (loop (cdr fs) (cdr ps) best best-area)))))))
         (holes (keep car (map (lambda (r) (cons (home r) r)) rounds)))
         (holes-of (lambda (f) (map cdr (keep (lambda (h) (eq? (car h) f)) holes))))
         ;; Inside a hole: every corner within it or on its edge.
         (within? (lambda (f p r)
                    (and (not (eq? f (car r)))
                         (every? (lambda (q) (or (point-in-polygon? q (cadddr r)) (near? q (cadddr r)))) p))))
         (track (track-sample-points m))
         (holds-track? (lambda (f p)
                         (let ((hs (map (lambda (h) (poly (cdr h))) (keep (lambda (h) (eq? (car h) f)) holes))))
                           (any? (lambda (q) (and (well-inside? q p)
                                                       (not (any? (lambda (h) (point-in-polygon? q h)) hs))))
                                      track))))
         (gone (let loop ((fs faces) (ps polys) (out '()))
                 (cond ((null? fs) out)
                       ((and (any? (lambda (h) (within? (car fs) (car ps) h)) holes)
                             (not (holds-track? (car fs) (car ps))))
                        (loop (cdr fs) (cdr ps) (cons (car fs) out)))
                       (else (loop (cdr fs) (cdr ps) out))))))
    (map (lambda (f)
           (let ((hs (holes-of f)))
             (list (car f) (append (cadr f) (mapcat cadr hs)) (map (lambda (h) (list (car h) (cadr h))) hs))))
         (keep (lambda (f) (not (memq f gone))) faces))))

;; The sides of a found area from each corner to the next, as (tag id). Its
;; keys go round it in order, any holes' after them.
(define (face-sides f)
  (map (lambda (k) (list (car k) (cdr k))) (take-n (cadr f) (length (car f)))))

(define (segment-distance-to-ring p ring)
  (let loop ((l ring) (best 1e30))
    (if (null? l)
        best
        (loop (cdr l) (min best (segment-distance p (car l) (if (null? (cdr l)) (car ring) (cadr l))))))))

;; A loop module's middle is closed off by the sections round it, but it is
;; no benchwork: an area with no track in it, every side of which another
;; area shares, is a hole, as on import. Not in a venue, where an area inside
;; another is an obstruction. Takes (ring keys poly) and gives (ring keys).
;; Points along the sketch's track, to tell whether an area holds any.
(define (track-sample-points m)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
         (mid (lambda (a b) (and a b (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0))))))
    (keep (lambda (p) p)
          (append
           (mapcat (lambda (l) (list (xy (cadr l)) (xy (caddr l)) (mid (xy (cadr l)) (xy (caddr l)))))
                   (keep track-line? (sketch-lines m)))
           (mapcat (lambda (a) (list (xy (caddr a)) (xy (cadddr a))))
                   (keep track-arc? (sketch-arcs m)))
           (mapcat (lambda (c) (list (xy (cadr c)) (xy (caddr c))))
                   (sketch-cornus m))))))

;; Inside a polygon and not on its boundary.
(define (well-inside? p poly)
  (and (point-in-polygon? p poly)
       (let loop ((l poly))
         (or (null? l)
             (and (> (segment-distance p (car l) (if (null? (cdr l)) (car poly) (cadr l)))
                     0.01)
                  (loop (cdr l)))))))

(define (drop-holes m faces)
  (let* ((track (track-sample-points m))
         (inside? well-inside?))
    (map (lambda (f) (list (car f) (cadr f)))
         (if (eq? (car m) 'venue)
             faces
             (keep (lambda (f)
                     (not (and (> (length faces) 1)
                               (every? (lambda (k)
                                             (any? (lambda (g) (and (not (eq? g f)) (member k (cadr g))))
                                                        faces))
                                           (cadr f))
                               (not (any? (lambda (p) (inside? p (caddr f))) track)))))
                   faces)))))

(define (ring-keys ring)
  (map (lambda (e) (pair-key (car e) (cadr e))) (ring-edges ring)))

(define (overlap a b) (length (keep (lambda (k) (member k b)) a)))

;; Things a section holds that are placed by where they are.
(define (held-items s)
  (keep (lambda (x) (and (pair? x) (list? x) (entry x 'id))) (cdr s)))

(define (set-sections m secs)
  (let loop ((l m) (done #f))
    (cond ((null? l) (if done '() secs))
          ((and (pair? (car l)) (eq? (caar l) 'section))
           (if done (loop (cdr l) #t) (append secs (loop (cdr l) #t))))
          (else (cons (car l) (loop (cdr l) done))))))

(define (sync-sections m)
  (if (not (edges-make-sections? m))
      m
      (let* ((m0 (split-edges m))
             (venue? (eq? (car m) 'venue))
             (found (edge-faces m0 #f #t))
             (sketch (sketch-of m0))
             ;; A loop of edges inside a module's section is a hole in it:
             ;; an empty area within goes, one holding track stays as a
             ;; piece set into the hole. A venue keeps such areas, as
             ;; obstructions. Each face is then (ring keys holes), its keys
             ;; taking in its holes' edges, so joints are found along them.
             (faces (if venue?
                        (map (lambda (f) (list (car f) (cadr f) '())) (car found))
                        (section-holes-found m0 sketch (car found) (caddr found))))
             (olds (module-sections m0))
             (old-keys (map (lambda (s) (if (pair? (args s 'corners)) (ring-keys (args s 'corners)) '()))
                            olds))
             (face-keys (map (lambda (f) (ring-keys (car f))) faces))
             (nf (length faces)) (no (length olds))
             ;; Each found area takes the name of the old section it shares most
             ;; edges with, best matches first.
             (pairs (sort (let fl ((fi 0) (fk face-keys) (out '()))
                            (if (null? fk)
                                (reverse out)
                                (fl (+ fi 1) (cdr fk)
                                    (let ol ((oi 0) (ok old-keys) (out out))
                                      (if (null? ok)
                                          out
                                          (ol (+ oi 1) (cdr ok)
                                              (let ((n (overlap (car fk) (car ok))))
                                                (if (> n 0) (cons (list n fi oi) out) out))))))))
                          ;; Ties go to the earlier section, so a merge keeps the first name.
                          (lambda (x y) (or (> (car x) (car y))
                                            (and (= (car x) (car y)) (< (caddr x) (caddr y)))))))
             (face-old (make-vector nf #f))
             (old-face (make-vector no #f))
             (_ (for-each (lambda (p)
                            (let ((fi (cadr p)) (oi (caddr p)))
                              (unless (or (vector-ref face-old fi) (vector-ref old-face oi))
                                (vector-set! face-old fi oi)
                                (vector-set! old-face oi fi))))
                          pairs))
             ;; A section with no edges yet, as a new module's "main", is
             ;; the first area drawn, which takes its name and its things.
             (_ (let loop ((fi 0))
                  (when (< fi nf)
                    (unless (vector-ref face-old fi)
                      (let find ((oi 0))
                        (when (< oi no)
                          (if (and (not (vector-ref old-face oi))
                                   (null? (args (list-ref olds oi) 'corners)))
                              (begin (vector-set! face-old fi oi) (vector-set! old-face oi fi))
                              (find (+ oi 1))))))
                    (loop (+ fi 1)))))
             (pairs-joined (map (lambda (e) (pair-key (caddr e) (cadddr e))) (edge-list m0)))
             (doubled-side? (lambda (ring)
                              (pair? (keep (lambda (k) (> (length (keep (lambda (j) (equal? j k)) pairs-joined)) 1))
                                           (ring-keys ring)))))
             (used (map (lambda (s) (value s 'name)) olds))
             (names (let loop ((fi 0) (used used) (out '()))
                      (if (= fi nf)
                          (reverse out)
                          (let ((oi (vector-ref face-old fi)))
                            (if oi
                                (loop (+ fi 1) used (cons (value (list-ref olds oi) 'name) out))
                                (let ((nm (fresh-section-name used (if (eq? (car m) 'venue) "Area " "section-"))))
                                  (loop (+ fi 1) (cons nm used) (cons nm out))))))))
             (polygon (lambda (fi)
                        (let* ((f (list-ref faces fi)) (ring (car f)))
                          (section-polygon sketch
                                           (list 'section (cons 'corners ring) (cons 'sides (face-sides f))
                                                 (cons 'outline (map (lambda (id) (cdr (point-ref (sketch-points m0) id)))
                                                                     ring)))))))
             ;; An old section no area matched hands its things to the area
             ;; that took most of its edges, as when two merge.
             (heir (lambda (oi)
                     (let ((best (keep (lambda (p) (= (caddr p) oi)) pairs)))
                       (and (pair? best) (cadr (car best))))))
             (moves '())                 ; ((item . face) ...)
             (_ (for-each
                 (lambda (oi)
                   (let ((s (list-ref olds oi)) (fi (vector-ref old-face oi)))
                     (if fi
                         ;; Split: what lies in another area newly cut from it goes there.
                         (let ((others (dedupe (map cadr (keep (lambda (p) (and (= (caddr p) oi)
                                                                                (not (= (cadr p) fi))
                                                                                (not (vector-ref face-old (cadr p)))))
                                                               pairs)))))
                           (when (pair? others)
                             (for-each (lambda (x)
                                         (let ((home (keep (lambda (g) (point-in-polygon? (item-anchor x) (polygon g)))
                                                           others)))
                                           (when (pair? home) (set! moves (cons (cons x (car home)) moves)))))
                                       (held-items s))))
                         (let ((h (heir oi)))
                           (when h
                             (for-each (lambda (x) (set! moves (cons (cons x h) moves)))
                                       (held-items s)))))))
                 (let loop ((i 0)) (if (= i no) '() (cons i (loop (+ i 1)))))))
             (moved? (lambda (x) (assq x moves)))
             (arriving (lambda (fi) (map car (keep (lambda (mv) (= (cdr mv) fi)) moves))))
             (face-section
              (lambda (fi)
                (let* ((oi (vector-ref face-old fi))
                       (face (list-ref faces fi))
                       (found (list (car face) (face-sides face)))
                       (turned (if oi (align-ring found (list-ref olds oi) (sketch-points m0)) found))
                       (ring (car turned))
                       ;; Which line or arc each side is, only where the
                       ;; corners alone could mean another.
                       (sides (lambda (ring sides)
                                (if (doubled-side? ring) (list (cons 'sides sides)) '())))
                       (base (if oi
                                 (remove-entries (remove-entries (remove-entries (list-ref olds oi) 'open) 'hole)
                                                 'sides)
                                 (list 'section (list 'name (list-ref names fi)))))
                       (kept (keep (lambda (x) (not (and (pair? x) (moved? x)))) base))
                       (outline (lambda (ring) (map (lambda (id) (cdr (point-ref (sketch-points m0) id))) ring))))
                  (append (apply set-entry (apply set-entry kept 'corners ring) 'outline (outline ring))
                          (sides ring (cadr turned))
                          (map (lambda (h) (append (list 'hole (cons 'corners (car h)) (cons 'outline (outline (car h))))
                                                   (sides (car h) (face-sides h))))
                               (caddr face))
                          (arriving fi)))))
             ;; Old sections no area took: gone if merged or empty, else open.
             (left (let loop ((oi 0) (out '()))
                     (if (= oi no)
                         (reverse out)
                         (let ((s (list-ref olds oi)))
                           (loop (+ oi 1)
                                 (if (or (vector-ref old-face oi) (heir oi)
                                         (and (null? (held-items s))
                                              (null? (keep (lambda (e) (equal? (value e 'section) (value s 'name)))
                                                           (module-endplates m0)))
                                              (> nf 0)))
                                     out
                                     (cons (if (entry s 'open) s (append s (list '(open #t)))) out)))))))
             (secs (append
                    ;; Areas in the order of the sections they continue, new ones after.
                    (let loop ((oi 0))
                      (cond ((= oi no) '())
                            ((vector-ref old-face oi) (cons (face-section (vector-ref old-face oi)) (loop (+ oi 1))))
                            ((assoc (value (list-ref olds oi) 'name) (map (lambda (s) (cons (value s 'name) s)) left))
                             => (lambda (p) (cons (cdr p) (loop (+ oi 1)))))
                            (else (loop (+ oi 1)))))
                    (let loop ((fi 0))
                      (cond ((= fi nf) '())
                            ((vector-ref face-old fi) (loop (+ fi 1)))
                            (else (cons (face-section fi) (loop (+ fi 1))))))))
             (name-of-old (lambda (nm)
                            (let loop ((oi 0))
                              (cond ((= oi no) nm)
                                    ((equal? (value (list-ref olds oi) 'name) nm)
                                     (let ((fi (or (vector-ref old-face oi) (heir oi))))
                                       (if fi (list-ref names fi) nm)))
                                    (else (loop (+ oi 1)))))))
             ;; Joints: the edges with an area on both sides, one joint for
             ;; each pair of sections, running along all they share.
             (order (map (lambda (s) (value s 'name)) secs))
             (in-order (lambda (two)
                         (if (> (length (member (car two) order)) (length (member (cadr two) order)))
                             two
                             (reverse two))))
             (shared (keep (lambda (x) x)
                           (map (lambda (e)
                                  (let* ((k (cons (car e) (cadr e)))
                                         (in (let loop ((fi 0) (l faces))
                                               (cond ((null? l) '())
                                                     ((member k (cadr (car l))) (cons fi (loop (+ fi 1) (cdr l))))
                                                     (else (loop (+ fi 1) (cdr l)))))))
                                    (and (= (length in) 2)
                                         (list (car in) (cadr in) (caddr e) (cadddr e)))))
                                (edge-list m0))))
             (joints (mapcat
                      (lambda (fp)
                        (let ((runs (map cddr (keep (lambda (x) (and (= (car x) (car fp)) (= (cadr x) (cdr fp))))
                                                    shared))))
                          (map (lambda (chain)
                                 (let ((two (in-order (list (list-ref names (car fp))
                                                            (list-ref names (cdr fp))))))
                                   (append
                                    (list 'joint (cons 'sections two) (cons 'corners chain))
                                    ;; A joint stays separable while it joins the same sections.
                                    (if (joint-separable? m0 two) '((separable #t)) '()))))
                               (chain-runs runs))))
                      (dedupe (map (lambda (x) (cons (car x) (cadr x))) shared))))
             (m1 (set-sections m0 secs))
             (m2 (append (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'joint)))) m1)
                         joints)))
        ;; Endplates follow their sections, and stand on whichever they touch.
        (replace-entries
         m2 'endplate
         (lambda (e)
           (let* ((pos (args e 'pos))
                  (on (and (pair? pos)
                           (let loop ((fi 0))
                             (and (< fi nf)
                                  (let ((poly (polygon fi)))
                                    (if (< (edge-gap pos poly) near)
                                        (list-ref names fi)
                                        (loop (+ fi 1)))))))))
             (set-entry e 'section (or on (name-of-old (value e 'section))))))))))

;; A found ring, which runs anticlockwise, turned to run the way the section's
;; old ring did and to start at the same corner, so that corners and edges keep
;; their places. Takes and gives (ring sides), the sides turned with it.
(define (align-ring found old points)
  (let* ((ring (car found)) (sides (cadr found))
         (was (args old 'corners))
         (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
         (old-pts (keep (lambda (p) p) (map xy was)))
         (back? (and (>= (length old-pts) 3) (< (signed-area old-pts) 0.0)))
         (r (if back? (cons (car ring) (reverse (cdr ring))) ring))
         (rs (if back? (reverse sides) sides))
         (start (let loop ((l was)) (cond ((null? l) #f) ((memv (car l) r) (car l)) (else (loop (cdr l)))))))
    (if start
        (let* ((k (- (length r) (length (memv start r))))
               (from-k (lambda (l) (append (list-tail l k) (take-n l k)))))
          (list (from-k r) (from-k rs)))
        (list r rs))))

;; Joins edges, each (a b), into chains of points where they meet end to end.
(define (chain-runs runs)
  (if (null? runs)
      '()
      (let* ((ends (mapcat (lambda (r) r) runs))
             (once (keep (lambda (p) (= 1 (length (keep (lambda (q) (eqv? p q)) ends)))) ends))
             (start (if (pair? once) (car once) (car (car runs)))))
        (let walk ((at start) (chain (list start)) (left runs))
          (let ((r (keep (lambda (r) (memv at r)) left)))
            (if (null? r)
                (cons (reverse chain) (chain-runs left))
                (let* ((e (car r)) (to (if (eqv? (car e) at) (cadr e) (car e))))
                  (walk to (cons to chain) (keep (lambda (x) (not (eq? x e))) left)))))))))

;; A venue's areas are rooms and obstructions, so they are not called sections.
(define (fresh-section-name used #!optional (prefix "section-"))
  (let loop ((i 1))
    (let ((n (sprintf "~a~a" prefix i)))
      (if (member n used) (loop (+ i 1)) n))))

;; Edges that cross partway along both, where no corner joins them, as
;; ((tag . id) (tag . id) (x y)). Such a crossing cuts off no area.
(define (crossing-edges m)
  (if (not (edges-make-sections? m))
      '()
      (let* ((points (sketch-points m))
             (xy (lambda (id) (cdr (point-ref points id))))
             (poly (lambda (e) (append (edge-run e #t xy) (list (xy (cadddr e))))))
             (edges (map (lambda (e) (list e (poly e))) (edge-list m)))
             (ends (lambda (e) (list (xy (caddr e)) (xy (cadddr e))))))
        (let outer ((l edges) (out '()))
          (if (null? l)
              (reverse out)
              (outer (cdr l)
                     (append
                      (mapcat
                       (lambda (o)
                         (let* ((e1 (car (car l))) (e2 (car o))
                                (corners (append (ends e1) (ends e2)))
                                (hits (keep (lambda (q) (not (pair? (keep (lambda (c) (< (dist q c) near)) corners))))
                                            (let segs ((a (cadr (car l))) (acc '()))
                                              (if (null? (cdr a))
                                                  acc
                                                  (segs (cdr a) (append (segment-hits (car a) (cadr a) (cadr o)) acc)))))))
                           (if (pair? hits)
                               (list (list (cons (car e1) (cadr e1)) (cons (car e2) (cadr e2)) (car hits)))
                               '())))
                       (cdr l))
                      out)))))))

;; Edges that bound no section, as (tag . id).
(define (open-edges m)
  (if (edges-make-sections? m)
      (map (lambda (e) (cons (car e) (cadr e))) (cdr (edge-faces m)))
      '()))

;;; --- construction lines and snapping -----------------------------------------
;;;
;;; A snap is what the drawing offers near the cursor. It is more than a position:
;;; it carries the constraints that keep the relationship once the point is
;;; dropped. Their point lists use the symbol self for the point being placed.

;; Points that lines and arcs stand on, which outlive any section corner there.
(define (drawn-point-ids m)
  (append (mapcat line-ids (sketch-lines m)) (mapcat arc-ids (sketch-arcs m))
          (mapcat cdr (sketch-cornus m)) (object-point-ids m) (mapcat circle-ids (sketch-circles m))))

(define (ring-point-ids m)
  (mapcat (lambda (s) (args s 'corners)) (module-sections m)))

;; Every straight thing to snap to, as (a b), without repeats.
(define (sketch-edges m)
  (let loop ((l (append (keep (lambda (e) (not (curved-edge m (car e) (cadr e))))
                              (mapcat (lambda (s) (ring-edges (args s 'corners)))
                                      (keep (lambda (s) (pair? (args s 'corners)))
                                            (module-sections m))))
                        (map line-ids (sketch-lines m))))
             (out '()))
    (cond ((null? l) (reverse out))
          ((pair? (keep (lambda (e) (same-edge? e (car l))) out)) (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

;; The points joined to id by an edge.
(define (point-neighbours m id)
  (mapcat (lambda (e)
            (cond ((eqv? (car e) id) (list (cadr e)))
                  ((eqv? (cadr e) id) (list (car e)))
                  (else '())))
          (sketch-edges m)))

(define (make-snap kind x y specs target) (list kind x y specs target))
(define (snap-kind s) (car s))
(define (snap-x s) (cadr s))
(define (snap-y s) (caddr s))
(define (snap-specs s) (cadddr s))
(define (snap-target s) (list-ref s 4))

;; Nearest point of segment ab to p, or #f if the square drop falls outside it.
(define (foot-on-segment p a b)
  (let* ((dx (- (car b) (car a))) (dy (- (cadr b) (cadr a)))
         (l (+ (* dx dx) (* dy dy))))
    (and (> l 0.0)
         (let ((u (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) l)))
           (and (<= 0.0 u 1.0)
                (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy))))))))

(define (segment-crossing a b c d)
  (let* ((rx (- (car b) (car a))) (ry (- (cadr b) (cadr a)))
         (sx (- (car d) (car c))) (sy (- (cadr d) (cadr c)))
         (den (- (* rx sy) (* ry sx))))
    (and (> (abs den) 1e-9)
         (let* ((qx (- (car c) (car a))) (qy (- (cadr c) (cadr a)))
                (t (/ (- (* qx sy) (* qy sx)) den))
                (u (/ (- (* qx ry) (* qy rx)) den)))
           (and (<= 0.0 t 1.0) (<= 0.0 u 1.0)
                (list (+ (car a) (* t rx)) (+ (cadr a) (* t ry))))))))

;; Where the ray from c through p meets the circle around c through a.
(define (on-circle c a p)
  (let ((r (dist c a)) (d (dist c p)))
    (list (+ (car c) (* r (/ (- (car p) (car c)) d)))
          (+ (cadr c) (* r (/ (- (cadr p) (cadr c)) d))))))

(define (line-circle a b c r)
  (let* ((dx (- (car b) (car a))) (dy (- (cadr b) (cadr a)))
         (fx (- (car a) (car c))) (fy (- (cadr a) (cadr c)))
         (qa (+ (* dx dx) (* dy dy)))
         (qb (* 2.0 (+ (* fx dx) (* fy dy))))
         (qc (- (+ (* fx fx) (* fy fy)) (* r r)))
         (disc (- (* qb qb) (* 4.0 qa qc))))
    (if (or (<= qa 0.0) (< disc 0.0))
        '()
        (map (lambda (s)
               (let ((u (/ (+ (- qb) (* s (sqrt disc))) (* 2.0 qa))))
                 (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy)))))
             '(1.0 -1.0)))))

(define (circle-circle c0 r0 c1 r1)
  (let ((d (dist c0 c1)))
    (if (or (< d 1e-9) (> d (+ r0 r1)) (< d (abs (- r0 r1))))
        '()
        (let* ((u (/ (+ (- (* r0 r0) (* r1 r1)) (* d d)) (* 2.0 d)))
               (h (sqrt (max 0.0 (- (* r0 r0) (* u u)))))
               (ex (/ (- (car c1) (car c0)) d))
               (ey (/ (- (cadr c1) (cadr c0)) d))
               (mx (+ (car c0) (* u ex))) (my (+ (cadr c0) (* u ey))))
          (map (lambda (s)
                 (list (+ mx (* s h (- ey))) (+ my (* s h ex))))
               '(1.0 -1.0))))))

;; The nearest of these candidates within tol of p. A candidate is a snap.
(define (nearest p tol candidates)
  (let loop ((l candidates) (best #f) (size tol))
    (if (null? l)
        best
        (let ((d (dist p (list (snap-x (car l)) (snap-y (car l))))))
          (if (<= d size)
              (loop (cdr l) (car l) d)
              (loop (cdr l) best size))))))

(define (pairs-of l)
  (if (null? l)
      '()
      (append (map (lambda (x) (list (car l) x)) (cdr l)) (pairs-of (cdr l)))))

;; The best snap near (x y), or #f. self is the point being placed, or #f for one
;; that does not exist yet. anchors are (id x y) for the points it will join to.
;; Kinds are tried in order, so that a corner beats the edge running through it.
(define (find-snap m x y tol self anchors)
  (and
   (> tol 0.0)
   (let* ((p (list x y))
          (points (sketch-points m))
          (xy (lambda (id) (cdr (point-ref points id))))
          (own-arcs (if self
                        (keep (lambda (a) (memv self (arc-ids a))) (sketch-arcs m))
                        '()))
          (avoid (if self
                     (cons self (append (point-neighbours m self)
                                        (mapcat arc-ids own-arcs)))
                     '()))
          (arcs (keep (lambda (a) (not (memq a own-arcs))) (sketch-arcs m)))
          ;; Circles snap as arcs all the way round: (circle centre point point).
          (circs (map (lambda (c) (list 'circle (cadr c) (caddr c) (caddr c)))
                      (keep (lambda (c) (not (and self (or (eqv? (cadr c) self) (eqv? (caddr c) self)))))
                            (sketch-circles m))))
          (round (append arcs circs))
          (arc-on? (lambda (a q)
                     (or (eq? (car a) 'circle)
                         (let ((c (xy (cadr a))) (s (xy (caddr a))) (e (xy (cadddr a))))
                           (<= (circle-sweep c s q) (circle-sweep c s e))))))
          (circle-of (lambda (a) (list (xy (cadr a)) (dist (xy (cadr a)) (xy (caddr a))))))
          ;; Landing on a neighbour would collapse the edge between them, whatever
          ;; the snap is called. Anchors are neighbours to be. Where the point
          ;; itself stands now is no neighbour, though an arc centre's own arc
          ;; names it again.
          (keep-off (append (map (lambda (id) (xy id))
                                 (keep (lambda (id) (not (eqv? id self))) avoid))
                            (map cdr anchors)))
          (clear? (lambda (c)
                    (not (pair? (keep (lambda (q)
                                        (< (dist q (list (snap-x c) (snap-y c)))
                                           near))
                                      keep-off)))))
          (edges (keep (lambda (e)
                         (not (or (memv self e)
                                  (equal? (xy (car e)) (xy (cadr e))))))
                       (sketch-edges m)))
          (hidden (object-hidden-ids m))
          (corner-snaps
           (mapcat (lambda (q)
                     (if (or (memv (car q) avoid) (memv (car q) hidden))
                         '()
                         (list (make-snap 'point (cadr q) (caddr q)
                                          (list (list 'coincident 'self (car q)))
                                          (car q)))))
                   points))
          ;; What crosses within reach passes within reach, so only that is
          ;; tried in pairs.
          (near-edges (keep (lambda (e)
                              (<= (segment-distance p (xy (car e)) (xy (cadr e))) (+ tol 1e-6)))
                            edges))
          (near-round (keep (lambda (a)
                              (let ((c (circle-of a)))
                                (<= (abs (- (dist p (car c)) (cadr c))) (+ tol 1e-6))))
                            round))
          (crossing-snaps
           (mapcat (lambda (pair)
                     (let* ((e (car pair)) (f (cadr pair))
                            (c (and (not (memv (car e) f)) (not (memv (cadr e) f))
                                    (segment-crossing (xy (car e)) (xy (cadr e))
                                                      (xy (car f)) (xy (cadr f))))))
                       (if c
                           (list (make-snap 'intersection (car c) (cadr c)
                                            (list (cons* 'on-line 'self e)
                                                  (cons* 'on-line 'self f))
                                            #f))
                           '())))
                   (pairs-of near-edges)))
          (arc-crossings
           (append
            (mapcat
             (lambda (a)
               (mapcat
                (lambda (e)
                  (let ((c (circle-of a)) (s (xy (car e))) (t (xy (cadr e))))
                    (mapcat
                     (lambda (q)
                       (if (and (arc-on? a q) (foot-on-segment q s t)
                                (not (memv (caddr a) e)) (not (memv (cadddr a) e)))
                           (list (make-snap 'intersection (car q) (cadr q)
                                            (list (cons* 'on-line 'self e)
                                                  (list 'on-arc 'self (cadr a) (caddr a)))
                                            #f))
                           '()))
                     (line-circle s t (car c) (cadr c)))))
                near-edges))
             near-round)
            (mapcat
             (lambda (pair)
               (let* ((a (car pair)) (b (cadr pair))
                      (ca (circle-of a)) (cb (circle-of b)))
                 (mapcat
                  (lambda (q)
                    (if (and (arc-on? a q) (arc-on? b q)
                             (> (min (dist q (xy (caddr a))) (dist q (xy (cadddr a)))
                                     (dist q (xy (caddr b))) (dist q (xy (cadddr b))))
                                near))
                        (list (make-snap 'intersection (car q) (cadr q)
                                         (list (list 'on-arc 'self (cadr a) (caddr a))
                                               (list 'on-arc 'self (cadr b) (caddr b)))
                                         #f))
                        '()))
                  (circle-circle (car ca) (cadr ca) (car cb) (cadr cb)))))
             (pairs-of near-round))))
          (arc-snaps
           (mapcat (lambda (a)
                     (let* ((c (xy (cadr a))) (s (xy (caddr a))))
                       (if (< (dist p c) near)
                           '()
                           (let ((q (on-circle c s p)))
                             (if (arc-on? a q)
                                 (list (make-snap 'on-arc (car q) (cadr q)
                                                  (list (list 'on-arc 'self (cadr a) (caddr a)))
                                                  #f))
                                 '())))))
                   round))
          (middle-snaps
           (map (lambda (e)
                  (let ((a (xy (car e))) (b (xy (cadr e))))
                    (make-snap 'midpoint
                               (/ (+ (car a) (car b)) 2.0)
                               (/ (+ (cadr a) (cadr b)) 2.0)
                               (list (cons* 'midpoint 'self e))
                               #f)))
                edges))
          (foot-snaps
           (mapcat
            (lambda (anchor)
              (mapcat
               (lambda (e)
                 (let ((f (and (not (memv (car anchor) e))
                               (foot-on-segment (cdr anchor) (xy (car e))
                                                (xy (cadr e))))))
                   (if (and f (> (dist f (cdr anchor)) 1e-6))
                       (list (make-snap
                              'perpendicular (car f) (cadr f)
                              (list (cons* 'on-line 'self e)
                                    (append (list 'perpendicular (car anchor) 'self)
                                            e))
                              #f))
                       '())))
               edges))
            anchors))
          (edge-snaps
           (mapcat (lambda (e)
                     (let ((f (foot-on-segment p (xy (car e)) (xy (cadr e)))))
                       (if f
                           (list (make-snap 'on-line (car f) (cadr f)
                                            (list (cons* 'on-line 'self e)) #f))
                           '())))
                   edges))
          (square-snaps
           (mapcat (lambda (anchor)
                     (list (make-snap 'horizontal x (caddr anchor)
                                      (list (list 'horizontal (car anchor) 'self)) #f)
                           (make-snap 'vertical (cadr anchor) y
                                      (list (list 'vertical (car anchor) 'self)) #f)))
                   anchors)))
     (let try ((sets (list corner-snaps (append crossing-snaps arc-crossings)
                           middle-snaps foot-snaps
                           (append edge-snaps arc-snaps) square-snaps)))
       (and (pair? sets)
            (or (nearest p tol (keep clear? (car sets)))
                (try (cdr sets))))))))

;; The last of these is a list, the others go in front of it.
(define (cons* a . more) (if (null? more) a (cons a (apply cons* more))))

(define (has-rule? m kind ids)
  (pair? (keep (lambda (c)
                 (and (eq? (constraint-kind c) kind)
                      (equal? (constraint-points c) ids)))
               (keep known-constraint? (sketch-constraints m)))))

;; Adds a snap's constraints to point id. One the sketch will not take is left
;; out, because the move itself is still wanted. One that already holds, as
;; when points are already tied through others, is no refusal. Returns
;; (module . refused kinds).
(define (apply-snap m id snap)
  (let loop ((l (if snap (snap-specs snap) '())) (m m) (refused '()))
    (if (null? l)
        (cons m (reverse refused))
        (let* ((spec (car l))
               (ids (map (lambda (x) (if (eq? x 'self) id x)) (cdr spec)))
               (next (if (has-rule? m (car spec) ids)
                         m
                         (handle-exceptions e
                           (cond ((not (rj-error? e)) (abort e))
                                 ((already-holds? (rj-error-message e)) m)
                                 (else #f))
                           (add-constraint m (car spec) ids)))))
          (if next
              (loop (cdr l) next refused)
              (loop (cdr l) m (cons (car spec) refused)))))))

(define (already-holds? message)
  (and (string? message)
       (or (substring-index "already follows from" message)
           (substring-index "adds nothing new" message))
       #t))

(define (anchors-of m id)
  (let ((points (sketch-points m)))
    (map (lambda (n) (point-ref points n)) (point-neighbours m id))))

;; Drags point id to (x y), taking any snap within tol. Returns
;; (module snap refused-kinds).
(define (move-point-snapped m id x y tol)
  (let* ((m1 (ensure-sketch m))
         (snap (find-snap m1 x y tol id (anchors-of m1 id)))
         (m2 (move-sketch-point m1 id
                                (if snap (snap-x snap) x)
                                (if snap (snap-y snap) y)))
         (r (apply-snap m2 id snap)))
    (list (car r) snap (cdr r))))

;; Places one end of a new line. Returns (module . point id): landing on an
;; existing point shares it, as section corners are shared.
(define (place-line-end m x y tol anchors)
  (let ((snap (find-snap m x y tol #f anchors)))
    (if (and snap (snap-target snap))
        (cons m (snap-target snap))
        (let* ((points (sketch-points m))
               (id (new-point-id points))
               (m1 (replace-sketch m
                                   (append points
                                           (list (list id
                                                       (if snap (snap-x snap) x)
                                                       (if snap (snap-y snap) y))))
                                   (sketch-constraints m))))
          (cons (car (apply-snap m1 id snap)) id)))))

;;; Turnouts. Track started partway along a track straight or curve splits it
;;; there, and leaves tangentially: three ends meeting tangentially at a point
;;; are a turnout, with its points at that point. Nothing records the turnout;
;;; it is found from the track each time, so it follows every change.

;; Where a new track starts: an existing point it snaps to, or a point partway
;; along a track straight or curve within tol, which is split there, or else a
;; new point as for any line. Returns (m . point-id).
;; Track ending partway along a track straight or curve splits it there too,
;; and so makes a turnout, whichever way it was drawn.
;; A straight ending partway along a straight at an angle is refused: it
;; cannot leave it as a turnout. One running in line with it lies along it,
;; as before, and is noted as stacked.
(define (place-track-start m x y tol #!optional (anchors '()) straight)
  (let* ((snap (find-snap m x y tol #f anchors))
         (hit (and (not (and snap (snap-target snap)))
                   (track-near m (if snap (list (snap-x snap) (snap-y snap)) (list x y))
                               (max tol 1e-9)))))
    (cond ((and hit straight (eq? (piece-kind (car hit)) 'straight))
           (let* ((xy (lambda (i) (cdr (point-ref (sketch-points m) i))))
                  (a (xy (piece-a (car hit)))) (b (xy (piece-b (car hit))))
                  (from (cdar anchors)))
             (if (< (segment-distance from (list (- (* 2 (car a)) (car b)) (- (* 2 (cadr a)) (cadr b)))
                                      (list (- (* 2 (car b)) (car a)) (- (* 2 (cadr b)) (cadr a))))
                    near)
                 (place-line-end m x y tol anchors)
                 (rj-error "A straight can't end partway along a straight; draw a curve or easement for a turnout"))))
          (hit (split-piece m (car hit) (cadr hit)))
          ((and (not (and snap (snap-target snap)))
                (on-cornu? m (if snap (list (snap-x snap) (snap-y snap)) (list x y))
                           (max tol 1e-9)))
           ;; Turnouts are built from straights and arcs, as hand-laid ones are.
           (rj-error "Turnouts leave straights and arcs; put a short straight or arc here"))
          (else (place-line-end m x y tol anchors)))))

;; Whether p is within tol of a Cornu curve of the sketch, away from its ends.
(define (on-cornu? m p tol)
  (let* ((points (sketch-points m))
         (xy (lambda (i) (cdr (point-ref points i))))
         (pieces (keep (lambda (q) (eq? (piece-kind q) 'cornu)) (track-pieces m))))
    (any? (lambda (q)
            (and (> (dist p (xy (piece-a q))) near)
                 (> (dist p (xy (piece-b q))) near)
                 (any? (lambda (x)
                         (let ((s (args x 'sketch)))
                           (and (>= (length s) 2) (equal? (take-n s 2) (piece-key q))
                                (let loop ((l (item-geometry-points x)))
                                  (and (pair? l) (pair? (cdr l))
                                       (or (<= (segment-distance p (car l) (cadr l)) tol)
                                           (loop (cdr l))))))))
                       (all-track m))))
          pieces)))

;; (piece foot) for the track straight or curve passing within tol of p, away
;; from its ends, or #f.
(define (track-near m p tol)
  (let* ((points (sketch-points m))
         (xy (lambda (i) (cdr (point-ref points i)))))
    (let loop ((l (track-pieces m)) (best #f) (bd tol))
      (if (null? l)
          best
          (let* ((q (car l)) (a (xy (piece-a q))) (b (xy (piece-b q)))
                 (foot (case (if (stub? q) 'stub (piece-kind q))
                         ((straight) (foot-on-segment p a b))
                         ((curve)
                          (let* ((c (xy (piece-centre q))))
                            (and (> (dist c p) 0.0)
                                 (let ((f (on-circle c a p)))
                                   (and (< (circle-sweep c a f) (circle-sweep c a b)) f)))))
                         (else #f)))
                 (d (and foot (dist foot p))))
            (if (and d (<= d bd) (> (dist foot a) near) (> (dist foot b) near))
                (loop (cdr l) (list q foot) d)
                (loop (cdr l) best bd)))))))

;; The constraints with each grade set on the piece from a to b carried onto
;; its two halves, a to p and p to b: the same value, driving or driven as it
;; was, rising the same way.
(define (split-grades cs a b p)
  (let loop ((l cs) (out '()) (next (next-constraint-id cs)))
    (if (null? l)
        (reverse out)
        (let ((c (car l)))
          (if (and (known-constraint? c) (eq? (constraint-kind c) 'grade)
                   (let ((ps (constraint-points c)))
                     (or (equal? ps (list a b)) (equal? ps (list b a)))))
              (let* ((from (car (constraint-points c))) (to (cadr (constraint-points c)))
                     (rest (cddr (cdddr c)))          ; value, and driven if so
                     (half (lambda (id u v) (append (list 'constraint id 'grade u v) rest))))
                (loop (cdr l)
                      (cons (half next p to) (cons (half (constraint-id c) from p) out))
                      (+ next 1)))
              (loop (cdr l) (cons c out) next))))))

;; Splits a track straight or curve at foot into two pieces sharing a new
;; point, held in line. Returns (m . point-id).
(define (split-piece m q foot)
  (let* ((points (sketch-points m))
         (pid (new-point-id points))
         (pts (append points (list (cons pid (map tidy-coordinate foot)))))
         (a (piece-a q)) (b (piece-b q)) (id (caddr q)))
    (case (piece-kind q)
      ((straight)
       (let* ((lines (sketch-lines m))
              (nid (+ 1 (apply max 0 (map car lines))))
              (lines2 (append (map (lambda (l) (if (eqv? (car l) id) (list id a pid 'track) l))
                                   lines)
                              (list (list nid pid b 'track))))
              (cs (split-grades (sketch-constraints m) a b pid))
              (m1 (rebuild-sketch m pts lines2 (sketch-arcs m) cs)))
         (cons (sync-outlines (add-constraint m1 'parallel (list a pid pid b))) pid)))
      (else
       ;; Both halves keep the centre, and so the radius.
       (let* ((arcs (sketch-arcs m))
              (nid (next-arc-id arcs))
              (c (piece-centre q))
              (arcs2 (append (map (lambda (x) (if (eqv? (car x) id) (list id c a pid 'track) x))
                                  arcs)
                             (list (list nid c pid b 'track)))))
         (cons (sync-outlines (rebuild-sketch m pts (sketch-lines m) arcs2
                                              (split-grades (sketch-constraints m) a b pid)))
               pid))))))

;; start and end are (x y tol). Track that starts from the end of a track carries
;; straight on from it, and joins any track it meets tangentially. kind is
;; construction, track or edge; #t and #f are track and construction.
(define (add-line m start end #!optional kind)
  (let* ((kind (cond ((eq? kind #t) 'track) ((not kind) 'construction) (else kind)))
         (marks (kind-marks kind))
         (track (eq? kind 'track))
         (m0 (ensure-sketch m))
         (a (if track
                (place-track-start m0 (car start) (cadr start) (caddr start))
                (place-line-end m0 (car start) (cadr start) (caddr start) '())))
         (m1 (car a)) (ia (cdr a))
         (_ (when track (refuse-lying-along m0 m1 ia end)))
         (end (if track (onward m1 ia end) end))
         (b (if track
                (place-track-start m1 (car end) (cadr end) (caddr end)
                                   (list (point-ref (sketch-points m1) ia)) #t)
                (place-line-end m1 (car end) (cadr end) (caddr end)
                                (list (point-ref (sketch-points m1) ia)))))
         (m2 (car b)) (ib (cdr b))
         (points (sketch-points m2)))
    (when (or (eqv? ia ib)
              (< (dist (cdr (point-ref points ia)) (cdr (point-ref points ib)))
                 near))
      (rj-error "a line needs two different ends"))
    (let* ((lines (sketch-lines m2))
           (id (+ 1 (apply max 0 (map car lines))))
           (m3 (sync-outlines
                (rebuild-sketch
                 m2 points
                 (append lines (list (append (list id ia ib) marks)))
                 (sketch-arcs m2)
                 (sketch-constraints m2)))))
      (if track (join-ends m3 (list 'line id)) m3))))

;; A straight begun partway along a straight, at ia, leaves it along itself, and
;; so would lie on it. Refused unless drawn in line with it, end being where.
(define (refuse-lying-along m0 m ia end)
  (unless (assv ia (sketch-points m0))
    (let* ((points (sketch-points m))
           (xy (lambda (i) (cdr (point-ref points i))))
           (host (keep (lambda (q) (eq? (piece-kind q) 'straight)) (pieces-at (track-pieces m) ia #f))))
      (when (pair? host)
        (let* ((a (xy (piece-a (car host)))) (b (xy (piece-b (car host)))) (d (dist a b))
               (off (/ (abs (- (* (- (car b) (car a)) (- (cadr end) (cadr a)))
                               (* (- (cadr b) (cadr a)) (- (car end) (car a))))) d)))
          (when (> off (max near (caddr end)))
            (rj-error "A straight can't leave a straight partway along; draw a curve or easement for a turnout")))))))

;; (x y tol) moved onto the line a track would carry on along from point id, if
;; one straight or curve ends there.
(define (onward m id at)
  (let* ((points (sketch-points m))
         (xy (lambda (i) (cdr (point-ref points i))))
         (lead (new-track-lead m id xy (bearing (xy id) at))))
    (if lead
        (let* ((p (xy id)) (a (rad (car lead)))
               (tx (sin a)) (ty (cos a))
               (u (+ (* (- (car at) (car p)) tx) (* (- (cadr at) (cadr p)) ty))))
          (list (+ (car p) (* u tx)) (+ (cadr p) (* u ty)) (caddr at)))
        at)))

;; Ties a new piece tangentially to the one straight or curve at each of its ends.
;; One the sketch cannot take is left out, as with snaps.
(define (join-ends m key)
  (let* ((pieces (track-pieces m))
         (f (keep (lambda (p) (equal? (piece-key p) key)) pieces)))
    (if (null? f)
        m
        (let ((p (car f)))
          (foldl (lambda (m pt) (join-at m pieces p pt))
                 m (list (piece-a p) (piece-b p)))))))

(define (join-at m pieces p pt)
  (let* ((all (keep (lambda (q) (memq (piece-kind q) '(straight curve)))
                    (pieces-at pieces pt p)))
         (points (sketch-points m))
         (xy (lambda (i) (cdr (point-ref points i))))
         ;; Leaving a track partway along, it joins the side it carries on from.
         (f (if (and (> (length all) 1) (memq (piece-kind p) '(straight curve)))
                (list (closest-heading all pt xy (+ (piece-out-angle p pt xy) 180.0)))
                (pieces-at pieces pt p))))
    (if (or (not (= (length f) 1))
            (not (memq (piece-kind p) '(straight curve)))
            (not (memq (piece-kind (car f)) '(straight curve))))
        m
        (let* ((q (car f))
               (rule
                (cond ((and (eq? (piece-kind p) 'straight) (eq? (piece-kind q) 'straight))
                       (list 'parallel (piece-a p) (piece-b p) (piece-a q) (piece-b q)))
                      ((eq? (piece-kind p) 'straight)
                       (list 'tangent (piece-centre q) pt (piece-a p) (piece-b p)))
                      ((eq? (piece-kind q) 'straight)
                       (list 'tangent (piece-centre p) pt (piece-a q) (piece-b q)))
                      (else
                       (list 'tangent-arcs (piece-centre p) pt (piece-centre q))))))
          (if (has-rule? m (car rule) (cdr rule))
              m
              (handle-exceptions e
                (if (rj-error? e) m (abort e))
                (add-constraint m (car rule) (cdr rule))))))))

;; An arc of track leaving the end of a track tangentially and ending at end,
;; which is (x y tol).
(define (add-tangent-arc m start end)
  (let* ((m0 (ensure-sketch m))
         (a (place-track-start m0 (car start) (cadr start) (caddr start)))
         (m1 (car a)) (ia (cdr a))
         (xy1 (lambda (i) (cdr (point-ref (sketch-points m1) i))))
         (lead (new-track-lead m1 ia xy1
                               (bearing (xy1 ia) (list (car end) (cadr end))))))
    (unless lead (rj-error "start a curve on a track"))
    (let* ((b (place-track-start m1 (car end) (cadr end) (caddr end)))
           (m2 (car b)) (ib (cdr b))
           (points (sketch-points m2))
           (p (cdr (point-ref points ia))) (q (cdr (point-ref points ib)))
           (t (rad (car lead)))
           (nx (- (cos t))) (ny (sin t))      ; left of the way the track goes
           (dx (- (car q) (car p))) (dy (- (cadr q) (cadr p)))
           (len (sqrt (+ (* dx dx) (* dy dy))))
           (side (+ (* dx nx) (* dy ny))))
      (when (or (eqv? ia ib) (< len near)) (rj-error "a curve needs two different ends"))
      (when (< (abs side) (* flip-band len))
        (rj-error "that runs straight on; draw a straight track"))
      (let* ((s (/ (* len len) (* 2.0 side)))
             (c (list (tidy-coordinate (+ (car p) (* s nx)))
                      (tidy-coordinate (+ (cadr p) (* s ny)))))
             (cid (new-point-id points))
             (arcs (sketch-arcs m2))
             (id (next-arc-id arcs))
             ;; Turning left runs anticlockwise from the start.
             (arc (if (> s 0.0) (list id cid ia ib 'track) (list id cid ib ia 'track))))
        (join-ends
         (sync-outlines
          (rebuild-sketch m2 (append points (list (cons cid c)))
                          (sketch-lines m2) (append arcs (list arc))
                          (sketch-constraints m2)))
         (list 'arc id))))))

;; A Cornu easement between two points, shaped by the track it joins.
(define (add-cornu-track m start end)
  (let* ((m0 (ensure-sketch m))
         (a (place-track-start m0 (car start) (cadr start) (caddr start)))
         (m1 (car a)) (ia (cdr a))
         (b (place-track-start m1 (car end) (cadr end) (caddr end)
                               (list (point-ref (sketch-points m1) ia))))
         (m2 (car b)) (ib (cdr b))
         (points (sketch-points m2)))
    (when (or (eqv? ia ib)
              (< (dist (cdr (point-ref points ia)) (cdr (point-ref points ib))) near))
      (rj-error "an easement needs two different ends"))
    (let* ((cornus (sketch-cornus m2))
           (id (+ 1 (apply max 0 (map car cornus))))
           (m3 (sync-outlines
                (set-sketch-node m2 (append (sketch-of m2)
                                            (list (list 'cornu id ia ib))))))
           (item (car (keep (lambda (x) (equal? (args x 'sketch) (list 'cornu id)))
                            (all-track m3)))))
      (unless (entry item 'geometry) (rj-error "no easement fits there"))
      m3)))

;;; Imported track brought into the sketch, so it can be edited as track
;;; drawn here is: straights become track lines, curves arcs, Bezier and
;;; Cornu curves Cornu easements, and an imported turnout the lines, arcs and
;;; easements of its shape, sharing its points, so that it is found from the
;;; track as a hand-laid one is. Ends that meet are one point; pieces meeting
;;; there in line are held so; endplates stand on the points their tracks end
;;; at, held on the edge they lie on. Turntables and placed objects stay.

;; The imported track items: those with no (sketch ...) of their own.
(define (imported-track m)
  (mapcat (lambda (s)
            (keep (lambda (x) (and (pair? x) (memq (car x) '(straight curve bezier cornu turnout))
                                   (not (entry x 'sketch))))
                  (cdr s)))
          (module-sections m)))

(define (compass-dir a) (let ((r (rad a))) (list (sin r) (cos r))))
(define (v- a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(define (vdot a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(define (vunit a) (let ((n (sqrt (vdot a a)))) (if (> n 0.0) (list (/ (car a) n) (/ (cadr a) n)) a)))

;; Compass bearing from p to q.
(define (bearing-to p q) (wrap-angle (/ (* 180.0 (atan (- (car q) (car p)) (- (cadr q) (cadr p)))) pi)))

;; How a Bezier curve leaves its first control point: (free-? heading radius),
;; the radius signed, positive curving left, 0 straight.
(define (bezier-lead key p0 p1 p2)
  (let* ((d1 (if (> (dist p0 p1) 1e-9) (v- p1 p0) (v- p2 p0)))
         (d2 (list (+ (car p0) (* -2.0 (car p1)) (car p2)) (+ (cadr p0) (* -2.0 (cadr p1)) (cadr p2))))
         (b1 (list (* 3.0 (car d1)) (* 3.0 (cadr d1))))
         (b2 (list (* 6.0 (car d2)) (* 6.0 (cadr d2))))
         (n (sqrt (vdot b1 b1)))
         (k (if (> n 1e-12) (/ (- (* (car b1) (cadr b2)) (* (cadr b1) (car b2))) (* n n n)) 0.0)))
    (list key (bearing-to p0 (if (> (dist p0 p1) 1e-9) p1 p2))
          (if (< (abs k) 1e-6) 0.0 (/ 1.0 k)))))

(define (bezier-leads c)
  (list (bezier-lead 'free-a (list-ref c 0) (list-ref c 1) (list-ref c 2))
        (bezier-lead 'free-b (list-ref c 3) (list-ref c 2) (list-ref c 1))))

;; How an imported Cornu item's end leaves, from its angle and centre.
(define (cornu-item-lead key e)
  (let* ((t (wrap-angle (+ (value e 'angle 0.0) 180.0)))
         (r (value e 'radius 0.0)) (c (and (entry e 'center) (args e 'center))))
    (list key t
          (if (or (not c) (< (abs r) 1e-9))
              0.0
              (let ((left (list (- (cos (rad t))) (sin (rad t)))))
                (if (< (vdot (v- c (args e 'pos)) left) 0.0) (- (abs r)) (abs r)))))))

;; An item as pieces in the module's coordinates: (line a b), (arc c a b)
;; anticlockwise from a to b, or (cornu a b leads), leads saying how its ends
;; leave, as the curve it came from did.
(define (item-pieces x)
  (let ((ends (map (lambda (e) (args e 'pos)) (entries x 'end))))
    (case (car x)
      ((straight) (if (= (length ends) 2) (list (list 'line (car ends) (cadr ends))) '()))
      ((bezier)
       (let ((c (args x 'control)))
         (if (and (= (length ends) 2) (= (length c) 4))
             (list (list 'cornu (car c) (list-ref c 3) (bezier-leads c)))
             '())))
      ((cornu)
       (let ((es (entries x 'end)))
         (if (= (length es) 2)
             (list (list 'cornu (car ends) (cadr ends)
                         (list (cornu-item-lead 'free-a (car es)) (cornu-item-lead 'free-b (cadr es)))))
             '())))
      ((curve)
       (let* ((c (args x 'center)) (es (entries x 'end)))
         (if (or (not (pair? c)) (not (= (length es) 2)))
             '()
             (let* ((a (args (car es) 'pos)) (b (args (cadr es) 'pos))
                    ;; anticlockwise from a, the track leaves a this way
                    (into (list (- (- (cadr a) (cadr c))) (- (car a) (car c))))
                    (out (compass-dir (value (car es) 'angle 0.0))))
               (if (< (vdot into out) 0.0)
                   (list (list 'arc c a b))
                   (list (list 'arc c b a)))))))
      ((turnout)
       (let ((o (if (entry x 'origin) (args x 'origin) '(0.0 0.0)))
             (ang (value x 'angle 0.0)))
         (mapcat
          (lambda (g0)
            (let* ((g (shape-body g0)) (w (lambda (p) (world o ang p))))
              (case (car g)
                ((track-line)
                 (list (list 'line (w (list (list-ref g 1) (list-ref g 2)))
                             (w (list (list-ref g 3) (list-ref g 4))))))
                ((track-arc)
                 (let* ((r (abs (list-ref g 1))) (cx (list-ref g 2)) (cy (list-ref g 3))
                        (a0 (list-ref g 4)) (sw (list-ref g 5))
                        (at (lambda (a) (let ((d (compass-dir a)))
                                          (w (list (+ cx (* r (car d))) (+ cy (* r (cadr d))))))))
                        (c (w (list cx cy))))
                   ;; compass angles turn clockwise, so a positive sweep runs
                   ;; anticlockwise from its far end
                   (cond ((< (abs sw) 1e-6) '())
                         ((> r 1e4) (list (list 'line (at a0) (at (+ a0 sw)))))
                         ((> sw 0.0) (list (list 'arc c (at (+ a0 sw)) (at a0))))
                         (else (list (list 'arc c (at a0) (at (+ a0 sw))))))))
                ((track-bezier)
                 (let ((v (cdr g)))
                   (if (>= (length v) 8)
                       (let ((c (map (lambda (i) (w (list (list-ref v (* 2 i)) (list-ref v (+ 1 (* 2 i))))))
                                     '(0 1 2 3))))
                         (list (list 'cornu (car c) (list-ref c 3) (bezier-leads c))))
                       '())))
                ((track-polyline)
                 (let loop ((l (cdr g)) (out '()))
                   (if (or (null? l) (null? (cdr l)) (not (pair? (cadr l))))
                       (reverse out)
                       (loop (cdr l) (cons (list 'line (w (car l)) (w (cadr l))) out)))))
                (else '()))))
          (args x 'geometry))))
      (else '()))))

;; Where two ends lie this close, they are one point.
(define adopt-tolerance 0.002)
(define adopt-moves 0.05)

;; What an imported item holds besides track, a turnout's drawings, as a
;; drawing in its place: none or one.
(define (rest-of-item x)
  (let ((shapes (keep (lambda (g) (not (memq (car (shape-body g)) '(track-line track-arc track-bezier track-polyline))))
                      (if (entry x 'geometry) (args x 'geometry) '()))))
    (if (null? shapes)
        '()
        (list (append (list 'drawing (list 'id (value x 'id)))
                      (entries x 'layer)
                      (list (if (entry x 'origin) (entry x 'origin) '(origin 0.0 0.0))
                            (list 'angle (value x 'angle 0.0))
                            (cons 'geometry shapes)))))))

(define (adopt-track m)
  (let* ((m0 (ensure-sketch m))
         ;; One whose shapes give no track stays as it is.
         (items (keep (lambda (x) (pair? (item-pieces x))) (imported-track m0))))
    (when (null? items) (rj-error "there is no imported track to bring in"))
    (let* ((points0 (sketch-points m0))
           (first-point (new-point-id points0))
           ;; track already in the sketch, ending where imported track does, is joined
           (ends0 (let ((ids (mapcat piece-ends (track-pieces m0)))
                        (hidden (object-hidden-ids m0)))
                    (keep (lambda (p) (and (memv (car p) ids) (not (memv (car p) hidden)))) points0)))
           ;; new points, ((id x y) ...) newest first
           (made '())
           (point-at
            (lambda (p)
              (let ((f (keep (lambda (q) (< (dist (cdr q) p) adopt-tolerance)) (append made ends0))))
                (if (pair? f)
                    (car (car f))
                    (let ((id (+ first-point (length made))))
                      (set! made (cons (cons id p) made))
                      id)))))
           (centre-at
            (lambda (p)
              (let ((id (+ first-point (length made))))
                (set! made (cons (cons id p) made))
                id)))
           (pieces (mapcat item-pieces items))
           ;; ends first, so that centres never take an end's place
           (ended (map (lambda (pc)
                         (case (car pc)
                           ((arc) (list 'arc (cadr pc) (point-at (caddr pc)) (point-at (cadddr pc))))
                           (else (append (list (car pc) (point-at (cadr pc)) (point-at (caddr pc)))
                                         (cdddr pc)))))
                       pieces))
           (whole (keep (lambda (pc) (not (eqv? (if (eq? (car pc) 'arc) (caddr pc) (cadr pc))
                                                (if (eq? (car pc) 'arc) (cadddr pc) (caddr pc)))))
                        ended))
           (done (map (lambda (pc)
                        (if (eq? (car pc) 'arc)
                            (list 'arc (centre-at (cadr pc)) (caddr pc) (cadddr pc))
                            pc))
                      whole))
           (line0 (+ 1 (apply max 0 (map car (sketch-lines m0)))))
           (arc0 (+ 1 (apply max 0 (map car (sketch-arcs m0)))))
           (cornu0 (+ 1 (apply max 0 (map car (sketch-cornus m0)))))
           (numbered (let loop ((l done) (nl line0) (na arc0) (nc cornu0) (out '()))
                       (if (null? l)
                           (reverse out)
                           (let ((pc (car l)))
                             (case (car pc)
                               ((line) (loop (cdr l) (+ nl 1) na nc
                                             (cons (list 'line nl (cadr pc) (caddr pc) 'track) out)))
                               ((arc) (loop (cdr l) nl (+ na 1) nc
                                            (cons (list 'arc na (cadr pc) (caddr pc) (cadddr pc) 'track) out)))
                               (else (loop (cdr l) nl na (+ nc 1)
                                           (cons (append (list 'cornu nc (cadr pc) (caddr pc))
                                                         (if (pair? (cdddr pc)) (cadddr pc) '()))
                                                 out))))))))
           (gone (map (lambda (x) (value x 'id)) items))
           (items-of (lambda (id) (keep (lambda (x) (eqv? (value x 'id) id)) items)))
           ;; the items go; the sketch's track takes their place
           (m1 (set-sketch-node
                (map (lambda (x)
                       (if (and (pair? x) (eq? (car x) 'section))
                           (mapcat (lambda (y) (if (and (pair? y) (memq y items)) (rest-of-item y) (list y))) x)
                           x))
                     m0)
                (append (sketch-of m0)
                        (map (lambda (p) (cons 'point p)) (reverse made))
                        numbered)))
           ;; endplates stand on the points their tracks end at
           (m2 (replace-entries
                m1 'endplate
                (lambda (p)
                  (if (or (entry p 'point) (not (entry p 'pos)))
                      p
                      (let* ((pos (args p 'pos))
                             (ids (dedupe
                                   (mapcat (lambda (tid)
                                             (let ((ends (mapcat (lambda (x) (map (lambda (e) (args e 'pos)) (entries x 'end)))
                                                                 (items-of tid))))
                                               (if (null? ends)
                                                   '()
                                                   (let* ((e (foldl (lambda (b e) (if (< (dist e pos) (dist b pos)) e b))
                                                                    (car ends) (cdr ends)))
                                                          (f (keep (lambda (q) (< (dist (cdr q) e) adopt-tolerance)) made)))
                                                     (if (pair? f) (list (car (car f))) '())))))
                                           (map car (map cdr (entries p 'track)))))))
                        (if (null? ids)
                            p
                            (add-entry (keep (lambda (y) (not (and (pair? y) (eq? (car y) 'track)))) p)
                                       (cons 'point ids))))))))
           (m3 (adopt-heights (hold-adopted m2 (append (reverse made) ends0) numbered) items made)))
      ;; a link from an item that stays to one that went is gone too
      (sync-outlines
       (map (lambda (x)
              (if (and (pair? x) (eq? (car x) 'section))
                  (map (lambda (y)
                         (if (and (pair? y) (memq (car y) '(straight curve bezier cornu turnout turntable)))
                             (map (lambda (e)
                                    (if (and (pair? e) (eq? (car e) 'end) (memv (value e 'to #f) gone))
                                        (keep (lambda (z) (not (and (pair? z) (eq? (car z) 'to)))) e)
                                        e))
                                  y)
                             y))
                       x)
                  x))
            m3)))))

;; Heights set at the ends of track brought in, as XTrackCAD had them,
;; become heights set at those points; the rest are worked out again.
(define (adopt-heights m items made)
  (let* ((found (mapcat (lambda (x)
                          (filter-map*
                           (lambda (e)
                             (let ((z (value e 'elevation 0.0)) (p (args e 'pos)))
                               (and (memq 'set (args e 'elevation))
                                    (let ((f (keep (lambda (q) (< (dist (cdr q) p) adopt-tolerance)) made)))
                                      (and (pair? f) (cons (car (car f)) (exact->inexact z)))))))
                           (entries x 'end)))
                        items))
         (once (let loop ((l found) (out '()))
                 (cond ((null? l) (reverse out))
                       ((assv (caar l) out) (loop (cdr l) out))
                       (else (loop (cdr l) (cons (car l) out)))))))
    (if (null? once)
        m
        (let* ((stored (sketch-constraints m))
               (next (next-constraint-id stored))
               (cs (let loop ((l once) (i next) (out '()))
                     (if (null? l)
                         (reverse out)
                         (loop (cdr l) (+ i 1)
                               (cons (list 'constraint i 'height (caar l) (cdar l)) out))))))
          (replace-sketch m (sketch-points m) (append stored cs))))))

;; Holds adopted track as drawn track is held: pieces meeting in line at a
;; point, as straight on or as the routes at points, kept so; an endplate's
;; point on the edge it lies on. One the sketch will not take is left out, and
;; so is one that would move track from where it was imported by more than
;; adopt-moves: nearly in line is taken as in line, but a module is as it is.
(define (hold-adopted m made pieces)
  (let* ((xy (lambda (id) (cdr (assv id made))))
         ;; each piece's heading away from point id, or #f for a Cornu curve
         (heading (lambda (pc id)
                    (case (car pc)
                      ((line) (let ((a (caddr pc)) (b (cadddr pc)))
                                (vunit (if (eqv? id a) (v- (xy b) (xy a)) (v- (xy a) (xy b))))))
                      ((arc) (let* ((c (xy (caddr pc))) (p (xy id)) (r (v- p c))
                                    (ccw (list (- (cadr r)) (car r))))
                               (vunit (if (eqv? id (cadddr pc)) ccw (list (- (car ccw)) (- (cadr ccw)))))))
                      (else #f))))
         (ends-of (lambda (pc) (case (car pc)
                                 ((arc) (list (cadddr pc) (list-ref pc 4)))
                                 ((line) (list (caddr pc) (cadddr pc)))
                                 (else '()))))
         (rule (lambda (p q id)
                 (cond ((and (eq? (car p) 'line) (eq? (car q) 'line))
                        (list 'parallel (caddr p) (cadddr p) (caddr q) (cadddr q)))
                       ((eq? (car p) 'line) (list 'tangent (caddr q) id (caddr p) (cadddr p)))
                       ((eq? (car q) 'line) (list 'tangent (caddr p) id (caddr q) (cadddr q)))
                       (else (list 'tangent-arcs (caddr p) id (caddr q))))))
         (specs
          (mapcat
           (lambda (pt)
             (let* ((id (car pt))
                    (at (keep (lambda (pc) (memv id (ends-of pc))) pieces)))
               (let loop ((l at) (out '()))
                 (if (null? l)
                     (reverse out)
                     (loop (cdr l)
                           (append (reverse
                                    (mapcat (lambda (q)
                                              (let ((h1 (heading (car l) id)) (h2 (heading q id)))
                                                ;; in line, either way: within a degree or so
                                                (if (and h1 h2 (> (abs (vdot h1 h2)) (cos (rad 2.0))))
                                                    (list (rule (car l) q id))
                                                    '())))
                                            (cdr l)))
                                   out))))))
           made))
         (edges (keep edge-line? (sketch-lines m)))
         (points (sketch-points m))
         (pxy (lambda (id) (cdr (point-ref points id))))
         (plate-specs
          (mapcat (lambda (p)
                    (mapcat (lambda (id)
                              (let ((f (keep (lambda (l) (< (segment-distance (pxy id) (pxy (cadr l)) (pxy (caddr l))) 0.05))
                                             edges)))
                                (if (pair? f) (list (list 'on-line id (cadr (car f)) (caddr (car f)))) '())))
                            (if (entry p 'point) (args p 'point) '())))
                  (entries m 'endplate))))
    (parameterize ((adding-many #t))
      (foldl (lambda (m spec)
               (let ((held (handle-exceptions e
                             (if (rj-error? e) m (abort e))
                             (add-constraint m (car spec) (cdr spec)))))
                 (if (moved-within? points (sketch-points held) adopt-moves) held m)))
             m (append specs plate-specs)))))

;; Whether every point is within far of where it was.
(define (moved-within? points now far)
  (or (null? points)
      (and (<= (dist (cdar points) (cdar now)) far)
           (moved-within? (cdr points) (cdr now) far))))

(define (delete-cornu m id)
  (let* ((m1 (ensure-sketch m))
         (c (assv id (sketch-cornus m1))))
    (unless c (rj-error "no easement ~a" id))
    (let ((m2 (set-sketch-node
               m1 (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'cornu)
                                               (eqv? (cadr x) id))))
                        (sketch-of m1)))))
      (sync-outlines
       (without-entity m2 c (sketch-lines m2) (sketch-arcs m2))))))

;; Marks a line or arc as track, or back to construction.
(define (set-track m tag id on)
  (set-kind m tag id (if on 'track 'construction)))

;; Makes a line or arc construction, track or edge.
(define (set-kind m tag id kind)
  (set-kinds m (list (list tag id)) kind))

;; Makes several lines and arcs, each (tag id), one kind, as one edit. Track
;; joins what it meets as it does when drawn.
(define (set-kinds m things kind)
  (let* ((m1 (ensure-sketch m))
         (marks (kind-marks kind))
         (ids (lambda (tag) (map cadr (keep (lambda (t) (eq? (car t) tag)) things))))
         (mark (lambda (x n)
                 (append (take-n x n)
                         (keep (lambda (v) (not (memq v '(track edge boundary drawing)))) (list-tail x n))
                         marks))))
    (for-each
     (lambda (t)
       (case (car t)
         ((line) (unless (assv (cadr t) (sketch-lines m1)) (rj-error "no line ~a" (cadr t))))
         ((arc)
          (let ((a (assv (cadr t) (sketch-arcs m1))))
            (unless a (rj-error "no arc ~a" (cadr t)))))
         ((circle)
          (unless (assv (cadr t) (sketch-circles m1)) (rj-error "no circle ~a" (cadr t)))
          (unless (memq kind '(construction drawing))
            (rj-error "a circle is construction or drawing")))
         (else (rj-error "only lines, arcs and circles have a kind"))))
     things)
    (let* ((lines (map (lambda (l) (if (memv (car l) (ids 'line)) (mark l 3) l)) (sketch-lines m1)))
           (arcs (map (lambda (a) (if (memv (car a) (ids 'arc)) (mark a 4) a)) (sketch-arcs m1)))
           (m2 (sync-outlines
               (set-circles
                (rebuild-sketch m1 (sketch-points m1)
                                lines
                                arcs
                                (without-idle-heights m1 lines arcs (sketch-constraints m1)))
                (lambda (c) (if (memv (car c) (ids 'circle)) (mark c 3) c))))))
      (if (eq? kind 'track)
          (foldl (lambda (m t) (join-ends m t)) m2 (keep (lambda (t) (not (eq? (car t) 'circle))) things))
          m2))))

(define (take-n l n) (if (= n 0) '() (cons (car l) (take-n (cdr l) (- n 1)))))

;; Marks these edges as the boundary of the space, or as walls again. Lines
;; and arcs that are not edges are left as they are.
(define (set-boundary m things on)
  (let* ((ids (lambda (tag) (map cadr (keep (lambda (t) (eq? (car t) tag)) things))))
         (mark (lambda (x n)
                 (let ((marks (keep (lambda (v) (not (eq? v 'boundary))) (list-tail x n))))
                   (if (and on (memq 'edge marks))
                       (append (take-n x n) marks '(boundary))
                       (append (take-n x n) marks))))))
    (for-each (lambda (t) (unless (memq (car t) '(line arc))
                            (rj-error "only lines and arcs can be walls")))
              things)
    (rebuild-sketch m (sketch-points m)
                    (map (lambda (l) (if (memv (car l) (ids 'line)) (mark l 3) l)) (sketch-lines m))
                    (map (lambda (a) (if (memv (car a) (ids 'arc)) (mark a 4) a)) (sketch-arcs m))
                    (sketch-constraints m))))

;; The centre of the circle through three points, or #f if they are in line.
(define (circle-through a b c)
  (let* ((ax (car a)) (ay (cadr a)) (bx (car b)) (by (cadr b))
         (cx (car c)) (cy (cadr c))
         (d (* 2.0 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by))))))
    (and (> (abs d) 1e-6)
         (let ((sa (+ (* ax ax) (* ay ay)))
               (sb (+ (* bx bx) (* by by)))
               (sc (+ (* cx cx) (* cy cy))))
           (list (/ (+ (* sa (- by cy)) (* sb (- cy ay)) (* sc (- ay by))) d)
                 (/ (+ (* sa (- cx bx)) (* sb (- ax cx)) (* sc (- bx ax))) d))))))

(define (next-arc-id arcs) (+ 1 (apply max 0 (map car arcs))))

;; start and end are (x y tol); the arc passes through (x y). Track arcs are
;; marked afterwards, so that they join what they meet; their ends split track
;; they land partway along, as any track's do.
(define (add-arc m start end x y #!optional (kind 'construction))
  (let* ((marks (if (memq kind '(edge drawing)) (list kind) (begin (kind-marks kind) '())))
         (place (if (eq? kind 'track) place-track-start place-line-end))
         (m0 (ensure-sketch m))
         (a (place m0 (car start) (cadr start) (caddr start) '()))
         (m1 (car a)) (ia (cdr a))
         (b (place m1 (car end) (cadr end) (caddr end) '()))
         (m2 (car b)) (ib (cdr b))
         (points (sketch-points m2))
         (pa (cdr (point-ref points ia))) (pb (cdr (point-ref points ib)))
         (through (list x y)))
    (when (or (eqv? ia ib) (< (dist pa pb) near))
      (rj-error "an arc needs two different ends"))
    (let ((c (circle-through pa through pb)))
      (unless c (rj-error "those three points are in line"))
      (let* ((cid (new-point-id points))
             (forward (< (circle-sweep c pa through) (circle-sweep c pa pb)))
             (arcs (sketch-arcs m2)))
        (sync-outlines
         (rebuild-sketch
          m2 (append points (list (cons cid (map tidy-coordinate c))))
          (sketch-lines m2)
          (append arcs (list (append (if forward
                                         (list (next-arc-id arcs) cid ia ib)
                                         (list (next-arc-id arcs) cid ib ia))
                                     marks)))
          (sketch-constraints m2)))))))

(define (tidy-coordinate v) (/ (round (* v 1e9)) 1e9))

;; Bends a straight edge or construction line into an arc. Its sagitta starts at
;; an eighth of the chord, bulging out of the section.
(define (make-arc m p q)
  (let* ((m1 (ensure-sketch m))
         (points (sketch-points m1))
         (line (keep (lambda (l) (same-edge? (cdr l) (list p q))) (sketch-lines m1)))
         (rings (keep (lambda (s) (adjacent-in? (args s 'corners) p q))
                      (keep (lambda (s) (pair? (args s 'corners)))
                            (module-sections m1)))))
    (when (and (null? line) (null? rings)) (rj-error "pick a straight edge or line"))
    (when (curved-edge m1 p q) (rj-error "that edge is already an arc"))
    (let* ((ring (if (pair? rings) (args (car rings) 'corners) '()))
           (forward? (or (null? ring) (ring-runs? ring p q)))
           (ccw? (or (null? rings)
                     (> (polygon-area (args (car rings) 'outline)) 0.0)))
           (swap? (not (eq? forward? ccw?)))
           (a (if swap? q p)) (b (if swap? p q))
           (pa (cdr (point-ref points a))) (pb (cdr (point-ref points b)))
           (len (let ((d (dist pa pb))) (if (< d near) (rj-error "that line has no length to bend") d)))
           (ux (/ (- (car pb) (car pa)) len)) (uy (/ (- (cadr pb) (cadr pa)) len))
           (d (* len (/ 15.0 16.0)))    ; centre to chord, for that sagitta
           (c (list (tidy-coordinate (+ (/ (+ (car pa) (car pb)) 2.0) (* d (- uy))))
                    (tidy-coordinate (+ (/ (+ (cadr pa) (cadr pb)) 2.0) (* d ux)))))
           (cid (new-point-id points))
           (arcs (sketch-arcs m1)))
      (sync-outlines
       (fills-along
        (rebuild-sketch
         m1 (append points (list (cons cid c)))
         (if (pair? line)
             (keep (lambda (l) (not (memq l line))) (sketch-lines m1))
             (sketch-lines m1))
         (append arcs (list (append (list (next-arc-id arcs) cid a b)
                                    (if (pair? line) (cdddr (car line)) '()))))
         (sketch-constraints m1))
        (if (pair? line) (list 'line (car (car line))) #f)
        (list 'arc (next-arc-id arcs)))))))

;; The sketch with fills that ran along side was running along side now.
(define (fills-along m was now)
  (if (not was)
      m
      (set-sketch-node
       m (map (lambda (x)
                (if (and (pair? x) (eq? (car x) 'fill) (entry x 'sides))
                    (apply set-entry x 'sides (map (lambda (s) (if (equal? s was) now s)) (args x 'sides)))
                    x))
              (sketch-of m)))))

(define (ring-runs? ring p q)
  (let loop ((l ring))
    (cond ((null? l) #f)
          ((and (eqv? (car l) p)
                (eqv? q (if (null? (cdr l)) (car ring) (cadr l))))
           #t)
          (else (loop (cdr l))))))

;; Pulling arc id through (x y) with its ends where they are. Pulled past its
;; chord, the arc bends the other way: its ends swap so that it still runs
;; anticlockwise. Returns (module centre-id cx cy), the module having the arc
;; turned if it had to be, or #f within a band either side of the chord, where
;; the radius runs off toward infinity and the drag just holds.
(define (arc-pull m id x y)
  (let* ((arc (assv id (sketch-arcs m)))
         (points (sketch-points m)))
    (unless arc (rj-error "no arc ~a" id))
    (let* ((cid (cadr arc)) (a (caddr arc)) (b (cadddr arc))
           (pa (cdr (point-ref points a)))
           (pb (cdr (point-ref points b)))
           (p (list x y))
           (len (dist pa pb))
           (off (/ (- (* (- (car pb) (car pa)) (- (cadr p) (cadr pa)))
                      (* (- (cadr pb) (cadr pa)) (- (car p) (car pa))))
                   len))
           (c (and (> (abs off) (* flip-band len)) (circle-through pa p pb))))
      (cond ((not c) #f)
            ;; Anticlockwise around the centre with the bulge on the right of a to b.
            ((< (circle-sweep c pa p) (circle-sweep c pa pb))
             (cons m (cons cid c)))
            ((pair? (keep (lambda (k)
                            (and (memq (constraint-kind k) '(tangent tangent-arcs))
                                 (memv cid (cdddr k))))
                          (sketch-constraints m)))
             (rj-error "a tangent keeps this arc bending the way it does"))
            (else
             (cons (rebuild-sketch
                    m points (sketch-lines m)
                    (map (lambda (x)
                           (if (eqv? (car x) id) (append (list id cid b a) (cddddr x)) x))
                         (sketch-arcs m))
                    (sketch-constraints m))
                   (cons cid c)))))))

;; How near the chord, as a share of its length, the arc stays as it was.
(define flip-band 0.01)

;; Ends that nothing else uses go with the line, along with what bound them.
;; Its ends are folded into a straight run they are left in, unless keep-ends.
(define (delete-line m id #!optional keep-ends)
  (let* ((m1 (ensure-sketch m))
         (lines (sketch-lines m1))
         (line (assv id lines)))
    (unless line (rj-error "no line ~a" id))
    (let ((m2 (sync-outlines
               (without-entity m1 line (keep (lambda (l) (not (eqv? (car l) id))) lines)
                               (sketch-arcs m1) #t))))
      ;; An edge's ends left mid-way along a straight run go with it.
      (if (and (edge-line? line) (not keep-ends))
          (fold-corners m2 (list (cadr line) (caddr line)))
          m2))))

(define (fold-corners m ids)
  (foldl (lambda (m p) (or (fold-straight-corner m p) m)) m ids))

;; Deletes an arc, its centre with it if nothing else uses that.
(define (delete-arc m id)
  (let* ((m1 (ensure-sketch m))
         (arcs (sketch-arcs m1))
         (arc (assv id arcs)))
    (unless arc (rj-error "no arc ~a" id))
    (sync-outlines
     (without-entity m1 arc (sketch-lines m1)
                     (keep (lambda (a) (not (eqv? (car a) id))) arcs)))))

;; An arc turns into a straight line between its ends, of the same kind.
(define (straighten-arc m id)
  (let* ((m1 (ensure-sketch m))
         (arcs (sketch-arcs m1))
         (arc (assv id arcs)))
    (unless arc (rj-error "no arc ~a" id))
    (let ((new (+ 1 (apply max 0 (map car (sketch-lines m1))))))
      (sync-outlines
       (fills-along
        (without-entity m1 arc
                        (append (sketch-lines m1)
                                (list (cons* new (caddr arc) (cadddr arc) (cddddr arc))))
                        (keep (lambda (a) (not (eqv? (car a) id))) arcs))
        (list 'arc id) (list 'line new))))))

;; The edges a constraint is about, as point pairs.
(define (constraint-edges c)
  (let ((ids (constraint-points c))
        (pair (lambda (ids i) (list (list-ref ids i) (list-ref ids (+ i 1))))))
    (case (constraint-kind c)
      ((horizontal vertical length) (list (pair ids 0)))
      ((on-line midpoint distance) (list (pair ids 1)))
      ((parallel perpendicular equal angle) (list (pair ids 0) (pair ids 2)))
      ((tangent tangent-line perpendicular-arc offset spacing) (list (pair ids 2)))
      (else '()))))

;; A deleted line takes with it the constraints about it: those on a pair of
;; points it lay along, the whole line or a piece of one that was split, once
;; no line runs between them, or lines end to end along them. In a sketch whose
;; sections do not come from edges, an outline side between them keeps them
;; too; where sections come from edges, the outline is only a record of them.
(define (about-line? m c entity lines)
  (and (known-constraint? c)
       (let* ((e (line-ids entity))
              (points (sketch-points m))
              (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
              (along? (lambda (f)
                        (or (same-edge? f e)
                            (let ((a (xy (car f))) (b (xy (cadr f)))
                                  (p (xy (car e))) (q (xy (cadr e))))
                              (and a b p q
                                   (< (segment-distance p a b) 0.01)
                                   (< (segment-distance q a b) 0.01)))))))
         (pair? (keep (lambda (f)
                        (and (along? f)
                             (not (joined-along? f lines xy))
                             (or (edges-make-sections? m)
                                 (null? (keep (lambda (r) (adjacent-in? (args r 'corners) (car f) (cadr f)))
                                              (keep (lambda (s) (pair? (args s 'corners)))
                                                    (module-sections m)))))))
                      (constraint-edges c))))))

;; Whether lines run from one point of f to the other: one line between them,
;; or several end to end, each point between lying along f.
(define (joined-along? f lines xy)
  (let* ((a (car f)) (b (cadr f)) (pa (xy a)) (pb (xy b))
         (on? (lambda (id) (let ((p (xy id))) (and p pa pb (< (segment-distance p pa pb) 0.01))))))
    (let loop ((todo (list a)) (seen '()))
      (cond ((null? todo) #f)
            ((eqv? (car todo) b) #t)
            ((memv (car todo) seen) (loop (cdr todo) seen))
            (else
             (let* ((i (car todo))
                    (next (mapcat (lambda (l)
                                    (let ((ids (line-ids l)))
                                      (cond ((eqv? (car ids) i) (list (cadr ids)))
                                            ((eqv? (cadr ids) i) (list (car ids)))
                                            (else '()))))
                                  lines)))
               (loop (append (cdr todo) (keep (lambda (n) (or (eqv? n b) (on? n))) next))
                     (cons i seen))))))))

(define (without-entity m entity lines arcs #!optional line?)
  (let* ((used (append (mapcat line-ids lines) (mapcat arc-ids arcs)
                       (mapcat cdr (sketch-cornus m)) (ring-point-ids m)
                       (mapcat circle-ids (sketch-circles m))
                       (endplate-point-ids m) (object-point-ids m)))
         (gone (keep (lambda (p) (and (number? p) (not (memv p used))))
                     (cdr entity))))
    (rebuild-sketch
     m
     (keep (lambda (p) (not (memv (car p) gone))) (sketch-points m))
     lines arcs
     (keep (lambda (c)
             (not (or (pair? (keep (lambda (p) (uses-point? c p)) gone))
                      (and line? (about-line? m c entity lines)))))
           (without-idle-heights m lines arcs (sketch-constraints m))))))

;; Heights and grades go with the track they were set on: a grade with its
;; piece, a height once no track or endplate is at its point.
(define (without-idle-heights m lines arcs cs)
  (if (not (any? (lambda (c) (and (known-constraint? c) (height-kind? (constraint-kind c)))) cs))
      cs
      (let* ((pairs (append (map line-ids (keep track-line? lines))
                            (map cddr (map (lambda (a) (take-n a 4)) (keep track-arc? arcs)))
                            (map line-ids (sketch-cornus m))
                            (map piece-ends (object-stubs m))))
             (ends (append (mapcat (lambda (p) p) pairs) (endplate-point-ids m) (object-point-ids m))))
        (keep (lambda (c)
                (or (not (known-constraint? c))
                    (case (constraint-kind c)
                      ((height) (memv (car (constraint-points c)) ends))
                      ((grade) (any? (lambda (p) (same-edge? p (constraint-points c))) pairs))
                      (else #t))))
              cs))))
(define (piece-ends p) (list (piece-a p) (piece-b p)))

;; What the UI needs to show: every point, the edges of each ring, and how far
;; along the sketch is.
(define (sketch-summary m)
  (let* ((m1 (ensure-sketch m))
         (points (sketch-points m1))
         (cs (sketch-constraints m1))
         (a (sketch-analyze points (solver-constraints m1))))
    (list m1 points cs a)))

;;; --- objects ------------------------------------------------------------------
;;;
;;; A static object, such as a turnout from a library, placed in the sketch:
;;;
;;;   (object 3 (points 40 41 42 43 44 45) (title ...) (scale "N") (from ...)
;;;           (end (pos x y) (angle a)) ... (path ...) ... (geometry ...))
;;;
;;; Its ends, paths and shapes are its own copy, in its own coordinates. Its
;;; points are an origin, a point an inch north of it, then for each end the
;;; end and a handle an inch back inside the object, along the end's heading.
;;; The solver holds them all as a rigid body, by a constraint no one adds or
;;; can delete, so the object moves and turns as a whole. Each end and its
;;; handle are a stub of straight track to the rest of the editor, so track is
;;; drawn on from an end and joined there as from any straight. The object is
;;; mirrored by a turnout item holding (sketch object 3).

(define (sketch-objects m) (if (sketch-of m) (entries (sketch-of m) 'object) '()))
(define (object-id o) (cadr o))
(define (object-points o) (args o 'points))
(define (object-ends o) (entries o 'end))

;; Each point's place in the object's own coordinates, flat: x0 y0 x1 y1 ...
(define (object-locals o)
  (append
   (list 0.0 0.0 0.0 1.0)
   (mapcat (lambda (e)
             (let* ((p (args e 'pos)) (a (* (value e 'angle) (/ pi 180.0))))
               (list (car p) (cadr p)
                     (- (car p) (sin a)) (- (cadr p) (cos a)))))
           (object-ends o))))

(define (object-rigid o)
  (list 'constraint (- -1000000 (object-id o)) 'rigid (object-points o) (object-locals o)))

;; The end points and handles of object o, as ((end handle) ...).
(define (object-end-points o)
  (let loop ((l (cddr (object-points o))))
    (if (null? l) '() (cons (list (car l) (cadr l)) (loop (cddr l))))))

(define (object-point-ids m) (mapcat object-points (sketch-objects m)))
(define (object-end-ids m) (mapcat (lambda (o) (map car (object-end-points o))) (sketch-objects m)))
(define (object-hidden-ids m)
  (mapcat (lambda (o) (append (take-n (object-points o) 2) (map cadr (object-end-points o))))
          (sketch-objects m)))

;; Each end as a piece of straight track from its handle to the end.
(define (object-stubs m)
  (mapcat (lambda (o)
            (let loop ((l (object-end-points o)) (i 0))
              (if (null? l)
                  '()
                  (cons (list 'straight 'stub (list (object-id o) i) (cadar l) (caar l) #f)
                        (loop (cdr l) (+ i 1))))))
          (sketch-objects m)))
(define (stub? p) (eq? (cadr p) 'stub))

;; Where an object is and which way it faces: (origin angle).
(define (object-place o xy)
  (let ((pts (object-points o)))
    (list (xy (car pts)) (tidy-angle (bearing (xy (car pts)) (xy (cadr pts)))))))

;; Angles from solved points carry the solver's last digits; a ten-millionth of
;; a degree is far finer than anything built.
(define (tidy-angle a) (wrap-angle (/ (round (* a 1e7)) 1e7)))

;; Places a library object with its origin at (x y), turned angle degrees.
;; joins is ((end-index . point-id) ...): ends dropped on track ends, which
;; share the point there and are held tangent to the track, the object coming
;; to the track rather than the track to it.
(define (place-object m obj x0 y0 angle0 #!optional (joins '()))
  (let* ((m1 (ensure-sketch m))
         (points (sketch-points m1))
         (ends (entries obj 'end))
         ;; Lined up exactly with the track at the first joined end.
         (fit (and (pair? joins)
                   (let* ((j (car joins)) (e (list-ref ends (car j)))
                          (at (cdr (point-ref points (cdr j))))
                          (lead (new-track-lead m1 (cdr j) (lambda (i) (cdr (point-ref points i))))))
                     (and lead
                          (let* ((a (wrap-angle (- (+ (car lead) 180.0) (value e 'angle))))
                                 (off (world '(0.0 0.0) a (args e 'pos))))
                            (list (- (car at) (car off)) (- (cadr at) (cadr off)) a))))))
         (x (if fit (car fit) x0)) (y (if fit (cadr fit) y0)) (angle (if fit (caddr fit) angle0))
         (id (+ 1 (apply max 0 (map object-id (sketch-objects m1)))))
         (first (new-point-id points))
         (n (+ 2 (* 2 (length ends))))
         (ids (map (lambda (i) (+ i first)) (iota n)))
         (proto (cons 'object (cons id (cons (cons 'points ids)
                                             (keep (lambda (e) (and (pair? e) (not (eq? (car e) 'points))))
                                                   (cdr obj))))))
         (locals (object-locals proto))
         (new (let loop ((l locals) (ids ids))
                (if (null? ids)
                    '()
                    (let ((w (world (list x y) angle (list (car l) (cadr l)))))
                      (cons (cons (car ids) w) (loop (cddr l) (cdr ids)))))))
         ;; An end on a track end takes that point in place of its own.
         (shared (map (lambda (j)
                        (point-ref points (cdr j))
                        (cons (list-ref ids (+ 2 (* 2 (car j)))) (cdr j)))
                      joins))
         (swap (lambda (i) (let ((f (assv i shared))) (if f (cdr f) i))))
         (proto1 (cons 'object (cons id (cons (cons 'points (map swap ids))
                                              (cdddr proto))))))
    (if (null? joins)
        (sync-outlines
         (let ((m2 (replace-sketch m1 (append points new) (sketch-constraints m1))))
           (set-sketch-node m2 (append (sketch-of m2) (list proto)))))
        (let* ((m2 (replace-sketch m1 (append points (keep (lambda (p) (not (assv (car p) shared))) new))
                                   (sketch-constraints m1)))
               (m3 (set-sketch-node m2 (append (sketch-of m2) (list proto1))))
               (m4 (solved-sketch m3 (sketch-points m3) (sketch-constraints m3) (map car points)))
               (pieces (track-pieces m4)))
          (foldl (lambda (m j)
                   (let ((stub (keep (lambda (p) (equal? (piece-key p) (list 'stub (list id (car j)))))
                                     pieces)))
                     (if (pair? stub) (join-at m (track-pieces m) (car stub) (cdr j)) m)))
                 m4 joins)))))

;; Moves an object by (dx dy) and turns it by turn degrees about its origin,
;; carrying whatever is held to it.
(define (move-object m id dx dy turn)
  (move-objects m (list id) dx dy turn))

;; These points moved together by (dx dy), and the ends of these Cornu
;; easements with them, the rest of the sketch solved round them: lines,
;; arcs and circles moved by M, as a point is by a drag.
(define (move-points m ids dx dy #!optional (cornus '()) (turn 0.0) pivot)
  (let* ((m1 (ensure-sketch m))
         (ends (mapcat (lambda (c) (let ((e (assv c (sketch-cornus m1))))
                                     (if e (list (cadr e) (caddr e)) (rj-error "no easement ~a" c))))
                       cornus))
         (all (let loop ((l (append ids ends)) (out '()))
                (cond ((null? l) (reverse out))
                      ((memv (car l) out) (loop (cdr l) out))
                      (else (loop (cdr l) (cons (car l) out))))))
         (points (sketch-points m1)))
    (for-each (lambda (i) (point-ref points i)) all)
    ;; Turned clockwise by turn about pivot, as objects are, then moved.
    (solved-sketch m1
                   (map (lambda (p)
                          (if (memv (car p) all)
                              (let ((w (if (and pivot (not (= turn 0.0)))
                                           (world pivot turn (list (- (cadr p) (car pivot))
                                                                   (- (caddr p) (cadr pivot))))
                                           (cdr p))))
                                (list (car p) (+ (car w) dx) (+ (cadr w) dy)))
                              p))
                        points)
                   (sketch-constraints m1) all)))

;; How far points were turned between two sketches, clockwise in degrees,
;; measured along the two of them farthest apart; #f for fewer than two.
(define (points-turned before after ids)
  (let* ((at (lambda (m i) (cdr (point-ref (sketch-points m) i))))
         (pairs (let loop ((l ids) (out '()))
                  (if (null? l) out
                      (loop (cdr l) (append (map (lambda (j) (cons (car l) j)) (cdr l)) out)))))
         (far (and (pair? pairs)
                   (foldl (lambda (best pr)
                            (let ((d (lambda (pr) (let ((a (at before (car pr))) (b (at before (cdr pr))))
                                                    (+ (expt (- (car b) (car a)) 2) (expt (- (cadr b) (cadr a)) 2))))))
                              (if (> (d pr) (d best)) pr best)))
                          (car pairs) pairs))))
    (and far
         (let* ((dir (lambda (m) (let ((a (at m (car far))) (b (at m (cdr far))))
                                   (atan (- (cadr b) (cadr a)) (- (car b) (car a))))))
                (d (* (/ 180.0 (acos -1.0)) (- (dir before) (dir after)))))
           (- d (* 360.0 (floor (/ (+ d 180.0) 360.0))))))))

;; The constraints that can hold these points from turning together: those
;; holding a direction or place on the page, and those reaching a point
;; outside them. As (kind . count), most first.
(define (turn-holders m ids)
  (let* ((cs (keep (lambda (c)
                     (let ((ps (constraint-points c)))
                       (and (pair? (keep (lambda (p) (memv p ids)) ps))
                            (or (memq (constraint-kind c) '(horizontal vertical fixed))
                                (pair? (keep (lambda (p) (not (memv p ids))) ps))))))
                   (sketch-constraints (ensure-sketch m))))
         (kinds (map constraint-kind cs)))
    (sort (map (lambda (k) (cons k (length (keep (lambda (x) (eq? x k)) kinds))))
               (let loop ((l kinds) (out '()))
                 (cond ((null? l) (reverse out)) ((memq (car l) out) (loop (cdr l) out))
                       (else (loop (cdr l) (cons (car l) out))))))
          (lambda (a b) (> (cdr a) (cdr b))))))

;; Moves several objects together, each turned about its own origin, so that
;; a drag of several carries them as one; track between them follows. Given a
;; pivot, all turn about it instead, as one body, as when a drag snaps an end
;; to a track end. joins are ((end-point . point) ...): each end, free before,
;; takes that point in place of its own and is held to the track there.
(define (move-objects m ids dx dy turn #!optional pivot (joins '()))
  (let ((m1 (move-objects-only m ids dx dy turn pivot)))
    (if (null? joins) m1 (join-object-ends m1 joins))))

(define (join-object-ends m joins)
  (foldl
   (lambda (m j)
     (let* ((e (car j)) (to (cdr j))
            (os (keep (lambda (o) (memv e (map car (object-end-points o)))) (sketch-objects m)))
            (used (lambda (i) (memv i (drawn-point-ids m))))
            (any* (lambda (f l) (pair? (keep f l)))))
       ;; Only a free end joins; one already holding something stays as it is.
       (if (or (null? os) (eqv? e to) (memv to (object-points (car os)))
               (any* (lambda (c) (memv e (constraint-points c))) (sketch-constraints m))
               (> (length (keep (lambda (o) (memv e (object-points o))) (sketch-objects m))) 1)
               (memv e (mapcat line-ids (sketch-lines m)))
               (memv e (mapcat arc-ids (sketch-arcs m)))
               (memv e (mapcat cdr (sketch-cornus m)))
               (not (used to)))
           m
           (let* ((o (car os))
                  (i (let loop ((l (object-end-points o)) (i 0))
                       (if (eqv? (caar l) e) i (loop (cdr l) (+ i 1)))))
                  (o1 (cons 'object (cons (object-id o)
                                          (map (lambda (x)
                                                 (if (and (pair? x) (eq? (car x) 'points))
                                                     (cons 'points (map (lambda (p) (if (eqv? p e) to p)) (cdr x)))
                                                     x))
                                               (cddr o)))))
                  (m1 (set-sketch-node m (map (lambda (x) (if (eq? x o) o1 x)) (sketch-of m))))
                  (m2 (replace-sketch m1 (keep (lambda (p) (not (eqv? (car p) e))) (sketch-points m1))
                                      (sketch-constraints m1)))
                  (pieces (track-pieces m2))
                  (stub (keep (lambda (p) (equal? (piece-key p) (list 'stub (list (object-id o) i))))
                              pieces)))
             (if (pair? stub) (join-at m2 pieces (car stub) to) m2)))))
   m joins))

(define (move-objects-only m ids dx dy turn pivot)
  (let* ((m1 (ensure-sketch m))
         (objs (map (lambda (id) (find-object m1 id)) ids))
         (points (sketch-points m1))
         (xy (lambda (i) (cdr (point-ref points i))))
         (owner (lambda (pid) (let loop ((l objs))
                                (cond ((null? l) #f)
                                      ((memv pid (object-points (car l))) (car l))
                                      (else (loop (cdr l)))))))
         (held (mapcat object-points objs))
         (moved (map (lambda (p)
                       (let ((o (owner (car p))))
                         (if o
                             (let* ((origin (if pivot pivot (xy (car (object-points o)))))
                                    (rel (list (- (cadr p) (car origin)) (- (caddr p) (cadr origin))))
                                    (w (world (list (+ (car origin) dx) (+ (cadr origin) dy)) turn rel)))
                               (cons (car p) w))
                             p)))
                     points)))
    (solved-sketch m1 moved (sketch-constraints m1) held)))

(define (find-object m id)
  (let ((f (keep (lambda (o) (eqv? (object-id o) id)) (sketch-objects m))))
    (when (null? f) (rj-error "no object ~a" id))
    (car f)))

;; Takes an object away, with its points except those something else uses,
;; and the constraints on the points that go.
(define (delete-object m id)
  (let* ((m1 (ensure-sketch m))
         (o (find-object m1 id))
         (m2 (set-sketch-node
              m1 (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'object) (eqv? (cadr x) id))))
                       (sketch-of m1)))))
    (sync-outlines
     (without-entity m2 (cons 'object (object-points o)) (sketch-lines m2) (sketch-arcs m2)))))

;; The item mirroring an object: a turnout, its ends linked to the track joined
;; at them, or for a structure, which has no ends, a drawing.
(define (object-item o id xy joined)
  (let* ((place (object-place o xy))
         (ends (map (lambda (e ep i)
                      (append (list 'end (cons 'pos (xy (car ep)))
                                    (list 'angle (tidy-angle (+ (cadr place) (value e 'angle)))))
                              (let ((to (joined (car ep) i))) (if to (list (list 'to to)) '()))))
                    (object-ends o) (object-end-points o) (iota (length (object-ends o))))))
    (append (list (if (null? ends) 'drawing 'turnout)
                  (list 'id id) (list 'sketch 'object (object-id o))
                  (cons 'title (args o 'title))
                  (cons 'origin (car place)) (list 'angle (cadr place)))
            ends
            (entries o 'path)
            (keep (lambda (e) (and (pair? e) (memq (car e) '(geometry from scale)))) (cdr o)))))

;;; --- track in the sketch ------------------------------------------------------
;;;
;;; Track drawn in the sketch is a line or arc marked track, or a Cornu curve
;;; between two points. Its ends are sketch points, so constraints place it, and
;;; pieces sharing a point are joined there. Each piece is mirrored by an item
;;; in a section, holding (sketch line id), (sketch arc id) or (sketch cornu id),
;;; so that checks, drawing and export read all track the same way. sync-track
;;; rewrites those items whenever the sketch changes, as outlines are.

;; (kind tag id a b centre) for each piece: kind is the item it becomes, tag the
;; sketch entry it comes from, and centre #f except for a curve.
(define (track-pieces m)
  (append
   (map (lambda (l) (list 'straight 'line (car l) (cadr l) (caddr l) #f))
        (keep track-line? (sketch-lines m)))
   (map (lambda (a) (list 'curve 'arc (car a) (caddr a) (cadddr a) (cadr a)))
        (keep track-arc? (sketch-arcs m)))
   ;; A Cornu piece carries its entries' rest: how its free ends leave.
   (map (lambda (c) (list 'cornu 'cornu (car c) (cadr c) (caddr c) #f (cdddr c)))
        (sort (sketch-cornus m) (lambda (a b) (< (car a) (car b)))))
   (object-stubs m)))

(define (piece-kind p) (car p))
(define (piece-key p) (list (cadr p) (caddr p)))
(define (piece-a p) (list-ref p 3))
(define (piece-b p) (list-ref p 4))
(define (piece-centre p) (list-ref p 5))

;; The pieces other than this one with an end at point id.
(define (pieces-at pieces id self)
  (keep (lambda (p) (and (not (eq? p self))
                         (or (eqv? (piece-a p) id) (eqv? (piece-b p) id))))
        pieces))

;; Compass heading out of a straight or curve at its end id, away from the piece.
(define (piece-out-angle p id xy)
  (let ((pa (xy (piece-a p))) (pb (xy (piece-b p))))
    (case (piece-kind p)
      ((straight) (wrap-angle (if (eqv? id (piece-a p)) (bearing pb pa) (bearing pa pb))))
      ((curve)
       ;; Anticlockwise from a to b: out of a is clockwise, out of b anticlockwise.
       (let* ((c (xy (piece-centre p)))
              (at (if (eqv? id (piece-a p)) pa pb))
              (r (bearing c at)))
         (wrap-angle (if (eqv? id (piece-a p)) (+ r 90.0) (- r 90.0)))))
      (else #f))))

;; How a new track leaves point id, from the one straight or curve ending there:
;; (travel radius cx cy), or #f if there is not exactly one. Where several meet,
;; as where a turnout leaves a track, toward is the compass heading the new
;; track is going, and the lead is the one that carries on that way.
(define (track-lead pieces id xy self #!optional toward)
  (let* ((all (pieces-at pieces id self))
         (f (if (and toward (> (length all) 1))
                (let ((ok (keep (lambda (p) (memq (piece-kind p) '(straight curve))) all)))
                  (if (null? ok)
                      '()
                      (list (closest-heading ok id xy toward))))
                all)))
    (and (= (length f) 1)
         (memq (piece-kind (car f)) '(straight curve))
         (let ((p (car f)))
           (cons (piece-out-angle p id xy)
                 (if (eq? (piece-kind p) 'curve)
                     (cons (dist (xy (piece-centre p)) (xy id))
                           (xy (piece-centre p)))
                     (list 0.0 0.0 0.0)))))))

;; How new track leaves point id: as track-lead, or else carrying on from the
;; end of the one Cornu curve ending there, with that end's heading and
;; curvature as last shaped. The curve then takes its shape from the new track.
(define (new-track-lead m id xy #!optional toward pieces)
  (let ((pieces (or pieces (track-pieces m))))
    (or (track-lead pieces id xy #f toward)
        (let ((f (pieces-at pieces id #f)))
          (and (= (length f) 1)
               (eq? (piece-kind (car f)) 'cornu)
               (let* ((key (piece-key (car f)))
                      (at (xy id))
                      (ends (mapcat (lambda (x) (entries x 'end))
                                    (keep (lambda (x)
                                            (let ((s (args x 'sketch)))
                                              (and (>= (length s) 2)
                                                   (equal? (take-n s 2) key))))
                                          (all-track m))))
                      (e (keep (lambda (e) (< (dist (args e 'pos) at) 1e-6)) ends)))
                 (and (pair? e)
                      (cddr (end->solver (car e))))))))))

;; The piece among ps whose heading out of point id is nearest to angle.
(define (closest-heading ps id xy angle)
  (let loop ((l (cdr ps)) (best (car ps))
             (bd (angle-apart (piece-out-angle (car ps) id xy) angle)))
    (if (null? l)
        best
        (let ((d (angle-apart (piece-out-angle (car l) id xy) angle)))
          (if (< d bd) (loop (cdr l) (car l) d) (loop (cdr l) best bd))))))

;; How far apart two compass headings are, 0 to 180.
(define (angle-apart a b)
  (let ((d (wrap-angle (- a b)))) (if (> d 180.0) (- 360.0 d) d)))

;; Solver end specs for a Cornu piece, taking heading and curvature from what it
;; joins, with the same free-end rule as flex track.
;; Where a Cornu curve meets only another, older Cornu curve, it carries on from
;; that one's end, whose specs are in solved as ((id spec-a spec-b) ...); the
;; older one is shaped first and treats the joint as free.
(define (cornu-piece-specs pieces p xy #!optional (solved '()))
  (let ((anchor (lambda (id)
                  (let* ((other (if (eqv? id (piece-a p)) (piece-b p) (piece-a p)))
                         (l (or (track-lead pieces id xy p (bearing (xy id) (xy other)))
                                (cornu-lead pieces id p solved)
                                (free-lead p id xy))))
                    (if l
                        (cons (xy id) l)
                        (list (xy id) #f 0.0 0.0 0.0))))))
    (anchor-specs (anchor (piece-a p)) (anchor (piece-b p)))))

;; How a free end of a Cornu piece leaves, where it was given one, as
;; (free-a heading radius) or (free-b ...) in its sketch entry: the heading a
;; compass bearing into the curve, the radius signed, positive curving left
;; and 0 straight. As (travel radius cx cy), or #f.
(define (free-lead p id xy)
  (let* ((rest (if (> (length p) 6) (list-ref p 6) '()))
         (key (cond ((eqv? id (piece-a p)) 'free-a) ((eqv? id (piece-b p)) 'free-b) (else #f)))
         (f (and key (assq key (keep pair? rest)))))
    (and f (= (length f) 3)
         (let* ((t (cadr f)) (r (caddr f)) (at (xy id))
                (left (list (- (cos (rad t))) (sin (rad t)))))
           (if (< (abs r) 1e-9)
               (list (exact->inexact t) 0.0 0.0 0.0)
               (list (exact->inexact t) (abs r)
                     (+ (car at) (* r (car left))) (+ (cadr at) (* r (cadr left)))))))))

;; (travel radius cx cy) out of the one older Cornu curve ending at point id.
;; A solver spec's angle already points away from its curve.
(define (cornu-lead pieces id self solved)
  (let ((f (pieces-at pieces id self)))
    (and (= (length f) 1)
         (eq? (piece-kind (car f)) 'cornu)
         (< (caddr (car f)) (caddr self))
         (let ((sp (assv (caddr (car f)) solved)))
           (and sp
                (let ((spec (if (eqv? id (piece-a (car f))) (cadr sp) (caddr sp))))
                  (cddr spec)))))))

;; Each point a new track could carry on from, as (id travel-angle).
(define (track-leads m)
  (let* ((pieces (track-pieces m))
         (points (sketch-points m))
         (xy (lambda (i) (cdr (point-ref points i))))
         ;; An object's ends lead on; the handles inside it do not.
         (ends (mapcat (lambda (p) (if (stub? p) (list (piece-b p)) (list (piece-a p) (piece-b p))))
                       pieces)))
    (let loop ((l ends) (out '()))
      (cond ((null? l) (reverse out))
            ((assv (car l) out) (loop (cdr l) out))
            (else
             (let ((lead (new-track-lead m (car l) xy #f pieces)))
               (loop (cdr l)
                     (if lead (cons (list (car l) (car lead)) out) out))))))))

(define (same-specs? a b)
  (and (= (length a) (length b))
       (let loop ((a a) (b b))
         (or (null? a)
             (and (< (abs (- (car a) (car b))) 1e-9) (loop (cdr a) (cdr b)))))))

;;; Track is cut where it crosses a joint between sections, since each section
;;; is built separately. The cut is made only in the items: the sketch keeps the
;;; piece whole, so the cut follows when the joint or the track moves. The first
;;; part of a piece is (sketch line 4) and later ones (sketch line 4 1) and so on.

(define (sketch-item? x) (and (track? x) (entry x 'sketch) #t))

;; Items the sketch makes: its track, and the drawings of structures placed.
(define (synced-item? x)
  (and (pair? x) (list? x) (memq (car x) '(straight curve cornu turnout drawing))
       (entry x 'sketch) #t))
(define (synced-items m)
  (mapcat (lambda (s) (keep synced-item? (cdr s))) (module-sections m)))

(define (endplate-point-ids m)
  (mapcat (lambda (e) (if (entry e 'point) (args e 'point) '()))
          (module-endplates m)))

(define (item-geometry-points item)
  (let ((g (args item 'geometry)))
    (if (and (pair? g) (eq? (caar g) 'track-polyline)) (cdar g) '())))

(define (path-length pts)
  (if (or (null? pts) (null? (cdr pts)))
      0.0
      (+ (dist (car pts) (cadr pts)) (path-length (cdr pts)))))

(define (point-along a b u)
  (list (+ (car a) (* u (- (car b) (car a))))
        (+ (cadr a) (* u (- (cadr b) (cadr a))))))

(define (joint-lines m)
  (keep (lambda (l) (>= (length l) 2))
        (map (lambda (j) (args j 'line)) (entries m 'joint))))

;; Where segment a b crosses the polyline j.
(define (segment-hits a b j)
  (if (null? (cdr j))
      '()
      (let ((q (segment-crossing a b (car j) (cadr j))))
        (if q (cons q (segment-hits a b (cdr j))) (segment-hits a b (cdr j))))))

;; Distances along pts at which it crosses a joint, ascending. Crossings at its
;; ends are left out, since an end there is cut already.
(define (polyline-cuts pts joints)
  (let ((total (path-length pts)))
    (let loop ((l pts) (s 0.0) (found '()))
      (if (or (null? l) (null? (cdr l)))
          (let pick ((f (sort found <)) (out '()))
            (cond ((null? f) (reverse out))
                  ((or (< (car f) near) (> (car f) (- total near))
                       (and (pair? out) (< (- (car f) (car out)) near)))
                   (pick (cdr f) out))
                  (else (pick (cdr f) (cons (car f) out)))))
          (let ((a (car l)) (b (cadr l)))
            (loop (cdr l) (+ s (dist a b))
                  (append (map (lambda (q) (+ s (dist a q)))
                               (mapcat (lambda (j) (segment-hits a b j)) joints))
                          found)))))))

;; The polyline cut at each distance in cuts: a list of polylines.
(define (split-polyline pts cuts)
  (let ((add (lambda (p cur) (if (< (dist p (car cur)) 1e-9) cur (cons p cur)))))
    (let loop ((l pts) (s 0.0) (cuts cuts) (cur (list (car pts))) (out '()))
      (if (null? (cdr l))
          (reverse (cons (reverse cur) out))
          (let* ((a (car l)) (b (cadr l)) (len (dist a b)))
            (if (and (pair? cuts) (<= (car cuts) (+ s len)) (> len 1e-12))
                (let ((q (point-along a b (/ (- (car cuts) s) len))))
                  (loop l s (cdr cuts) (list q) (cons (reverse (add q cur)) out)))
                (loop (cdr l) (+ s len) cuts (add b cur) out)))))))

(define (polyline-middle pts)
  (let ((half (/ (path-length pts) 2.0)))
    (let loop ((l pts) (s 0.0))
      (if (null? (cdr l))
          (car l)
          (let ((len (dist (car l) (cadr l))))
            (if (and (>= (+ s len) half) (> len 0.0))
                (point-along (car l) (cadr l) (/ (- half s) len))
                (loop (cdr l) (+ s len))))))))

(define (last-of l) (if (null? (cdr l)) (car l) (last-of (cdr l))))

(define (circumcentre a b c)
  (let* ((ax (car a)) (ay (cadr a)) (bx (car b)) (by (cadr b))
         (cx (car c)) (cy (cadr c))
         (d (* 2.0 (+ (* ax (- by cy)) (* bx (- cy ay)) (* cx (- ay by))))))
    (and (> (abs d) 1e-12)
         (let ((a2 (+ (* ax ax) (* ay ay))) (b2 (+ (* bx bx) (* by by)))
               (c2 (+ (* cx cx) (* cy cy))))
           (list (/ (+ (* a2 (- by cy)) (* b2 (- cy ay)) (* c2 (- ay by))) d)
                 (/ (+ (* a2 (- cx bx)) (* b2 (- ax cx)) (* c2 (- bx ax))) d))))))

;; A Cornu curve's solver spec where it is cut, out of the part whose polyline
;; is pts, at its start if start? is true. The radius is taken from the nearest
;; polyline points, which is close enough for an end that joins its own twin.
(define (cut-cornu-spec pts start?)
  (let* ((l (if start? pts (reverse pts)))
         (p (car l))
         (angle (wrap-angle (bearing (cadr l) p)))
         (near3 (and (>= (length l) 4) (list (cadr l) (caddr l) (cadddr l))))
         (c (and near3 (apply circumcentre near3)))
         (r (and c (dist c p))))
    (if (and r (< r 1e4))
        (list (car p) (cadr p) angle r (car c) (cadr c))
        (list (car p) (cadr p) angle 0.0 0.0 0.0))))

;; Compass heading out of a straight or curve part at its start or end.
(define (part-out-angle kind centre pts start?)
  (let ((p (if start? (car pts) (last-of pts))))
    (wrap-angle
     (if (eq? kind 'curve)
         (if start? (+ (bearing centre p) 90.0) (- (bearing centre p) 90.0))
         (if start? (bearing (cadr pts) p) (bearing (car (reverse (cdr (reverse pts)))) p))))))

;; One end of a piece's item. Anything else an end held, such as elevation, stays.
(define (piece-end old pos angle to)
  (let* ((e (set-entry (set-entry (or old (list 'end (list 'pos 0.0 0.0)
                                                 (list 'angle 0.0)))
                                  'pos (car pos) (cadr pos))
                       'angle angle)))
    (if to (set-entry e 'to to) (remove-entries e 'to))))

(define (part-key p i) (if (= i 0) (piece-key p) (append (piece-key p) (list i))))

(define (part-index x)
  (let ((s (args x 'sketch))) (if (= (length s) 3) (caddr s) 0)))

;; The old items of one piece, in order.
(define (old-parts olds p)
  (sort (keep (lambda (x) (let ((s (args x 'sketch)))
                            (and (>= (length s) 2) (equal? (take-n s 2) (piece-key p)))))
              olds)
        (lambda (a b) (< (part-index a) (part-index b)))))

;; A piece's whole path from a to b, as (polyline specs geometry?) where specs
;; are a Cornu curve's end specs and geometry? says it has a solved shape. A
;; Cornu curve keeps its old shape when its end specs have not changed.
(define (piece-path pieces p xy olds #!optional (solved '()))
  (let ((pa (xy (piece-a p))) (pb (xy (piece-b p))))
    (case (piece-kind p)
      ((straight) (list (list pa pb) #f #f))
      ((curve)
       (list (append (list pa) (arc-points (xy (piece-centre p)) pa pb) (list pb)) #f #f))
      (else
       (let* ((specs (cornu-piece-specs pieces p xy solved))
              (old (old-parts olds p))
              (old-ends (and (pair? old) (entries (car old) 'end)))
              (last-ends (and (pair? old) (entries (last-of old) 'end)))
              (old-geom (and (pair? old)
                             (null? (keep (lambda (x) (not (entry x (quote geometry)))) old))
                             (let join ((l old))
                               (if (null? l)
                                   '()
                                   (let ((g (item-geometry-points (car l))))
                                     (if (eq? l old)
                                         (append g (join (cdr l)))
                                         (append (cdr g) (join (cdr l)))))))))
              (keep-shape (and old-geom (= (length old-ends) 2) (= (length last-ends) 2)
                               (same-specs? (car specs) (end->solver (car old-ends)))
                               (same-specs? (cadr specs) (end->solver (cadr last-ends)))))
              (sol (and (not keep-shape) (cornu-solve (car specs) (cadr specs)))))
         (cond (keep-shape (list old-geom specs #t))
               (sol (list (flat-polyline sol) specs #t))
               ;; With no easement that fits, it shows as a straight chord.
               (else (list (list pa pb) specs #f))))))))

;; Every piece's path, in order. Cornu curves come in order of id, so one that
;; carries on from an older one finds that one already shaped.
(define (piece-paths pieces xy olds)
  (let loop ((l pieces) (solved '()) (out '()))
    (if (null? l)
        (reverse out)
        (let* ((p (car l))
               (path (piece-path pieces p xy olds solved)))
          (loop (cdr l)
                (if (and (eq? (piece-kind p) 'cornu) (cadr path))
                    (cons (list (caddr p) (car (cadr path)) (cadr (cadr path))) solved)
                    solved)
                (cons path out))))))

;; The polylines of a piece's parts, cut at the joints.
(define (piece-parts p path xy joints)
  (let ((parts (split-polyline (car path) (polyline-cuts (car path) joints))))
    (if (eq? (piece-kind p) 'curve)
        ;; Cuts found on the arc's chords are moved onto the arc.
        (let ((c (xy (piece-centre p))) (a (xy (piece-a p))))
          (map (lambda (pts)
                 (append (list (on-circle c a (car pts)))
                         (reverse (cdr (reverse (cdr pts))))
                         (list (on-circle c a (last-of pts)))))
               parts))
        parts)))

;; The item for part i of n of a piece, whose polyline is pts. to-start and
;; to-end are the ids its ends join, or #f.
(define (part-item p i n pts path xy id old to-start to-end)
  (let* ((old-ends (if old (entries old 'end) '()))
         (old-end (lambda (k) (and (> (length old-ends) k) (list-ref old-ends k))))
         (base (remove-entries
                (remove-entries
                 (or old (list (piece-kind p) (list 'id id) (cons 'sketch (part-key p i))))
                 'end)
                'geometry))
         (kind (piece-kind p)))
    (case kind
      ((straight curve)
       (let* ((c (and (eq? kind 'curve) (xy (piece-centre p))))
              (ea (piece-end (old-end 0) (car pts)
                             (part-out-angle kind c pts #t) to-start))
              (eb (piece-end (old-end 1) (last-of pts)
                             (part-out-angle kind c pts #f) to-end))
              (item (append base (list ea eb))))
         (if c
             (set-entry (set-entry item 'center (car c) (cadr c))
                        'radius (dist c (car pts)))
             item)))
      (else
       (let* ((specs (cadr path))
              (sa (if (= i 0) (car specs) (cut-cornu-spec pts #t)))
              (sb (if (= i (- n 1)) (cadr specs) (cut-cornu-spec pts #f)))
              (end (lambda (k spec to)
                     (let ((e (spec->end (or (old-end k)
                                             (list 'end (list 'pos 0.0 0.0)
                                                   (list 'angle 0.0)))
                                         spec)))
                       (if to (set-entry e 'to to) (remove-entries e 'to))))))
         (append base (list (end 0 sa to-start) (end 1 sb to-end))
                 (if (caddr path)
                     (list (list 'geometry (cons 'track-polyline pts)))
                     '())))))))

;; Rewrites every sketch item from the sketch, and the endplates standing on it.
(define (sync-track m)
  (let* ((all-pieces (if (sketch-of m) (track-pieces m) '()))
         ;; Objects' end stubs are looked at, but made into no items of their own.
         (pieces (keep (lambda (p) (not (stub? p))) all-pieces))
         (objects (sketch-objects m))
         (olds (synced-items m)))
    (if (and (null? all-pieces) (null? olds) (null? objects) (null? (endplate-point-ids m)))
        m
        (let* ((points (sketch-points m))
               (xy (lambda (id) (cdr (point-ref points id))))
               (joints (joint-lines m))
               (paths (let ((all (piece-paths all-pieces xy olds)))
                        (let loop ((p all-pieces) (a all))
                          (cond ((null? p) '())
                                ((stub? (car p)) (loop (cdr p) (cdr a)))
                                (else (cons (car a) (loop (cdr p) (cdr a))))))))
               (polys (section-polygons m))
               (cuts (map (lambda (p path) (piece-parts p path xy joints)) pieces paths))
               (olds-by-key (map (lambda (x) (cons (args x 'sketch) x)) olds))
               (old-of (lambda (key)
                         (let ((f (assoc key olds-by-key))) (and f (cdr f)))))
               (next (next-track-id m))
               ;; ((key . id) ...) for every part of every piece.
               (ids (mapcat
                     (lambda (p parts)
                       (let loop ((i 0) (l parts))
                         (if (null? l)
                             '()
                             (let* ((key (part-key p i)) (o (old-of key)))
                               (cons (cons key
                                           (if o
                                               (value o 'id)
                                               (begin (set! next (+ next 1)) (- next 1))))
                                     (loop (+ i 1) (cdr l)))))))
                     pieces cuts))
               (object-ids (map (lambda (o)
                                  (let ((old (old-of (list 'object (object-id o)))))
                                    (cons (object-id o)
                                          (if old
                                              (value old 'id)
                                              (begin (set! next (+ next 1)) (- next 1))))))
                                objects))
               (id-of (lambda (p i)
                        (if (stub? p)
                            (cdr (assv (car (caddr p)) object-ids))
                            (cdr (assoc (part-key p i) ids)))))
               (count-of (lambda (p)
                           (let loop ((l pieces) (c cuts))
                             (if (null? l) 1
                             (if (eq? (car l) p) (length (car c)) (loop (cdr l) (cdr c)))))))
               ;; The part of the other piece meeting this one at point pt.
               (part-at (lambda (pt f)
                          (id-of f (if (eqv? pt (piece-a f)) 0 (- (count-of f) 1)))))
               (joined (lambda (pt p)
                         (let ((f (pieces-at all-pieces pt p)))
                           (and (= (length f) 1) (part-at pt (car f))))))
               ;; (section . item) for every part.
               (placed
                (append
                (mapcat
                 (lambda (p path parts)
                   (let ((n (length parts)))
                     (let loop ((i 0) (l parts))
                       (if (null? l)
                           '()
                           (let ((item (part-item
                                        p i n (car l) path xy (id-of p i)
                                        (old-of (part-key p i))
                                        (if (= i 0) (joined (piece-a p) p) (id-of p (- i 1)))
                                        (if (= i (- n 1)) (joined (piece-b p) p) (id-of p (+ i 1))))))
                             (cons (cons (section-at m (polyline-middle (car l)) polys) item)
                                   (loop (+ i 1) (cdr l))))))))
                 pieces paths cuts)
                (map (lambda (o)
                       (let* ((stubs (keep (lambda (p) (and (stub? p) (eqv? (car (caddr p)) (object-id o))))
                                           all-pieces))
                              (item (object-item o (cdr (assv (object-id o) object-ids)) xy
                                                 (lambda (pt i) (joined pt (list-ref stubs i)))))
                              (ends (map (lambda (e) (args e 'pos)) (entries item 'end)))
                              (n (exact->inexact (length ends)))
                              (mid (if (null? ends)
                                       (args item 'origin)
                                       (list (/ (apply + (map car ends)) n) (/ (apply + (map cadr ends)) n)))))
                         (cons (section-at m mid polys) item)))
                     objects)))
               (placed-by-key (map (lambda (h) (cons (args (cdr h) 'sketch) h)) placed))
               (home-of (lambda (x)
                          (let ((f (assoc (args x 'sketch) placed-by-key))) (and f (cdr f)))))
               ;; Items stay in place within their section; others move or arrive.
               (m1 (replace-entries
                    m 'section
                    (lambda (s)
                      (let ((name (value s 'name)))
                        (let loop ((l s))
                          (cond ((null? l) '())
                                ((synced-item? (car l))
                                 (let ((h (home-of (car l))))
                                   (if (and h (equal? (car h) name))
                                       (cons (cdr h) (loop (cdr l)))
                                       (loop (cdr l)))))
                                (else (cons (car l) (loop (cdr l))))))))))
               (kept (map (lambda (x) (args x 'sketch))
                          (synced-items m1)))
               (m2 (let loop ((l placed) (m m1))
                     (cond ((null? l) m)
                           ((member (args (cdar l) 'sketch) kept) (loop (cdr l) m))
                           (else (loop (cdr l) (add-track m (caar l) (cdar l))))))))
          (replace-entries
           m2 'endplate
           (lambda (e)
             ;; One standing on several points, one for each track, sits
             ;; midway between them, square to the first.
             (if (entry e 'point)
                 (let* ((pts (args e 'point))
                        (pt (car pts))
                        (n (exact->inexact (length pts)))
                        (mid (list (/ (apply + (map (lambda (p) (car (xy p))) pts)) n)
                                   (/ (apply + (map (lambda (p) (cadr (xy p))) pts)) n)))
                        (at (pieces-at all-pieces pt #f))
                        (lead (and (pair? at)
                                   (memq (piece-kind (car at)) '(straight curve))
                                   (car at)))
                        (e1 (set-entry e 'pos (car mid) (cadr mid)))
                        (e2 (if lead
                                (set-entry e1 'angle (piece-out-angle lead pt xy))
                                e1)))
                   (append (remove-entries e2 'track)
                           (mapcat (lambda (p)
                                     (map (lambda (x) (list 'track (part-at p x)))
                                          (pieces-at all-pieces p #f)))
                                   pts)))
                 e)))))))

;;; --- turnouts and crossings, as found ---------------------------------------
;;;
;;; A turnout is three or more track ends meeting tangentially at a point: one
;;; leading in, the rest leaving the same way. Its frog is where two routes'
;;; centerlines are one gauge apart, so straight and curved frogs need no special
;;; case, and the frog number is the cotangent of the angle between them there.
;;; Two tracks crossing away from their ends are a crossing.

;; Track gauge in inches, from the module's scale. Free-moN is N scale.
(define (scale-gauge m)
  (let* ((s (value m 'scale "N"))
         (mm (cond ((member s '("N" "n")) 9.0)
                   ((member s '("HO" "ho" "OO" "oo")) 16.5)
                   ((member s '("TT" "tt")) 12.0)
                   ((member s '("S" "s")) 22.43)
                   ((member s '("O" "o")) 32.0)
                   ((member s '("Z" "z")) 6.5)
                   (else 9.0))))
    (/ mm 25.4)))

;; How many times full size the module's scale is smaller.
(define (scale-ratio m)
  (let ((s (value m 'scale "N")))
    (cond ((member s '("N" "n")) 160.0)
          ((member s '("HO" "ho")) 87.1)
          ((member s '("OO" "oo")) 76.2)
          ((member s '("TT" "tt")) 120.0)
          ((member s '("S" "s")) 64.0)
          ((member s '("O" "o")) 48.0)
          ((member s '("Z" "z")) 220.0)
          (else 160.0))))

;; The point s along a polyline and the compass heading of the way it runs there,
;; or #f past its end.
(define (walk-to pts s)
  (let loop ((l pts) (s s))
    (if (null? (cdr l))
        #f
        (let ((len (dist (car l) (cadr l))))
          (if (and (<= s len) (> len 0.0))
              (list (point-along (car l) (cadr l) (/ s len)) (bearing (car l) (cadr l)))
              (loop (cdr l) (- s len)))))))

;; (distance foot heading last?) from p to the nearest point of a polyline;
;; last? is true when that is the polyline's far end, where it simply stops.
;; Called often while frogs are found, so it builds a result only at the end.
(define (nearest-on pts p)
  (let ((px (car p)) (py (cadr p)))
    (let loop ((l pts) (best-d2 #f) (ba #f) (bb #f) (bu 0.0) (blast #f))
      (if (null? (cdr l))
          (let ((f (point-along ba bb bu)))
            (list (dist f p) f (bearing ba bb) blast))
          (let* ((a (car l)) (b (cadr l))
                 (ax (car a)) (ay (cadr a))
                 (dx (- (car b) ax)) (dy (- (cadr b) ay))
                 (ll (+ (* dx dx) (* dy dy)))
                 (u (if (> ll 0.0)
                        (max 0.0 (min 1.0 (/ (+ (* (- px ax) dx) (* (- py ay) dy)) ll)))
                        0.0))
                 (fx (- (+ ax (* u dx)) px)) (fy (- (+ ay (* u dy)) py))
                 (d2 (+ (* fx fx) (* fy fy))))
            (if (or (not best-d2) (< d2 best-d2))
                (loop (cdr l) d2 a b u (and (null? (cddr l)) (>= u 1.0)))
                (loop (cdr l) best-d2 ba bb bu blast)))))))

;; The angle between two headings, as a frog or crossing angle: 0 to 90.
(define (crossing-angle a b)
  (let ((d (angle-apart a b))) (if (> d 90.0) (- 180.0 d) d)))

;; Where route b is first a gauge away from route a, walking along a: (frog angle),
;; or #f if they never part that far.
(define (frog-along a b gauge)
  (let* ((total (path-length a))
         (apart (lambda (s)
                  (let ((w (walk-to a s)))
                    (and w (let ((n (nearest-on b (car w))))
                             (and (not (cadddr n)) (list (car n) w n))))))))
    ;; Long steps first. One that passes the end of b steps back and goes
    ;; finely, so a frog close to where b stops is not missed.
    (let loop ((s 0.25) (lo 0.0) (step 0.25))
      (if (> s total)
          (if (> step 0.05) (loop (+ lo 0.05) lo 0.05) #f)
          (let ((d (apart s)))
            (cond ((and (not d) (> step 0.05)) (loop (+ lo 0.05) lo 0.05))
                  ((not d) #f)
                  ((< (car d) gauge) (loop (+ s step) s step))
                  (else
                   ;; Narrow it down between the last step inside and this one.
                   (let narrow ((lo lo) (hi s) (i 0))
                     (if (= i 24)
                         (let* ((d (apart hi)) (w (cadr d)) (n (caddr d)))
                           (list (point-along (car w) (cadr n) 0.5)
                                 (crossing-angle (cadr w) (caddr n))))
                         (let* ((mid (/ (+ lo hi) 2.0)) (dm (apart mid)))
                           (if (and dm (< (car dm) gauge))
                               (narrow mid hi (+ i 1))
                               (narrow lo mid (+ i 1)))))))))))))

;; frog-along, kept for the routes asked about lately, newest first: most
;; edits, and every step of a drag, leave most turnouts as they were.
(define frogs-kept 200)
(define frogs-found '())
(define (frog-found a b gauge)
  (let loop ((l frogs-found) (n 0))
    (cond ((or (null? l) (= n frogs-kept))
           (let ((f (frog-along a b gauge)))
             (set! frogs-found (cons (vector a b gauge f) (take-n frogs-found (min n (- frogs-kept 1)))))
             f))
          ((and (= gauge (vector-ref (car l) 2)) (equal? a (vector-ref (car l) 0))
                (equal? b (vector-ref (car l) 1)))
           (vector-ref (car l) 3))
          (else (loop (cdr l) (+ n 1))))))

;; A route's centerline leaving point id along piece p, carried on through
;; plain joins for up to limit inches.
(define (route-from pieces paths p id limit)
  (let loop ((p p) (id id) (out '()))
    (let* ((poly (car (cdr (assq p paths))))
           (pts (if (eqv? id (piece-a p)) poly (reverse poly)))
           (out (if (null? out) pts (append out (cdr pts))))
           (far (if (eqv? id (piece-a p)) (piece-b p) (piece-a p)))
           (next (pieces-at pieces far p)))
      (if (or (> (path-length out) limit) (not (= (length next) 1)))
          out
          (loop (car next) far out)))))

(define (pairs l)
  (if (null? l) '() (append (map (lambda (b) (list (car l) b)) (cdr l)) (pairs (cdr l)))))

;; Every turnout and crossing: (turnout points-xy frog-xy angle number) and
;; (crossing at-xy angle p q u v), p and q the two pieces, u and v how far
;; along each the crossing is, from its a end, out of 1.
(define (track-junctions m)
  (let ((pieces (if (sketch-of m) (keep (lambda (p) (not (stub? p))) (track-pieces m)) '())))
    (if (null? pieces)
        (object-crossings m '() '())
        (let* ((points (sketch-points m))
               (xy (lambda (id) (cdr (point-ref points id))))
               (olds (keep sketch-item? (all-track m)))
               ;; Curves are walked finely here: a frog angle wants better than
               ;; the few degrees between the points curves are drawn with.
               (paths (map (lambda (p path)
                             (let ()
                               (cons p (if (eq? (piece-kind p) 'curve)
                                           (cons (fine-arc (xy (piece-centre p))
                                                           (xy (piece-a p)) (xy (piece-b p)))
                                                 (cdr path))
                                           path))))
                           pieces (piece-paths pieces xy olds)))
               (gauge (scale-gauge m))
               (ends (let loop ((l (mapcat (lambda (p) (list (piece-a p) (piece-b p))) pieces))
                                (out '()))
                       (cond ((null? l) out)
                             ((memv (car l) out) (loop (cdr l) out))
                             (else (loop (cdr l) (cons (car l) out))))))
               (turnouts
                (mapcat
                 (lambda (id)
                   (let ((at (pieces-at pieces id #f)))
                     (if (< (length at) 3)
                         '()
                         (let* ((routes (map (lambda (p) (route-from pieces paths p id 60.0)) at))
                                ;; Heading out of each piece at the point, away from it.
                                (outs (map (lambda (p r)
                                             (if (memq (piece-kind p) '(straight curve))
                                                 (piece-out-angle p id xy)
                                                 (bearing (cadr r) (car r))))
                                           at routes))
                                (leads (keep (lambda (i)
                                               (let ((o (list-ref outs i)))
                                                 (every? (lambda (j)
                                                           (or (= i j)
                                                               (< (angle-apart (list-ref outs j)
                                                                               (+ o 180.0))
                                                                  1.0)))
                                                         (iota (length outs)))))
                                             (iota (length outs)))))
                           (if (not (= (length leads) 1))
                               '()
                               (let ((legs (keep (lambda (r) (not (eq? r (list-ref routes (car leads)))))
                                                 routes)))
                                 (mapcat
                                  (lambda (pr)
                                    (let* ((f1 (frog-found (car pr) (cadr pr) gauge))
                                           (f2 (frog-found (cadr pr) (car pr) gauge))
                                           (fs (keep (lambda (x) x) (list f1 f2))))
                                      (if (null? fs)
                                          '()
                                          (let* ((ang (/ (apply + (map cadr fs)) (length fs)))
                                                 (at (if (= (length fs) 2)
                                                         (point-along (car f1) (car f2) 0.5)
                                                         (car (car fs)))))
                                            (list (list 'turnout (xy id) at ang
                                                        (if (> ang 1e-6)
                                                            (/ 1.0 (tan (rad ang)))
                                                            0.0)))))))
                                  (pairs legs))))))))
                 ends))
               (crossings
                (mapcat
                 (lambda (pr)
                   (let* ((p (car pr)) (q (cadr pr))
                          (a (cadr (assq p paths))) (b (cadr (assq q paths)))
                          (shared (keep (lambda (i) (memv i (list (piece-a q) (piece-b q))))
                                        (list (piece-a p) (piece-b p)))))
                     (map (lambda (x)
                            (append x (list p q (fraction-along a (cadr x))
                                            (fraction-along b (cadr x)))))
                          (keep (lambda (x)
                                  (not (any? (lambda (i) (< (dist (cadr x) (xy i)) near)) shared)))
                                (polyline-crossings a b)))))
                 (near-pairs pieces paths))))
          (append turnouts crossings (object-crossings m pieces paths))))))

;; The pairs whose paths' boxes meet, in the order pairs gives them, each
;; path's box worked out once.
(define (near-pairs pieces paths)
  (let loop ((l (map (lambda (p path) (cons p (bbox (cadr path)))) pieces paths)) (out '()))
    (if (null? l)
        (reverse out)
        (let ((p (caar l)) (box (cdar l)))
          (loop (cdr l)
                (foldl (lambda (out q)
                         (if (boxes-touch? box (cdr q)) (cons (list p (car q)) out) out))
                       out (cdr l)))))))

;; A placed object's track as a piece, for crossings: (object object id).
(define (object-piece id) (list 'object 'object id #f #f #f))
(define (object-piece? p) (eq? (cadr p) 'object))

;; Each placed object's track, as (object-id . points), from its mirror.
(define (object-track-lines m)
  (if (not (sketch-of m))
      '()
      (mapcat (lambda (it)
                (let ((sk (args it 'sketch)))
                  (if (and (eq? (car it) 'turnout) (pair? sk) (eq? (car sk) 'object))
                      (keep-map (lambda (pl)
                                  (and (eq? (car pl) 't) (pair? (cddr pl)) (pair? (cdddr pl))
                                       (cons (cadr sk) (cddr pl))))
                                (item-polylines it))
                      '())))
              (synced-items m))))

(define (keep-map f l) (keep (lambda (x) x) (map f l)))

;; Where a placed object's track crosses sketch track or another object's,
;; as track-junctions gives crossings: (crossing at angle p q u v), an
;; object's piece by object-piece and its fraction #f. Not at an object's
;; own ends, where track joins it, nor within one object, whose routes are
;; its own; one crossing for each place, though its routes overlap there.
(define (object-crossings m pieces paths)
  (let* ((lines (object-track-lines m)))
    (if (null? lines)
        '()
        (let* ((points (sketch-points m))
               (xy (lambda (id) (cdr (point-ref points id))))
               (gauge (scale-gauge m))
               (ends (map (lambda (o) (cons (object-id o)
                                            (map (lambda (ep) (xy (car ep))) (object-end-points o))))
                          (sketch-objects m)))
               (at-end? (lambda (oid at)
                          (any? (lambda (e) (< (dist e at) (* 0.5 gauge)))
                                (let ((f (assv oid ends))) (if f (cdr f) '())))))
               (found
                (append
                 ;; Against sketch track.
                 (mapcat (lambda (l)
                           (mapcat (lambda (pp)
                                     (let ((p (car pp)) (b (cadr pp)))
                                       (if (not (boxes-meet? (cdr l) b))
                                           '()
                                           (map (lambda (x)
                                                  (append x (list (object-piece (car l)) p #f
                                                                  (fraction-along b (cadr x)))))
                                                (keep (lambda (x) (not (at-end? (car l) (cadr x))))
                                                      (polyline-crossings (cdr l) b))))))
                                   paths))
                         lines)
                 ;; Against another object's.
                 (mapcat (lambda (pr)
                           (let ((a (car pr)) (b (cadr pr)))
                             (if (or (eqv? (car a) (car b)) (not (boxes-meet? (cdr a) (cdr b))))
                                 '()
                                 (map (lambda (x)
                                        (append x (list (object-piece (car a)) (object-piece (car b)) #f #f)))
                                      (keep (lambda (x) (not (or (at-end? (car a) (cadr x))
                                                                 (at-end? (car b) (cadr x)))))
                                            (polyline-crossings (cdr a) (cdr b)))))))
                         (pairs lines)))))
          (let loop ((l found) (out '()))
            (cond ((null? l) (reverse out))
                  ((any? (lambda (o) (and (equal? (piece-key (list-ref o 3)) (piece-key (list-ref (car l) 3)))
                                          (equal? (piece-key (list-ref o 4)) (piece-key (list-ref (car l) 4)))
                                          (< (dist (cadr o) (cadr (car l))) gauge)))
                         out)
                   (loop (cdr l) out))
                  (else (loop (cdr l) (cons (car l) out)))))))))

;; The height of track at xy, fraction u along piece p, from the heights of
;; its ends. Within an object, weighted by nearness to each end: exactly
;; even along a part with two ends, and close enough for one with more.
(define (piece-height-at m h p u at)
  (if (object-piece? p)
      (let* ((o (find-object m (caddr p)))
             (points (sketch-points m))
             (eps (if o (object-end-points o) '())))
        (if (null? eps)
            0.0
            (let loop ((l eps) (sw 0.0) (sh 0.0))
              (if (null? l)
                  (/ sh sw)
                  (let ((d (dist (cdr (point-ref points (car (car l)))) at)))
                    (if (< d 1e-9)
                        (h (car (car l)))
                        (loop (cdr l) (+ sw (/ 1.0 d)) (+ sh (/ (h (car (car l))) d)))))))))
      (+ (h (piece-a p)) (* u (- (h (piece-b p)) (h (piece-a p)))))))

;; How far along polyline pts the point nearest xy lies, out of 1.
(define (fraction-along pts xy)
  (let loop ((l pts) (s 0.0) (best #f) (at 0.0))
    (if (or (null? l) (null? (cdr l)))
        (let ((total (path-length pts))) (if (> total 0.0) (/ at total) 0.0))
        (let* ((a (car l)) (b (cadr l)) (len (dist a b))
               (d (segment-distance xy a b))
               (u (if (> len 0.0)
                      (max 0.0 (min 1.0 (/ (+ (* (- (car xy) (car a)) (- (car b) (car a)))
                                              (* (- (cadr xy) (cadr a)) (- (cadr b) (cadr a))))
                                           (* len len))))
                      0.0)))
          (if (or (not best) (< d best))
              (loop (cdr l) (+ s len) d (+ s (* u len)))
              (loop (cdr l) (+ s len) best at))))))

;; Where track passes over track: (at-xy gap upper lower angle piece) for
;; each crossing whose two tracks stand apart in height, gap the railhead of
;; the upper over the lower's, upper and lower their heights, and piece the
;; upper one, as (kind tag id ...). Track crossing at
;; one height is a diamond, as before.
(define crossing-level-tolerance 0.05)  ; inches: closer is one level
(define (track-crossovers m)
  (if (null? (height-constraints m))
      '()
      (let* ((heights (car (solve-track-heights m)))
             (h (lambda (id) (let ((f (assoc id heights))) (if f (cdr f) 0.0)))))
        (filter-map*
         (lambda (j)
           (and (eq? (car j) 'crossing) (= (length j) 7)
                (let* ((hp (piece-height-at m h (list-ref j 3) (list-ref j 5) (cadr j)))
                       (hq (piece-height-at m h (list-ref j 4) (list-ref j 6) (cadr j)))
                       (gap (abs (- hp hq))))
                  (and (> gap crossing-level-tolerance)
                       (list (cadr j) gap (max hp hq) (min hp hq) (caddr j)
                             (if (> hp hq) (list-ref j 3) (list-ref j 4)))))))
         (track-junctions m)))))

;; Points around c from a to b, anticlockwise, a quarter degree apart.
(define (fine-arc c a b)
  (let* ((r (dist c a))
         (a0 (atan (- (cadr a) (cadr c)) (- (car a) (car c))))
         (sweep (circle-sweep c a b))
         (n (max 2 (inexact->exact (ceiling (/ sweep (rad 0.25)))))))
    (append
     (let loop ((i 0) (out '()))
       (if (>= i n)
           (reverse out)
           (let ((t (+ a0 (* sweep (/ i (exact->inexact n))))))
             (loop (+ i 1) (cons (list (+ (car c) (* r (cos t))) (+ (cadr c) (* r (sin t))))
                                 out)))))
     (list b))))

(define (iota n) (let loop ((i (- n 1)) (out '())) (if (< i 0) out (loop (- i 1) (cons i out)))))
(define (every? pred l) (or (null? l) (and (pred (car l)) (every? pred (cdr l)))))

(define (bbox pts)
  (list (smallest (map car pts)) (smallest (map cadr pts))
        (largest (map car pts)) (largest (map cadr pts))))

(define (boxes-meet? a b) (boxes-touch? (bbox a) (bbox b)))

(define (boxes-touch? p q)
  (and (<= (car p) (caddr q)) (<= (car q) (caddr p))
       (<= (cadr p) (cadddr q)) (<= (cadr q) (cadddr p))))

;; (crossing at angle) for each place polylines a and b cross. Curves are drawn
;; finely, so b is taken in runs of segments, each with its box, and only runs
;; whose box meets a segment of a are looked at closely.
(define (polyline-crossings a b)
  (let ((runs (polyline-runs b 16)))
    (let loop ((l a) (out '()))
      (if (null? (cdr l))
          (reverse out)
          (let* ((p (car l)) (q (cadr l))
                 (x0 (min (car p) (car q))) (x1 (max (car p) (car q)))
                 (y0 (min (cadr p) (cadr q))) (y1 (max (cadr p) (cadr q))))
            (loop
             (cdr l)
             (let runs-loop ((rs runs) (out out))
               (if (null? rs)
                   out
                   (let ((box (caar rs)))
                     (runs-loop
                      (cdr rs)
                      (if (or (> x0 (caddr box)) (> (car box) x1)
                              (> y0 (cadddr box)) (> (cadr box) y1))
                          out
                          (let inner ((k (cdar rs)) (out out))
                            (if (null? (cdr k))
                                out
                                (let ((x (segment-crossing p q (car k) (cadr k))))
                                  (inner (cdr k)
                                         (if (and x (not (any? (lambda (o) (< (dist (cadr o) x) near))
                                                               out)))
                                             (cons (list 'crossing x
                                                         (crossing-angle (bearing p q)
                                                                         (bearing (car k) (cadr k))))
                                                   out)
                                             out))))))))))))))))

;; A polyline as runs of up to n segments, each (box . points); neighbouring
;; runs share their end point.
(define (polyline-runs pts n)
  (let loop ((l pts) (out '()))
    (if (null? (cdr l))
        (reverse out)
        (let take ((k l) (i 0) (run '()))
          (if (or (= i n) (null? (cdr k)))
              (let ((run (reverse (cons (car k) run))))
                (loop k (cons (cons (bbox run) run) out)))
              (take (cdr k) (+ i 1) (cons (car k) run)))))))

;;; --- deleting a selection ---------------------------------------------------

;; Deletes several things as one edit. Each is (kind key): (constraint id),
;; (endplate name), (track id), (line id), (arc id) or (corner point-id). They
;; go in that order, and anything already gone with an earlier one is skipped,
;; as a line is when its track went first. If any cannot go, none do.
;; The ends of those of these lines, each (line id), that are edges.
(define (edge-ends m things)
  (let ((lines (sketch-lines (ensure-sketch m))))
    (dedupe (mapcat (lambda (t) (let ((l (assv (cadr t) lines))) (if (and l (edge-line? l)) (line-ids l) '())))
                    things))))

(define (delete-many m things)
  (let* ((order '(constraint endplate object track fill label line arc circle corner point))
         (unknown (keep (lambda (t) (not (memq (car t) order))) things))
         (_ (when (pair? unknown) (rj-error "cannot delete ~a" (caar unknown))))
         ;; Labels are numbered in file order, so the last goes first.
         (sorted (mapcat (lambda (k)
                           (let ((l (keep (lambda (t) (eq? (car t) k)) things)))
                             (cond ((eq? k 'label) (sort l (lambda (a b) (> (cadr a) (cadr b)))))
                                   ;; Every edge goes before what they leave is folded
                                   ;; into straight runs: a fold would make one line of
                                   ;; one still to go and its neighbour.
                                   ((eq? k 'line) (append l (list (list 'fold (edge-ends m l)))))
                                   (else l))))
                         order)))
    (let loop ((l sorted) (m m))
      (if (null? l)
          m
          (let ((kind (caar l)) (key (cadar l)))
            (loop (cdr l)
                  (case kind
                    ((constraint)
                     (if (pair? (keep (lambda (c) (eqv? (cadr c) key))
                                      (sketch-constraints (ensure-sketch m))))
                         (delete-constraint m key) m))
                    ((endplate)
                     (if (pair? (keep (lambda (e) (equal? (value e 'name) key))
                                      (module-endplates m)))
                         (delete-endplate m key) m))
                    ((object)
                     (if (pair? (keep (lambda (o) (eqv? (object-id o) key)) (sketch-objects m)))
                         (delete-object m key) m))
                    ((track)
                     (if (pair? (keep (lambda (t) (eqv? (value t 'id) key)) (all-track m)))
                         (delete-track m key) m))
                    ((line) (if (assv key (sketch-lines (ensure-sketch m))) (delete-line m key #t) m))
                    ((fold) (if (null? key) m (fold-corners m key)))
                    ((arc) (if (assv key (sketch-arcs (ensure-sketch m))) (delete-arc m key) m))
                    ((circle) (if (assv key (sketch-circles (ensure-sketch m))) (delete-circle m key) m))
                    ((fill)
                     (if (pair? (keep (lambda (f) (eqv? (cadr f) key)) (sketch-fills m)))
                         (sync-outlines (set-sketch-node m (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'fill)
                                                                                     (eqv? (cadr x) key))))
                                                                 (sketch-of m))))
                         m))
                    ((label)
                     (if (and (exact-integer? key) (< -1 key (length (entries m 'label))))
                         (let* ((target (list-ref (entries m 'label) key))
                                (m2 (keep (lambda (x) (not (eq? x target))) m)))
                           (if (eq? (car m) 'venue) m2 (sync-outlines m2)))
                         m))
                    ((corner)
                     (let ((s (keep (lambda (s) (memv key (args s 'corners)))
                                    (module-sections (ensure-sketch m)))))
                       (if (pair? s)
                           (delete-outline-vertex
                            m (value (car s) 'name)
                            (- (length (args (car s) 'corners))
                               (length (memv key (args (car s) 'corners)))))
                           m)))
                    ((point)
                     ;; Points swept up with other things stay if still used.
                     (if (assv key (sketch-points (ensure-sketch m)))
                         (delete-point m key (pair? (cdr things)))
                         m))
                    (else m))))))))

;; Deletes a point that nothing drawn uses, with the constraints on it. A
;; corner goes as corners do; one that a line, arc, curve or endplate uses says
;; so, as it goes only with that, or with quiet is left as it is.
(define (delete-point m id #!optional quiet)
  (let* ((m1 (ensure-sketch m))
         (uses (point-uses m1 id))
         (held (keep (lambda (u) (memq (car u) '(line arc cornu endplate circle object))) uses)))
    (cond ((assq 'section uses) (delete-many m1 (list (list 'corner id))))
          ((and (pair? held) quiet) m1)
          ((pair? held)
           (rj-error "point ~a belongs to ~a; it goes with that"
                     id (string-intersperse (map use-words held) ", ")))
          (else
           (sync-outlines
            (replace-sketch m1
                            (keep (lambda (p) (not (eqv? (car p) id))) (sketch-points m1))
                            (keep (lambda (c) (not (uses-point? c id)))
                                  (sketch-constraints m1))))))))

(define (use-words u)
  (case (car u)
    ((line) (sprintf "~a line ~a" (caddr u) (cadr u)))
    ((arc) (sprintf "~a arc ~a" (caddr u) (cadr u)))
    ((cornu) (sprintf "Cornu curve ~a" (cadr u)))
    ((circle) (sprintf "~a circle ~a" (caddr u) (cadr u)))
    ((endplate) (sprintf "endplate ~a" (cadr u)))
    ((object) (sprintf "placed part ~a" (cadr u)))
    (else (sprintf "~a" u))))

;;; --- module properties ----------------------------------------------------

(define (set-module-text m key text)
  (unless (memq key '(name owner subtitle))
    (rj-error "cannot edit ~a" key))
  (if (and (string=? text "") (not (eq? key 'name)))
      (remove-entries m key)
      (set-entry m key text)))

;;; --- drawings ---------------------------------------------------------------
;;;
;;; Lines and arcs of the kind drawing are pictures: a building's walls, a
;;; platform's edge. Each may carry (colour "#rrggbb") among its marks. Any
;;; area they close off can be filled, as (fill id (corners p ...) (colour c))
;;; in the sketch, the corners being the points round it. Labels are text,
;;; as a venue's are. All of them are mirrored, as track is, by a drawing item
;;; in each section they lie in, holding (sketch drawing): its shapes in the
;;; module's coordinates, so that layouts, printing, export and parts read
;;; them as any structure's.

(define default-drawing-colour "#404040")

(define (drawing-line? l) (and (memq 'drawing (cdddr l)) #t))
(define (drawing-arc? a) (and (memq 'drawing (cddddr a)) #t))

;; The colour among marks, or #f.
(define (shape-colour-of marks)
  (let ((f (keep (lambda (x) (and (pair? x) (eq? (car x) 'colour))) marks)))
    (and (pair? f) (cadar f))))

;; x with its mark key, after its first n fields, set to v; #f takes it off.
(define (with-mark x n key v)
  (append (take-n x n)
          (keep (lambda (u) (not (and (pair? u) (eq? (car u) key)))) (list-tail x n))
          (if v (list (list key v)) '())))
(define (with-colour x n colour) (with-mark x n 'colour colour))

;; The width among marks, in inches, or #f for the finest line.
(define (shape-width-of marks)
  (let ((f (keep (lambda (x) (and (pair? x) (eq? (car x) 'width))) marks)))
    (and (pair? f) (number? (cadar f)) (> (cadar f) 0) (cadar f))))

;; Circles, as (id centre point marks...): centre and a point on it.
(define (sketch-circles m) (if (sketch-of m) (map cdr (entries (sketch-of m) 'circle)) '()))
(define (circle-ids c) (list (cadr c) (caddr c)))
(define (circle-kind c) (kind-of (cdddr c)))
(define (drawing-circle? c) (and (memq 'drawing (cdddr c)) #t))

;; m with each circle, (id c p marks...), replaced by (f circle).
(define (set-circles m f)
  (if (null? (sketch-circles m))
      m
      (set-sketch-node m (map (lambda (x) (if (and (pair? x) (eq? (car x) 'circle)) (cons 'circle (f (cdr x))) x))
                              (sketch-of m)))))

(define (colour-text? c)
  (and (string? c) (= (string-length c) 7) (char=? (string-ref c 0) #\#)
       (string->number (substring c 1 7) 16) #t))

(define (sketch-fills m) (if (sketch-of m) (entries (sketch-of m) 'fill) '()))

;; Gives lines, arcs, circles, fills and labels, each (tag id), a colour, as
;; one edit; a label's id is its number.
(define (set-colour m things colour)
  (unless (colour-text? colour) (rj-error "a colour is written #rrggbb"))
  (let* ((m1 (ensure-sketch m))
         (ids (lambda (tag) (map cadr (keep (lambda (t) (eq? (car t) tag)) things))))
         (m2 (set-circles
              (rebuild-sketch m1 (sketch-points m1)
                              (map (lambda (l) (if (memv (car l) (ids 'line)) (with-colour l 3 colour) l))
                                   (sketch-lines m1))
                              (map (lambda (a) (if (memv (car a) (ids 'arc)) (with-colour a 4 colour) a))
                                   (sketch-arcs m1))
                              (sketch-constraints m1))
              (lambda (c) (if (memv (car c) (ids 'circle)) (with-colour c 3 colour) c))))
         (m3 (set-sketch-node
              m2 (map (lambda (x) (if (and (pair? x) (eq? (car x) 'fill) (memv (cadr x) (ids 'fill)))
                                      (set-entry x 'colour colour)
                                      x))
                      (sketch-of m2)))))
    (sync-outlines (change-labels m3 (ids 'label) (lambda (l) (set-entry l 'colour colour))))))

;; Gives drawing lines, arcs and circles a width in inches; 0 is the finest
;; line. Those of other kinds are drawn fine whatever they are given.
(define (set-width m things width)
  (unless (and (number? width) (>= width 0) (<= width 2.0))
    (rj-error "a width is from 0 to 2 inches"))
  (let* ((m1 (ensure-sketch m))
         (w (and (> width 0) (exact->inexact width)))
         (ids (lambda (tag) (map cadr (keep (lambda (t) (eq? (car t) tag)) things)))))
    (sync-outlines
     (set-circles
      (rebuild-sketch m1 (sketch-points m1)
                      (map (lambda (l) (if (and (memv (car l) (ids 'line)) (drawing-line? l)) (with-mark l 3 'width w) l))
                           (sketch-lines m1))
                      (map (lambda (a) (if (and (memv (car a) (ids 'arc)) (drawing-arc? a)) (with-mark a 4 'width w) a))
                           (sketch-arcs m1))
                      (sketch-constraints m1))
      (lambda (c) (if (and (memv (car c) (ids 'circle)) (drawing-circle? c)) (with-mark c 3 'width w) c))))))

;; m with the labels numbered in is replaced by (f label).
(define (change-labels m is f)
  (let ((ls (entries m 'label)))
    (for-each (lambda (i) (unless (and (exact-integer? i) (< -1 i (length ls))) (rj-error "no such label")))
              is)
    (let ((targets (map (lambda (i) (list-ref ls i)) is)))
      (map (lambda (x) (if (memq x targets) (f x) x)) m))))

;; Turns labels by degrees, anticlockwise.
(define (rotate-labels m is degrees)
  (let ((m2 (change-labels m is (lambda (l)
                                  (let ((a (wrap180 (+ (value l 'angle 0.0) degrees))))
                                    (if (< (abs a) 1e-9) (remove-entries l 'angle) (set-entry l 'angle a)))))))
    (if (eq? (car m) 'venue) m2 (sync-outlines m2))))

;; Moves labels by (dx dy).
(define (move-labels m is dx dy)
  (let ((m2 (change-labels m is (lambda (l)
                                  (let ((p (args l 'pos)))
                                    (set-entry l 'pos (tidy-coordinate (+ (car p) dx))
                                               (tidy-coordinate (+ (cadr p) dy))))))))
    (if (eq? (car m) 'venue) m2 (sync-outlines m2))))


;; Each label's place, for the window to find them by: (text x y size angle).
(define (label-places m)
  (map (lambda (l) (list (value l 'text) (car (args l 'pos)) (cadr (args l 'pos))
                         (value l 'size 1.0) (value l 'angle 0.0)))
       (entries m 'label)))

;; A circle on a centre, through a point, each (x y tol) and snapped as a
;; line's ends are; construction or drawing.
(define (add-circle m centre point kind #!optional colour width)
  (unless (memq kind '(construction drawing)) (rj-error "a circle is construction or drawing"))
  (let* ((m0 (ensure-sketch m))
         (a (place-line-end m0 (car centre) (cadr centre) (caddr centre) '()))
         (m1 (car a)) (ic (cdr a))
         (b (place-line-end m1 (car point) (cadr point) (caddr point)
                            (list (point-ref (sketch-points m1) ic))))
         (m2 (car b)) (ip (cdr b))
         (points (sketch-points m2)))
    (when (or (eqv? ic ip) (< (dist (cdr (point-ref points ic)) (cdr (point-ref points ip))) near))
      (rj-error "a circle needs some size"))
    (let ((id (+ 1 (apply max 0 (map car (sketch-circles m2)))))
          (marks (append (kind-marks kind)
                         (if (and colour (eq? kind 'drawing)) (list (list 'colour colour)) '())
                         (if (and width (> width 0) (eq? kind 'drawing)) (list (list 'width (exact->inexact width))) '()))))
      (sync-outlines (set-sketch-node m2 (append (sketch-of m2) (list (append (list 'circle id ic ip) marks))))))))

;; A circle goes with its fill, and with its points and their constraints
;; where nothing else stands on them.
(define (delete-circle m id)
  (let* ((m1 (ensure-sketch m))
         (c (assv id (sketch-circles m1))))
    (unless c (rj-error "no circle ~a" id))
    (let* ((m2 (set-sketch-node
                m1 (keep (lambda (x) (not (and (pair? x)
                                               (or (and (eq? (car x) 'circle) (eqv? (cadr x) id))
                                                   (and (eq? (car x) 'fill) (eqv? (value x 'circle #f) id))))))
                         (sketch-of m1)))))
      (sync-outlines (without-entity m2 c (sketch-lines m2) (sketch-arcs m2))))))

;; Drawing lines and arcs as edges, (tag id a b centre), as edge-list gives.
(define (drawing-edges m)
  (append (map (lambda (l) (list 'line (car l) (cadr l) (caddr l) #f))
               (keep drawing-line? (sketch-lines m)))
          (map (lambda (a) (list 'arc (car a) (caddr a) (cadddr a) (cadr a)))
               (keep drawing-arc? (sketch-arcs m)))))

;; How near a point must lie to a circle to divide it.
(define on-circle-tolerance 1e-4)

;; The ends of drawing lines and arcs lying on circle c, (id angle), by angle.
(define (points-on-circle m c ends)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
         (o (xy (cadr c))) (q (xy (caddr c))))
    (if (not (and o q))
        '()
        (let ((r (dist o q)))
          (sort (keep (lambda (x) x)
                      (map (lambda (id)
                             (let ((p (xy id)))
                               (and p (not (eqv? id (cadr c)))
                                    (< (abs (- (dist o p) r)) on-circle-tolerance)
                                    (list id (atan (- (cadr p) (cadr o)) (- (car p) (car o)))))))
                           ends))
                (lambda (a b) (< (cadr a) (cadr b))))))))

;; Drawing edges, with each drawing circle that two or more of their ends
;; lie on divided there into pieces, each anticlockwise from one point to
;; the next: (circle (cid a b) a b centre), walked as an arc is.
(define (drawing-edges-with-circles m)
  (let* ((edges (drawing-edges m))
         (ends (dedupe (mapcat (lambda (e) (list (caddr e) (cadddr e))) edges))))
    (append edges
            (mapcat (lambda (c)
                      (let ((on (map car (points-on-circle m c ends))))
                        (if (< (length on) 2)
                            '()
                            (map (lambda (a b) (list 'circle (list (car c) a b) a b (cadr c)))
                                 on (append (cdr on) (list (car on)))))))
                    (keep drawing-circle? (sketch-circles m))))))

;; A side of an area from corner a to the next, b, as a fill keeps it:
;; (line id), (arc id), or (circle id) anticlockwise round it, (circle id cw)
;; the other way.
(define (side-of key a)
  (if (eq? (car key) 'circle)
      (if (eqv? (cadr (cdr key)) a)
          (list 'circle (car (cdr key)))
          (list 'circle (car (cdr key)) 'cw))
      (list (car key) (cdr key))))

;; The areas drawing lines, arcs and circles close off, as (ring poly sides).
;; One closed off by a single circle alone is left to that circle's own fill.
(define (drawing-faces m)
  (let ((edges (drawing-edges-with-circles m)))
    (if (null? edges)
        '()
        (keep (lambda (f)
                (let ((sides (caddr f)))
                  (not (and (pair? sides)
                            (let ((c (car sides)))
                              (and (eq? (car c) 'circle)
                                   (let loop ((l sides))
                                     (or (null? l)
                                         (and (eq? (car (car l)) 'circle)
                                              (eqv? (cadr (car l)) (cadr c))
                                              (loop (cdr l)))))))))))
              (map (lambda (f)
                     (list (car f) (caddr f) (map side-of (cadr f) (car f))))
                   (car (edge-faces m edges)))))))

;; Whether a fill needs its sides to be found again: when one runs along a
;; circle, or two lines or arcs join the same corners.
(define (sides-needed? m ring sides)
  (or (pair? (keep (lambda (sd) (eq? (car sd) 'circle)) sides))
      (let ((edges (drawing-edges m)))
        (and (memq #t (map (lambda (a b)
                             (> (length (keep (lambda (e) (or (and (eqv? (caddr e) a) (eqv? (cadddr e) b))
                                                              (and (eqv? (caddr e) b) (eqv? (cadddr e) a))))
                                              edges))
                                1))
                           ring (append (cdr ring) (list (car ring)))))
             #t))))

;; Whether two rings of corners, each with the side from it to the next, go
;; the same way round the same area: a circle's side means something only
;; with the corner it starts from.
(define (same-sided? ring-a sides-a ring-b sides-b)
  (let ((a (map cons ring-a sides-a)) (b (map cons ring-b sides-b)))
    (and (= (length a) (length b))
         (let loop ((k 0) (b b))
           (and (< k (length a))
                (or (equal? a b)
                    (loop (+ k 1) (append (cdr b) (list (car b))))))))))

(define (same-ring? a b)
  (and (= (length a) (length b))
       (let loop ((l a)) (or (null? l) (and (memv (car l) b) (loop (cdr l)))))))

;; Fills the smallest area drawing lines close off around (x y) with colour.
;; One already filled takes the colour, or loses its fill if it has it.
(define (fill-at m x y colour)
  (unless (colour-text? colour) (rj-error "a colour is written #rrggbb"))
  (let* ((m1 (ensure-sketch m))
         (points (sketch-points m1))
         (xy (lambda (id) (cdr (point-ref points id))))
         ;; Each area as (what area), what being (corners p ...) or (circle id).
         (around (append
                  (map (lambda (f) (list (cons 'corners (car f)) (abs (polygon-area (cadr f)))
                                         (and (sides-needed? m1 (car f) (caddr f)) (caddr f))))
                       (keep (lambda (f) (point-in-polygon? (list x y) (cadr f))) (drawing-faces m1)))
                  (mapcat (lambda (c)
                            (let ((r (dist (xy (cadr c)) (xy (caddr c)))))
                              (if (< (dist (xy (cadr c)) (list x y)) r)
                                  (list (list (list 'circle (car c)) (* pi r r) #f))
                                  '())))
                          (keep drawing-circle? (sketch-circles m1))))))
    (when (null? around) (rj-error "No area closed off by drawing lines there to fill"))
    (let* ((best (foldl (lambda (b f) (if (< (cadr f) (cadr b)) f b)) (car around) (cdr around)))
           (what (car best))
           (sides (caddr best))
           (old (keep (lambda (f) (if (eq? (car what) 'circle)
                                      (eqv? (value f 'circle #f) (cadr what))
                                      (and (entry f 'corners) (same-ring? (args f 'corners) (cdr what))
                                           (if (entry f 'sides)
                                               (and sides (same-sided? (args f 'corners) (args f 'sides)
                                                                       (cdr what) sides))
                                               (not sides)))))
                      (sketch-fills m1)))
           (sk (sketch-of m1)))
      (sync-outlines
       (set-sketch-node
        m1
        (cond ((null? old)
               (append sk (list (append (list 'fill (+ 1 (apply max 0 (map cadr (sketch-fills m1))))
                                              what)
                                        (if sides (list (cons 'sides sides)) '())
                                        (list (list 'colour colour))))))
              ((equal? (value (car old) 'colour) colour)
               (keep (lambda (x) (not (eq? x (car old)))) sk))
              (else (map (lambda (x) (if (eq? x (car old)) (set-entry x 'colour colour) x)) sk))))))))

;; Each fill as (id colour polygon circle), the polygon following the drawing
;; lines and arcs round it, #f where they no longer close it; circle is
;; (r cx cy) for a circle's fill, else #f.
(define (fill-shapes m)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
         (edges (drawing-edges m))
         (between (lambda (a b)
                    (let ((f (keep (lambda (e) (or (and (eqv? (caddr e) a) (eqv? (cadddr e) b))
                                                   (and (eqv? (caddr e) b) (eqv? (cadddr e) a))))
                                   edges)))
                      (and (pair? f) (car f))))))
    (map (lambda (f)
           (if (entry f 'circle)
               (let ((c (assv (value f 'circle) (sketch-circles m))))
                 (if (and c (drawing-circle? c) (xy (cadr c)) (xy (caddr c)))
                     (let* ((o (xy (cadr c))) (r (dist o (xy (caddr c)))))
                       (list (cadr f) (value f 'colour default-drawing-colour)
                             (map (lambda (i) (let ((t (* i (/ pi 36.0))))
                                                (list (+ (car o) (* r (cos t))) (+ (cadr o) (* r (sin t))))))
                                  (iota 72))
                             (list r (car o) (cadr o))))
                     (list (cadr f) (value f 'colour default-drawing-colour) #f #f)))
           (if (entry f 'sides)
               (list (cadr f) (value f 'colour default-drawing-colour)
                     (sided-fill-polygon m (args f 'corners) (args f 'sides))
                     #f)
           (let* ((ring (args f 'corners))
                  (ok (and (>= (length ring) 3)
                           (let loop ((l ring))
                             (or (null? l)
                                 (and (xy (car l))
                                      (between (car l) (if (null? (cdr l)) (car ring) (cadr l)))
                                      (loop (cdr l))))))))
             (list (cadr f) (value f 'colour default-drawing-colour)
                   (and ok
                        (mapcat (lambda (a b)
                                  (let ((e (between a b)))
                                    (edge-run e (eqv? (caddr e) a) xy)))
                                ring (append (cdr ring) (list (car ring)))))
                   #f)))))
         (sketch-fills m))))

;; A fill's outline from its corners and the sides between them, or #f where
;; they no longer close it: a line or arc gone or no longer joining its
;; corners, or a corner off its circle.
(define (sided-fill-polygon m ring sides)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
         (edges (drawing-edges m))
         (run (lambda (a b sd)
                (and (xy a) (xy b)
                     (case (car sd)
                       ((circle)
                        (let ((c (assv (cadr sd) (sketch-circles m))))
                          (and c (drawing-circle? c) (xy (cadr c)) (xy (caddr c))
                               (let* ((o (xy (cadr c))) (r (dist o (xy (caddr c)))))
                                 (and (< (abs (- (dist o (xy a)) r)) on-circle-tolerance)
                                      (< (abs (- (dist o (xy b)) r)) on-circle-tolerance)
                                      (if (null? (cddr sd))
                                          (cons (xy a) (arc-points o (xy a) (xy b)))
                                          (cons (xy a) (reverse (arc-points o (xy b) (xy a))))))))))
                       (else
                        (let ((e (keep (lambda (e) (and (eq? (car e) (car sd)) (eqv? (cadr e) (cadr sd))
                                                        (or (and (eqv? (caddr e) a) (eqv? (cadddr e) b))
                                                            (and (eqv? (caddr e) b) (eqv? (cadddr e) a)))))
                                       edges)))
                          (and (pair? e) (edge-run (car e) (eqv? (caddr (car e)) a) xy))))))))
         (runs (and (>= (length ring) 2) (= (length ring) (length sides))
                    (map run ring (append (cdr ring) (list (car ring))) sides))))
    (and runs (not (memq #f runs)) (concat runs))))

;; A rectangle of four lines from corner (x0 y0) to (x1 y1), held square but
;; free to turn, of the kind given and, for drawing, the colour. The two
;; corners given snap within tol0 and tol1 as a line's ends do. The other two
;; become points already standing exactly there, and a side already drawn in
;; the same kind is not drawn again: filling the gap between two sections
;; shares their edges.
(define (add-rectangle m x0 y0 x1 y1 kind #!optional colour width (tol0 0.0) (tol1 0.0))
  (when (eq? kind 'track) (rj-error "a rectangle is not track"))
  (let* ((placed (lambda (m x y tol)
                   (place-line-end m (tidy-coordinate x) (tidy-coordinate y) tol '())))
         (r0 (placed (ensure-sketch m) x0 y0 tol0))
         (r2 (placed (car r0) x1 y1 tol1))
         (m1 (car r2))
         (points (sketch-points m1))
         (c0 (cdr (point-ref points (cdr r0))))
         (c2 (cdr (point-ref points (cdr r2))))
         (_ (when (or (< (abs (- (car c2) (car c0))) near)
                      (< (abs (- (cadr c2) (cadr c0))) near))
              (rj-error "a rectangle needs some width and height")))
         (hidden (object-hidden-ids m1))
         (standing (lambda (q)
                     (let ((l (keep (lambda (p) (and (not (memv (car p) hidden))
                                                     (< (dist q (cdr p)) 1e-6)))
                                    points)))
                       (and (pair? l) (car (car l))))))
         (c1 (list (car c2) (cadr c0)))
         (c3 (list (car c0) (cadr c2)))
         (s1 (standing c1))
         (s3 (standing c3))
         (p (new-point-id points))
         (ids (list (cdr r0) (or s1 p) (cdr r2) (or s3 (+ p 1))))
         (fresh (append (if s1 '() (list (cons p c1)))
                        (if s3 '() (list (cons (+ p 1) c3)))))
         (lines (sketch-lines m1))
         (l (+ 1 (apply max 0 (map car lines))))
         (marks (append (kind-marks kind)
                        (if (and colour (eq? kind 'drawing)) (list (list 'colour colour)) '())
                        (if (and width (> width 0) (eq? kind 'drawing)) (list (list 'width (exact->inexact width))) '())))
         (cs (sketch-constraints m1))
         (c (next-constraint-id cs))
         (side (lambda (i) (list (list-ref ids i) (list-ref ids (modulo (+ i 1) 4)))))
         (drawn? (lambda (i)
                   (let ((s (side i)))
                     (pair? (keep (lambda (l)
                                    (and (memv (car s) (list (cadr l) (caddr l)))
                                         (memv (cadr s) (list (cadr l) (caddr l)))
                                         (equal? (kind-marks (line-kind l)) (kind-marks kind))))
                                  lines)))))
         (wanted (keep (lambda (i) (not (drawn? i))) '(0 1 2 3)))
         (square (map (lambda (i) (append (list 'perpendicular) (side i) (side (+ i 1)))) '(0 1 2)))
         (with-sides
          (lambda (constraints)
            (rebuild-sketch
             m1 (append points fresh)
             (append lines (map (lambda (i) (append (list (+ l i)) (side i) marks)) wanted))
             (sketch-arcs m1)
             constraints))))
    (when (null? wanted) (rj-error "there is a rectangle there already"))
    (if (or s1 s3)
        ;; Points standing there may be held square already.
        (car (apply-snap (sync-outlines (with-sides cs)) #f (make-snap 'point 0.0 0.0 square #f)))
        (sync-outlines
         (with-sides (append cs (map (lambda (i r) (append (list 'constraint (+ c i)) r))
                                     '(0 1 2) square)))))))

(define (drawing-item? x)
  (and (pair? x) (list? x) (eq? (car x) 'drawing) (equal? (args x 'sketch) '(drawing))))

;; ((section . id) ...) of the drawing items there now, so ids stay put.
(define (drawing-ids m)
  (mapcat (lambda (s) (map (lambda (x) (cons (value s 'name) (value x 'id)))
                           (keep drawing-item? (cdr s))))
          (module-sections m)))

(define (compass-of c p)
  (let ((b (* (/ 180.0 pi) (atan (- (car p) (car c)) (- (cadr p) (cadr c))))))
    (if (< b 0.0) (+ b 360.0) b)))

;; The shapes the sketch's drawings make, each (place shape): place is where
;; it lies, to find its section.
(define (drawing-shapes m)
  (let* ((points (sketch-points m))
         (xy (lambda (id) (let ((p (assv id points))) (and p (cdr p)))))
         (col (lambda (marks) (append (list (list 'colour (or (shape-colour-of marks) default-drawing-colour)))
                                      (let ((w (shape-width-of marks))) (if w (list (list 'width w)) '())))))
         (mid (lambda (a b) (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0)))))
    (append
     (keep (lambda (x) x)
           (map (lambda (f)
                  (cond ((cadddr f)
                         (let ((c (cadddr f)))
                           (list (cdr c) (list 'disc (car c) (cadr c) (caddr c) (list 'colour (cadr f))))))
                        ((caddr f)
                         (list (car (caddr f))
                               (append (cons 'filled-polygon (caddr f)) (list (list 'colour (cadr f))))))
                        (else #f)))
                (fill-shapes m)))
     (keep (lambda (x) x)
           (map (lambda (l)
                  (let ((a (xy (cadr l))) (b (xy (caddr l))))
                    (and a b (list (mid a b) (append (list 'line (car a) (cadr a) (car b) (cadr b))
                                                     (col (cdddr l)))))))
                (keep drawing-line? (sketch-lines m))))
     (keep (lambda (x) x)
           (map (lambda (r)
                  (let ((c (xy (cadr r))) (a (xy (caddr r))) (b (xy (cadddr r))))
                    (and c a b
                         ;; Anticlockwise from a to b is clockwise, by compass, from b.
                         (list a (append (list 'arc (dist c a) (car c) (cadr c) (compass-of c b)
                                               (* (/ 180.0 pi) (circle-sweep c a b)))
                                         (col (cddddr r)))))))
                (keep drawing-arc? (sketch-arcs m))))
     ;; Circles, as arcs all the way round.
     (keep (lambda (x) x)
           (map (lambda (c)
                  (let ((o (xy (cadr c))) (p (xy (caddr c))))
                    (and o p (list o (append (list 'arc (dist o p) (car o) (cadr o) 0.0 360.0)
                                             (col (cdddr c)))))))
                (keep drawing-circle? (sketch-circles m))))
     ;; Labels as XTrackCAD has text: from the start of its baseline, in
     ;; points, turned clockwise; a label turns anticlockwise.
     (map (lambda (lab)
            (let* ((h (value lab 'size 1.0)) (a (value lab 'angle 0.0))
                   (s (text-start (args lab 'pos) a h (value lab 'text))))
              (list (args lab 'pos)
                    (append (list 'text (car s) (cadr s) (if (= a 0.0) 0.0 (- 360.0 (wrap-360 a)))
                                  (* 72.0 h) (value lab 'text))
                            (let ((c (value lab 'colour #f))) (if c (list (list 'colour c)) '()))))))
          (entries m 'label)))))

(define (wrap-360 a) (- a (* 360.0 (floor (/ a 360.0)))))

;; Rewrites the drawing items from the sketch's drawings and the labels: one
;; in each section that has any, keeping the id it had there.
(define (sync-drawings m olds)
  (if (eq? (car m) 'venue)
      m
      (let* ((shapes (if (sketch-of m) (drawing-shapes m) '()))
             (polys (section-polygons m))
             (by-section (map (lambda (s) (cons (value s 'name) '())) (module-sections m))))
        (for-each (lambda (sh)
                    (let* ((name (section-at m (car sh) polys))
                           (cell (assoc name by-section)))
                      (set-cdr! cell (cons (cadr sh) (cdr cell)))))
                  shapes)
        (let* ((m1 (replace-entries m 'section (lambda (s) (keep (lambda (x) (not (drawing-item? x))) s))))
               (next (next-track-id m1))
               (taken (map cdr olds)))
          (foldl (lambda (m cell)
                   (if (null? (cdr cell))
                       m
                       (let* ((old (assoc (car cell) olds))
                              (id (if old
                                      (cdr old)
                                      (let loop ((i next))
                                        (if (memv i taken) (loop (+ i 1)) (begin (set! next (+ i 1)) i))))))
                         (add-track m (car cell)
                                    (list 'drawing (list 'id id) (list 'sketch 'drawing)
                                          (list 'origin 0.0 0.0) (list 'angle 0.0)
                                          (cons 'geometry (reverse (cdr cell))))))))
                 m1 by-section)))))

;;; --- heights --------------------------------------------------------------------
;;;
;;; Heights and grades are constraints in the sketch, `height` on a point of
;;; track and `grade` on a piece between two, solved apart from the plan by
;;; elevation.scm. The track is a graph of the points pieces meet at; a
;;; placed object's ends meet at a node of its own in the middle. Endplates
;;; stand at 0, the standard's railhead height, unless given a height. The
;;; heights found are written into the track items' ends as `elevation`, so
;;; that checks and export read them there; driven heights and grades take
;;; the values found.

(define (height-constraints m)
  (if (sketch-of m)
      (keep (lambda (c) (and (known-constraint? c) (height-kind? (constraint-kind c))))
            (sketch-constraints m))
      '()))

;; The synced items of each piece, in order along it.
(define (piece-items p by-key)
  (let loop ((i 0) (out '()))
    (let ((f (assoc (part-key p i) by-key)))
      (if f (loop (+ i 1) (cons (cdr f) out)) (reverse out)))))

(define (item-track-length item)
  (let ((t (keep (lambda (pl) (eq? (car pl) 't)) (item-polylines item))))
    (if (pair? t) (path-length (cddr (car t))) 0.0)))

;; The track as a graph: (nodes edges pairs pieces), where each edge is
;; (a b length piece items), piece #f for the way through an object.
(define (track-graph m)
  (let* ((pieces (track-pieces m))
         (points (sketch-points m))
         (xy (lambda (id) (cdr (point-ref points id))))
         (by-key (map (lambda (x) (cons (args x 'sketch) x)) (synced-items m)))
         (edges
          (append
           (mapcat (lambda (p)
                     (if (stub? p)
                         (list (list (piece-a p) (piece-b p)
                                     (dist (xy (piece-a p)) (xy (piece-b p))) p '()))
                         (let ((items (piece-items p by-key)))
                           (list (list (piece-a p) (piece-b p)
                                       (if (pair? items)
                                           (apply + (map item-track-length items))
                                           (dist (xy (piece-a p)) (xy (piece-b p))))
                                       p items)))))
                   pieces)
           ;; An object's handles to its middle.
           (mapcat (lambda (o)
                     (let* ((hs (map cadr (object-end-points o)))
                            (n (exact->inexact (max 1 (length hs))))
                            (mid (list (/ (apply + (map (lambda (h) (car (xy h))) hs)) n)
                                       (/ (apply + (map (lambda (h) (cadr (xy h))) hs)) n))))
                       (map (lambda (h) (list h (list 'object (object-id o)) (dist (xy h) mid) #f '()))
                            hs)))
                   (sketch-objects m))))
         (nodes (let loop ((l edges) (out '()))
                  (if (null? l)
                      (reverse out)
                      (let* ((a (car (car l))) (b (cadr (car l)))
                             (out (if (member a out) out (cons a out))))
                        (loop (cdr l) (if (member b out) out (cons b out)))))))
         (ev (list->vector edges))
         ;; Compass heading out of edge i at node v, away from it, or #f.
         (out-angle
          (lambda (i v)
            (let* ((e (vector-ref ev i)) (p (cadddr e)))
              (cond ((not p) #f)
                    ((memq (piece-kind p) '(straight curve)) (piece-out-angle p v xy))
                    ((null? (list-ref e 4)) #f)
                    (else
                     (let* ((items (list-ref e 4))
                            (end (if (eqv? v (piece-a p))
                                     (car (entries (car items) 'end))
                                     (cadr (entries (last-of items) 'end)))))
                       (value end 'angle #f)))))))
         (pairs
          (mapcat
           (lambda (v)
             (let ((at (let loop ((i 0) (out '()))
                         (if (= i (vector-length ev))
                             (reverse out)
                             (let ((e (vector-ref ev i)))
                               (loop (+ i 1)
                                     (if (or (equal? (car e) v) (equal? (cadr e) v))
                                         (cons i out)
                                         out)))))))
               ;; Two meeting where headings are not known run through.
               (cond ((and (= (length at) 2)
                           (not (and (out-angle (car at) v) (out-angle (cadr at) v))))
                      (list (list v (car at) (cadr at))))
                     ((>= (length at) 2)
                      ;; Through where one leaves the way the other comes in.
                      (let loop ((l at) (out '()))
                        (if (null? l)
                            out
                            (loop (cdr l)
                                  (append
                                   (mapcat (lambda (j)
                                             (let ((a (out-angle (car l) v)) (b (out-angle j v)))
                                               (if (and a b (> (angle-gap-deg a b) 150.0))
                                                   (list (list v (car l) j))
                                                   '())))
                                           (cdr l))
                                   out)))))
                     (else '()))))
           nodes))
         ;; Curvature of edge i leaving node v, 1/radius, positive to the
         ;; left: 0 for a straight, #f where not known (an easement, a part).
         ;; Arcs run anticlockwise from a to b.
         (bend (lambda (i v)
                 (let ((p (cadddr (vector-ref ev i))))
                   (cond ((not p) #f)
                         ((eq? (piece-kind p) 'straight) 0.0)
                         ((eq? (piece-kind p) 'curve)
                          (let ((r (dist (xy (piece-centre p)) (xy (piece-a p)))))
                            (and (> r 1e-9) (/ (if (eqv? v (piece-a p)) 1.0 -1.0) r))))
                         (else #f)))))
         ;; Where track divides, as at a turnout's points, the track coming in
         ;; runs through into each route leaving. The route carrying on as it
         ;; came, its curve nearest the incoming one's, holds the grade; the
         ;; others take it only where nothing further along them says
         ;; otherwise, so a grade set on a spur never lifts the main.
         (pairs
          (map (lambda (p)
                 (let* ((v (car p))
                        (shared (lambda (i) (keep (lambda (q) (and (equal? (car q) v)
                                                                   (or (= (cadr q) i) (= (caddr q) i))))
                                                  pairs)))
                        ;; How far the curve changes running from i into j.
                        (gap (lambda (i j) (let ((a (bend i v)) (b (bend j v)))
                                             (if (and a b) (abs (+ a b)) 0.0))))
                        (other (lambda (q i) (if (= (cadr q) i) (caddr q) (cadr q))))
                        (branch?
                         (lambda (i)
                           (let ((qs (shared i)))
                             (and (> (length qs) 1)
                                  (let ((best (smallest (map (lambda (q) (gap i (other q i))) qs))))
                                    (> (gap i (other p i)) (+ best 1e-6))))))))
                   (if (or (branch? (cadr p)) (branch? (caddr p)))
                       (append p (list branch-weight))
                       p)))
               pairs)))
    (list nodes edges pairs pieces)))

;; How strongly a route leaving where track divides carries on the grade
;; coming in, beside the route that carries on as the track came.
(define branch-weight 1e-3)

(define (angle-gap-deg a b)
  (let ((d (- a b)))
    (abs (- d (* 360.0 (floor (/ (+ d 180.0) 360.0)))))))

;; The edge running between points a and b, as (index . sign), sign 1.0
;; when it runs from a to b; or #f.
(define (track-edge-between edges a b)
  (let loop ((l edges) (i 0))
    (cond ((null? l) #f)
          ((and (cadddr (car l)) (eqv? (car (car l)) a) (eqv? (cadr (car l)) b)) (cons i 1.0))
          ((and (cadddr (car l)) (eqv? (car (car l)) b) (eqv? (cadr (car l)) a)) (cons i -1.0))
          (else (loop (cdr l) (+ i 1))))))

(define level-lead 4.5)                 ; inches: an endplate's lead, held level

;; Solves the heights of m's track, as (heights conflicts edges): heights
;; ((node . inches) ...), conflicts the ids of heights and grades set that do
;; not hold with the rest. cs are the height constraints to use.
(define (solve-track-heights m #!optional (cs (height-constraints m)))
  (let* ((g (track-graph m))
         (nodes (car g)) (edges (cadr g)) (pairs (caddr g))
         (driving (keep (lambda (c) (not (driven? c))) cs))
         (set-heights (keep (lambda (c) (and (eq? (constraint-kind c) 'height)
                                             (member (car (constraint-points c)) nodes)))
                            driving))
         (set-points (map (lambda (c) (car (constraint-points c))) set-heights))
         (fixed (append
                 (map (lambda (c) (list (car (constraint-points c)) (constraint-value c) (constraint-id c)))
                      set-heights)
                 (map (lambda (p) (list p 0.0 #f))
                      (keep (lambda (p) (and (member p nodes) (not (memv p set-points))))
                            (endplate-point-ids m)))))
         (grades (filter-map*
                  (lambda (c)
                    (and (eq? (constraint-kind c) 'grade)
                         (let ((e (apply track-edge-between edges (constraint-points c))))
                           (and e (list (car e) (* (cdr e) (constraint-value c)) (constraint-id c))))))
                  driving))
         ;; The standard's 4 in of level track at each endplate: the short
         ;; pieces leading from one are held level unless given a grade.
         (graded (map car grades))
         (plates (endplate-point-ids m))
         (leads (let loop ((l edges) (i 0) (out '()))
                  (if (null? l)
                      (reverse out)
                      (let ((e (car l)))
                        (loop (cdr l) (+ i 1)
                              (if (and (cadddr e) (not (memv i graded))
                                       (not (memv (car e) set-points))
                                       (not (memv (cadr e) set-points))
                                       (<= (caddr e) level-lead)
                                       (or (memv (car e) plates) (memv (cadr e) plates)))
                                  (cons (list i 0.0 #f) out)
                                  out))))))
         (grades (append grades leads)))
    (if (null? nodes)
        (list '() '() '())
        (let* ((held (map car fixed))
               ;; A grade carries on through a point only where its height is
               ;; free: one set is a firm boundary, so the way beyond it never
               ;; pulls the track behind it up or down.
               (pairs (keep (lambda (p) (not (member (car p) held))) pairs))
               (r (solve-heights nodes (map (lambda (e) (take-n e 3)) edges) pairs fixed grades)))
          (list (car r) (keep (lambda (x) x) (cdr r)) edges)))))

(define (filter-map* proc l)
  (let loop ((l l) (out '()))
    (if (null? l)
        (reverse out)
        (let ((v (proc (car l))))
          (loop (cdr l) (if v (cons v out) out))))))

(define (tidy-height z)
  (let ((r (/ (round (* z 1e6)) 1e6)))
    (if (= r 0.0) 0.0 (exact->inexact r))))

;; The height now found at point p, or the grade from a to b, in percent.
(define (height-measure solved kind ids)
  (let ((heights (car solved)) (edges (caddr solved)))
    (case kind
      ((height) (let ((h (assoc (car ids) heights))) (and h (tidy-height (cdr h)))))
      ((grade)
       (let ((e (apply track-edge-between edges ids)))
         (and e
              (let* ((edge (list-ref edges (car e)))
                     (rise (- (cdr (assoc (cadr edge) heights)) (cdr (assoc (car edge) heights)))))
                (tidy-height (* (cdr e) 100.0 (/ rise (max 1e-6 (caddr edge)))))))))
      (else #f))))

(define (set-end-elevation e z)
  (if (= z 0.0) (remove-entries e 'elevation) (set-entry e 'elevation z)))

;; The item with its ends' elevations set from the heights, its ends' places
;; along the piece being from and to (inches from a), out of length.
(define (item-with-elevations item ha hb from to length)
  (let* ((at (lambda (s) (tidy-height (+ ha (* (- hb ha) (if (> length 0.0) (/ s length) 0.0))))))
         (k -1))
    (map (lambda (x)
           (if (and (pair? x) (eq? (car x) 'end))
               (begin (set! k (+ k 1)) (set-end-elevation x (at (if (= k 0) from to))))
               x))
         item)))

;; Writes the heights into the track items and driven heights and grades.
(define (sync-heights m)
  (let ((cs (height-constraints m)))
    (cond ((not (sketch-of m)) m)
          ((null? cs)
           ;; Flat: no elevations, unless an item still has some to take off.
           (if (any? (lambda (x) (any? (lambda (e) (entry e 'elevation)) (entries x 'end)))
                     (synced-items m))
               (replace-entries
                m 'section
                (lambda (s) (map (lambda (x)
                                   (if (synced-item? x)
                                       (map (lambda (e) (if (and (pair? e) (eq? (car e) 'end))
                                                            (remove-entries e 'elevation)
                                                            e))
                                            x)
                                       x))
                                 s)))
               m))
          (else
           (let* ((solved (solve-track-heights m cs))
                  (heights (car solved))
                  (h (lambda (node) (let ((f (assoc node heights))) (if f (cdr f) 0.0))))
                  (fixed-items '()))
             ;; Each piece's items, in order along it.
             (for-each
              (lambda (e)
                (let ((p (cadddr e)) (items (list-ref e 4)))
                  (when (and p (pair? items))
                    (let loop ((l items) (s 0.0))
                      (unless (null? l)
                        (let ((len (item-track-length (car l))))
                          (set! fixed-items
                            (cons (cons (args (car l) 'sketch)
                                        (item-with-elevations (car l) (h (car e)) (h (cadr e))
                                                              s (+ s len) (caddr e)))
                                  fixed-items))
                          (loop (cdr l) (+ s len))))))))
              (caddr solved))
             (let* ((objects (map (lambda (o) (cons (object-id o) (map car (object-end-points o))))
                                  (sketch-objects m)))
                    (fix (lambda (x)
                           (let ((f (assoc (args x 'sketch) fixed-items)))
                             (cond (f (cdr f))
                                   ((and (eq? (car x) 'turnout) (eq? (car (args x 'sketch)) 'object))
                                    (let ((ends (cdr (or (assv (cadr (args x 'sketch)) objects) '(#f))))
                                          (k -1))
                                      (map (lambda (y)
                                             (if (and (pair? y) (eq? (car y) 'end))
                                                 (begin (set! k (+ k 1))
                                                        (if (< k (length ends))
                                                            (set-end-elevation y (tidy-height (h (list-ref ends k))))
                                                            y))
                                                 y))
                                           x)))
                                   (else x)))))
                    (m1 (replace-entries
                         m 'section
                         (lambda (s) (map (lambda (x) (if (synced-item? x) (fix x) x)) s))))
                    (fresh (lambda (c)
                             (if (and (driven? c) (height-kind? (constraint-kind c)))
                                 (let ((v (height-measure solved (constraint-kind c) (constraint-points c))))
                                   (if v
                                       (append (list 'constraint (constraint-id c) (constraint-kind c))
                                               (constraint-points c) (list v 'driven))
                                       c))
                                 c))))
               (replace-sketch m1 (sketch-points m1)
                               (map (lambda (c) (if (eq? (car c) 'constraint) (fresh c) c))
                                    (sketch-constraints m1)))))))))


;; Adds a height at point p, or a grade on the piece from a to b, as
;; add-dimension does a dimension: value #f takes what it is now, and one the
;; others already settle comes in driven. Returns (module . driven?).
(define (add-height m kind ids #!optional value)
  (let* ((m1 (ensure-sketch m))
         (solved (solve-track-heights m1))
         (now (height-measure solved kind ids)))
    (unless now
      (rj-error (if (eq? kind 'height)
                    "a height goes on a point of track"
                    "a grade goes on one piece of track, between its ends")))
    (let* ((stored (sketch-constraints m1))
           (id (next-constraint-id stored))
           (make (lambda (v) (append (list 'constraint id kind) ids (list v))))
           (with (lambda (c) (replace-sketch m1 (sketch-points m1) (append stored (list c)))))
           (conflicts (lambda (c) (cadr (solve-track-heights (with c)
                                                             (append (height-constraints m1) (list c))))))
           (settled (memv id (conflicts (make (+ now 1.0))))))
      (cond ((and settled (or (not value) (not (height-conflict value now))))
             (cons (sync-outlines (with (append (make now) '(driven)))) #t))
            (settled
             (rj-error "the others already set this ~a: it is ~a" kind now))
            (else
             (let ((c (make (or value now))))
               (when (memv id (conflicts c))
                 (rj-error "that ~a cannot be met with the others" kind))
               (cons (sync-outlines (with c)) #f)))))))

;; A height or grade's value changed, or made driving or driven.
(define (set-height-value m c v)
  (let* ((stored (sketch-constraints m))
         (new (append (list 'constraint (constraint-id c) (constraint-kind c))
                      (constraint-points c) (list v)))
         (cs (map (lambda (x) (if (eq? x c) new x)) stored))
         (m1 (replace-sketch m (sketch-points m) cs)))
    (when (memv (constraint-id c) (cadr (solve-track-heights m1)))
      (rj-error "that ~a cannot be met with the others" (constraint-kind c)))
    (sync-outlines m1)))

(define (set-height-driving m c)
  (let* ((others (replace-sketch m (sketch-points m)
                                 (keep (lambda (x) (not (eq? x c))) (sketch-constraints m))))
         (solved (solve-track-heights others))
         (now (height-measure solved (constraint-kind c) (constraint-points c)))
         (trial (append (list 'constraint (constraint-id c) (constraint-kind c))
                        (constraint-points c) (list (+ (or now 0.0) 1.0)))))
    (when (memv (constraint-id c)
                (cadr (solve-track-heights others (append (height-constraints others) (list trial)))))
      (rj-error "the others already set this ~a" (constraint-kind c)))
    (set-height-value m c (constraint-value c))))

;; The ids of heights and grades set that do not hold together.
(define (height-conflicts m)
  (if (null? (height-constraints m)) '() (cadr (solve-track-heights m))))

;; Each piece of track in the sketch as (tag id a b length), tag line, arc
;; or cornu: what takes a grade, between its ends, and how long it is
;; along the track.
(define (track-piece-ends m)
  (if (sketch-of m)
      (filter-map*
       (lambda (e)
         (let ((p (cadddr e)))
           (and p (not (stub? p))
                (list (cadr p) (caddr p) (piece-a p) (piece-b p) (caddr e)))))
       (cadr (track-graph m)))
      '()))

;; Heights of every point of track, ((point . inches) ...).
(define (track-heights m)
  (keep (lambda (h) (not (pair? (car h)))) (car (solve-track-heights m))))


) ; module
