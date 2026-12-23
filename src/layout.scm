;;; layout.scm - modules placed together in a layout. Pure Scheme, no UI.
;;;
;;; A place stands a module at a position and turn: a point p of the module is
;;; at (world pos angle p) in the layout. Free-moN builds no loops of modules,
;;; so placing is moving rigid pieces, and nothing is solved.
;;;
;;; Connections are found, not drawn: two endplates meeting face to face with a
;;; track of each at the same spot are connected. The connect entries are a
;;; record of what was found, rewritten after every change.

(module rj-layout
  (plate-track-points layout-plates placed-outlines layout-bounds
   find-connections sync-connections connected-instances
   add-placed remove-places move-places rotate-places snap-places
   places-centre unique-instance placed-module module-tracks joint-plates joint-where
   module-pieces piece-module place-group place-key left-out-pieces restore-piece)

(import scheme (chicken base) (chicken format) (chicken string)
        rj-sexp rj-node rj-geometry rj-model)


;; How near track ends must be, and how square endplates, to count as meeting.
(define meet-distance 0.01)
(define meet-angle 0.05)

(define (wrap360 a) (- a (* 360.0 (floor (/ a 360.0)))))
(define (wrap180 a) (- a (* 360.0 (floor (/ (+ a 180.0) 360.0)))))

(define track-kinds '(straight curve cornu bezier turnout turntable))

(define (module-tracks m)
  (mapcat (lambda (s)
            (keep (lambda (x) (and (pair? x) (memq (car x) track-kinds))) (cdr s)))
          (module-sections m)))

;; Where each track listed on an endplate crosses it, in module coordinates.
(define (plate-track-points m e)
  (let ((items (module-tracks m)))
    (map (lambda (end) (args end 'pos))
         (keep (lambda (x) x)
               (plate-ends e (lambda (id)
                               (let ((f (keep (lambda (i) (equal? (value i 'id) id))
                                              items)))
                                 (and (pair? f) (car f)))))))))

;; Every endplate of every placed module, in layout coordinates, as
;; (instance name pos angle tracks listed?). An endplate listing no track
;; stands in for one itself, at its position, so it still snaps and joins.
(define (layout-plates s)
  (mapcat
   (lambda (p)
     (let ((m (placed-module s p))
           (at (args p 'pos)) (turn (value p 'angle)))
       (if (not m)
           '()
           (map (lambda (e)
                  (list (value p 'instance) (value e 'name)
                        (world at turn (args e 'pos))
                        (wrap360 (+ (value e 'angle) turn))
                        (let ((ts (plate-track-points m e)))
                          (map (lambda (q) (world at turn q))
                               (if (null? ts) (list (args e 'pos)) ts)))
                        (pair? (plate-track-points m e))))
                (module-endplates m)))))
   (layout-places s)))

;;; --- separable joints -------------------------------------------------------
;;;
;;; A module may be pulled apart in a layout at a joint marked separable, and
;;; each side then joins others as an endplate does. Each such joint stands for
;;; two endplates, one on each section, as ordinary endplate entries: at the
;;; middle of the joint, facing out of its section, listing the tracks ending
;;; there. The standards checks leave them alone: such joints are knowingly
;;; loose about the standard.

(define joint-touch 0.05)

(define (joint-where j)
  (sprintf "Joint ~a, ~a" (car (args j 'sections)) (cadr (args j 'sections))))

(define (on-line? p line)
  (let loop ((l line))
    (and (pair? (cdr l))
         (or (< (segment-distance p (car l) (cadr l)) joint-touch)
             (loop (cdr l))))))

;; The two endplates of each separable joint, as (joint plate plate).
(define (joint-plates m)
  (keep (lambda (x) x) (map
   (lambda (j)
     (let ((line (args j 'line)))
       (and (eq? (value j 'separable #f) #t)
            (list? line) (>= (length line) 2)
            (list j (joint-plate m j line (car (args j 'sections)))
                  (joint-plate m j line (cadr (args j 'sections)))))))
   (entries m 'joint))))

(define (joint-plate m j line name)
  (let* ((a (car line)) (b (list-ref line (- (length line) 1)))
         (mid (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0)))
         (sec (let ((f (keep (lambda (s) (equal? (value s 'name) name)) (module-sections m))))
                (and (pair? f) (car f))))
         (poly (if sec (section-polygon (entry m 'sketch) sec) '()))
         ;; The way out of the section across the joint's middle stretch, told by
         ;; which side of it the section lies on, whatever the section's shape.
         (out (let* ((k (quotient (- (length line) 1) 2))
                     (p (list-ref line k)) (q (list-ref line (+ k 1)))
                     (nx (- (cadr q) (cadr p))) (ny (- (car p) (car q)))
                     (len (max 1e-9 (sqrt (+ (* nx nx) (* ny ny)))))
                     (beside (lambda (d)
                               (list (+ (/ (+ (car p) (car q)) 2.0) (* d (/ nx len)))
                                     (+ (/ (+ (cadr p) (cadr q)) 2.0) (* d (/ ny len))))))
                     (in? (lambda (pt) (and (pair? poly) (point-in-polygon? pt poly)))))
                (if (and (in? (beside 0.1)) (not (in? (beside -0.1))))
                    (list (- nx) (- ny))
                    (list nx ny))))
         ;; Square to the joint from end to end, that way; one closing on
         ;; itself has no ends, and goes by its middle stretch.
         (nx (- (cadr b) (cadr a))) (ny (- (car a) (car b)))
         (away (cond ((< (+ (abs nx) (abs ny)) joint-touch) out)
                     ((< (+ (* nx (car out)) (* ny (cadr out))) 0.0) (list (- nx) (- ny)))
                     (else (list nx ny))))
         (tracks (if sec
                     (keep (lambda (t) (any-end? (lambda (e) (on-line? (args e 'pos) line)) t))
                           (keep (lambda (x) (and (pair? x)
                                                  (memq (car x) track-kinds)))
                                 (cdr sec)))
                     '())))
    (append
     (list 'endplate (list 'name (joint-where j)) (list 'section name)
           (cons 'pos mid)
           (list 'angle (let ((d (/ (* 180.0 (atan (car away) (cadr away))) pi)))
                          (if (< d 0.0) (+ d 360.0) d))))
     (map (lambda (t) (list 'track (value t 'id))) tracks))))

(define (any-end? pred t)
  (let loop ((e (entries t 'end)))
    (and (pair? e) (or (pred (car e)) (loop (cdr e))))))

;;; --- pieces -------------------------------------------------------------------
;;;
;;; A module with separable joints is placed as its pieces, one place each:
;;; the sections held together by ordinary joints. They share a group, the
;;; module's instance name, and each lists its sections. They arrive joined, at
;;; the same position and turn, and can be pulled apart, left out or turned.
;;; Placed, a piece is a module of its own sections, whose endplates are the
;;; module's on those sections and one at each separable joint where it was
;;; cut, so that everything else treats it as any module.

;; Each piece's section names, the piece holding the first section first.
(define (module-pieces m)
  (let* ((names (map (lambda (s) (value s 'name)) (module-sections m)))
         (links (map (lambda (j) (args j 'sections))
                     (keep (lambda (j) (not (eq? (value j 'separable #f) #t)))
                           (entries m 'joint)))))
    (let loop ((left names) (out '()))
      (if (null? left)
          (reverse out)
          (let grow ((piece (list (car left))))
            (let ((more (keep (lambda (n)
                                (and (not (member n piece))
                                     (any-link? (lambda (l) (or (and (member (car l) piece) (equal? (cadr l) n))
                                                                (and (member (cadr l) piece) (equal? (car l) n))))
                                                links)))
                              names)))
              (if (null? more)
                  (let ((piece (keep (lambda (n) (member n piece)) names)))
                    (loop (keep (lambda (n) (not (member n piece))) left) (cons piece out)))
                  (grow (append piece more)))))))))

(define (any-link? pred l) (and (pair? l) (or (pred (car l)) (any-link? pred (cdr l)))))

;; The module made of just these sections, remembered so that it is the same
;; object each time and what is worked out from it can be kept.
(define pieces-made '())

(define (piece-module m names)
  (let ((known (keep (lambda (k) (and (eq? (car k) m) (equal? (cadr k) names))) pieces-made)))
    (if (pair? known)
        (caddr (car known))
        (let ((p (cut-piece m names)))
          (set! pieces-made
            (cons (list m names p)
                  (let trim ((l pieces-made) (n 0))
                    (if (or (null? l) (> n 200)) '() (cons (car l) (trim (cdr l) (+ n 1)))))))
          p))))

(define (cut-piece m names)
  (let* ((in? (lambda (n) (and (member n names) #t)))
         (names-of (separable-joints m))
         ;; A label goes with the section it lies in, or the first section.
         (sk (entry m 'sketch))
         (label-in? (lambda (l)
                      (let* ((secs (module-sections m))
                             (hit (keep (lambda (s) (point-in-section? sk s (args l 'pos))) secs)))
                        (or (null? secs) (in? (value (if (pair? hit) (car hit) (car secs)) 'name))))))
         (cut (mapcat (lambda (jp)
                        (let* ((two (args (car jp) 'sections))
                               (mine (cond ((and (in? (car two)) (not (in? (cadr two)))) (cadr jp))
                                           ((and (in? (cadr two)) (not (in? (car two)))) (caddr jp))
                                           (else #f))))
                          (if mine
                              ;; Named for its own side and the other: "north/sweep-2".
                              (let ((called (cdr (assq (car jp) names-of))))
                                (list (set-entry mine 'name (if (in? (car two)) (car called) (cadr called)))))
                              '())))
                      (joint-plates m))))
    (append
     (keep (lambda (x)
             (not (and (pair? x)
                       (case (car x)
                         ((section endplate) (not (in? (value x (if (eq? (car x) 'section) 'name 'section)))))
                         ((joint) (not (and (in? (car (args x 'sections))) (in? (cadr (args x 'sections))))))
                         ((label) (not (label-in? x)))
                         (else #f)))))
           m)
     cut)))

;; The module a place stands for: the whole of it, or a piece.
(define (placed-module s p)
  (let* ((f (keep (lambda (m) (and (equal? (module-id m) (value p 'module))
                                   (equal? (module-revision m) (value p 'revision))))
                  (layout-modules s)))
         (m (and (pair? f) (car f))))
    (if (and m (entry p 'sections))
        (piece-module m (args p 'sections))
        m)))

;; The module instance a place belongs to: its group, or itself.
(define (place-group p) (value p 'group (value p 'instance)))

;; What a place shows: its module, and which piece of it.
(define (place-key p)
  (string-intersperse
   (cons (sprintf "~a/~a" (value p 'module) (value p 'revision))
         (if (entry p 'sections) (args p 'sections) '()))
   "|"))

(define (place-of s instance)
  (let ((f (keep (lambda (p) (equal? (value p 'instance) instance)) (layout-places s))))
    (unless (pair? f) (rj-error "no module placed as ~a" instance))
    (car f)))

;; Each section's true outline, arcs and all, in layout coordinates, as
;; (instance section points).
(define (placed-outlines s)
  (mapcat
   (lambda (p)
     (let ((m (placed-module s p)) (at (args p 'pos)) (turn (value p 'angle)))
       (if (not m)
           '()
           (map (lambda (sec)
                  (list (value p 'instance) (value sec 'name)
                        (map (lambda (q) (world at turn q))
                             (section-polygon (entry m 'sketch) sec))))
                (module-sections m)))))
   (layout-places s)))

;; (x0 y0 x1 y1) around these instances' outlines, or all of them; #f if none.
(define (layout-bounds s #!optional instances)
  (let ((pts (mapcat caddr
                     (keep (lambda (o) (or (not instances) (member (car o) instances)))
                           (placed-outlines s)))))
    (and (pair? pts)
         (list (smallest (map car pts)) (smallest (map cadr pts))
               (largest (map car pts)) (largest (map cadr pts))))))

(define (places-centre s instances)
  (let ((ps (map (lambda (i)
                   (let* ((p (place-of s i)) (m (placed-module s p)) (b (and m (module-bounds m)))
                          (at (args p 'pos)))
                     (if b
                         (world at (value p 'angle)
                                (list (/ (+ (car b) (caddr b)) 2.0) (/ (+ (cadr b) (cadddr b)) 2.0)))
                         at)))
                 instances)))
    (list (/ (apply + (map car ps)) (length ps))
          (/ (apply + (map cadr ps)) (length ps)))))

;;; --- connections ----------------------------------------------------------

;; Endplates of two modules facing each other, with a track of each meeting.
(define (meets? a b)
  (and (not (equal? (car a) (car b)))
       (< (abs (wrap180 (- (cadddr a) (+ (cadddr b) 180.0)))) meet-angle)
       ;; An endplate no track crosses, such as one side of a separable joint
       ;; whose track stops short, meets by where the endplates stand.
       (let ((ta (list-ref a 4)) (tb (list-ref b 4)))
         (if (or (null? ta) (null? tb) (not (list-ref a 5)) (not (list-ref b 5)))
             (< (dist (caddr a) (caddr b)) meet-distance)
             (pair? (keep (lambda (p) (pair? (keep (lambda (q) (< (dist p q) meet-distance)) tb)))
                          ta))))))

;; Pairs of meeting endplates, as ((instance plate) (instance plate)). An
;; endplate connects once: where modules overlap and several meet it, the
;; first found is taken.
(define (find-connections s)
  (let loop ((l (layout-plates s)) (out '()) (used '()))
    (if (null? l)
        (reverse out)
        (let* ((a (car l)) (ka (list (car a) (cadr a)))
               (b (and (not (member ka used))
                       (let ((f (keep (lambda (b) (and (not (member (list (car b) (cadr b)) used))
                                                       (meets? a b)))
                                      (cdr l))))
                         (and (pair? f) (car f))))))
          (if b
              (let ((kb (list (car b) (cadr b))))
                (loop (cdr l) (cons (list ka kb) out) (cons ka (cons kb used))))
              (loop (cdr l) out used))))))

(define (sync-connections s)
  (append (remove-entries s 'connect)
          (map (lambda (c) (list 'connect (cons 'from (car c)) (cons 'to (cadr c))))
               (find-connections s))))

;; Every instance joined to this one, through any number of connections.
(define (connected-instances s instance)
  (let ((links (map (lambda (c) (list (car (args c 'from)) (car (args c 'to))))
                    (layout-connections s))))
    (let loop ((todo (list instance)) (seen '()))
      (cond ((null? todo) (reverse seen))
            ((member (car todo) seen) (loop (cdr todo) seen))
            (else
             (let ((i (car todo)))
               (loop (append (cdr todo)
                             (mapcat (lambda (l)
                                       (cond ((equal? (car l) i) (list (cadr l)))
                                             ((equal? (cadr l) i) (list (car l)))
                                             (else '())))
                                     links))
                     (cons i seen))))))))

;;; --- moving ---------------------------------------------------------------

(define (update-places s instances proc)
  (for-each (lambda (i) (place-of s i)) instances)
  (sync-connections
   (replace-entries s 'place
                    (lambda (p) (if (member (value p 'instance) instances) (proc p) p)))))

(define (move-places s instances dx dy)
  (update-places s instances
                 (lambda (p)
                   (let ((at (args p 'pos)))
                     (set-entry p 'pos (+ (car at) dx) (+ (cadr at) dy))))))

;; Turns these instances by degrees, clockwise, about a point: by default the
;; middle of what they cover.
(define (rotate-places s instances degrees #!optional about)
  (let ((c (or about (places-centre s instances))))
    (update-places s instances
                   (lambda (p)
                     (let ((at (turned c degrees (args p 'pos))))
                       (set-entry (set-entry p 'pos (car at) (cadr at))
                                  'angle (wrap360 (+ (value p 'angle) degrees))))))))

(define (turned c degrees p)
  (world c degrees (list (- (car p) (car c)) (- (cadr p) (cadr c)))))

;; Brought within reach of another module's endplate, the instances given turn
;; and slide so that a track of one endplate meets a track of the other, face to
;; face. Of the pairs of tracks within reach, those turning least win, then the
;; nearest endplates; between their pairings, the one that leaves the other tracks best lined up, then the
;; nearest, so one track meets the nearer of two. Returns (layout . met), met
;; being ((instance plate) (instance plate)) for the endplates brought
;; together, or #f with the layout unchanged when nothing is in reach.
;; Turns this near the least, in degrees, are as good as it: a module is brought
;; up only roughly square, and the endplate it is nearest is then the one meant.
(define alike-turn 15.0)

(define (snap-places s instances reach)
  (let* ((all (layout-plates s))
         ;; Endplates already joined to each other, neither or both of them
         ;; moving, are not to be had.
         (taken (mapcat (lambda (c)
                          (if (eq? (and (member (caar c) instances) #t) (and (member (caadr c) instances) #t)) c '()))
                        (find-connections s)))
         (plates (keep (lambda (p) (not (member (list (car p) (cadr p)) taken))) all))
         (moving (keep (lambda (p) (member (car p) instances)) plates))
         (fixed (keep (lambda (p) (not (member (car p) instances))) plates))
         (in-reach
          (mapcat
           (lambda (a)
             (mapcat
              (lambda (b)
                (mapcat
                 (lambda (ta)
                   (mapcat
                    (lambda (tb)
                      (let ((d (dist ta tb)))
                        (if (< d reach) (list (snap-option a b ta tb d)) '())))
                    (list-ref b 4)))
                 (list-ref a 4)))
              fixed))
           moving))
         (least (if (null? in-reach) 0.0 (smallest (map (lambda (o) (abs (caddr o))) in-reach))))
         (options (keep (lambda (o) (<= (abs (caddr o)) (+ least alike-turn))) in-reach)))
    (if (null? options)
        (cons s #f)
        (let* ((nearest (smallest (map (lambda (o) (list-ref o 5)) options)))
               (pair (let ((o (car (keep (lambda (o) (= (list-ref o 5) nearest)) options))))
                       (list (car o) (cadr o))))
               (same (keep (lambda (o) (equal? (list (car o) (cadr o)) pair)) options))
               (best (car (sort* same (lambda (x y)
                                        (or (< (list-ref x 4) (list-ref y 4))
                                            (and (= (list-ref x 4) (list-ref y 4))
                                                 (< (list-ref x 5) (list-ref y 5)))))))))
          (let* ((turn (caddr best)) (shift (cadddr best))
                 (a (car pair)) (anchor (list-ref best 6))
                 (s1 (rotate-places s instances turn anchor))
                 (s2 (move-places s1 instances (car shift) (cadr shift))))
            (cons s2 (list (list (car a) (cadr a))
                           (let ((b (cadr pair))) (list (car b) (cadr b))))))))))

;; One way to bring plate a's track ta onto plate b's track tb: (a b turn shift
;; misfit reach anchor). misfit sums how far a's other tracks end up from b's,
;; rounded so that tiny differences do not decide.
(define (snap-option a b ta tb d)
  (let* ((turn (wrap180 (- (+ (cadddr b) 180.0) (cadddr a))))
         (shift (list (- (car tb) (car ta)) (- (cadr tb) (cadr ta))))
         (moved (map (lambda (q)
                       (let ((r (turned ta turn q)))
                         (list (+ (car r) (car shift)) (+ (cadr r) (cadr shift)))))
                     (list-ref a 4)))
         (misfit (apply + (map (lambda (q)
                                 (smallest (map (lambda (r) (dist q r)) (list-ref b 4))))
                               moved))))
    (list (list (car a) (cadr a) (caddr a) (cadddr a) (list-ref a 4))
          b turn shift (/ (round (* misfit 100.0)) 100.0) d ta)))

(define (sort* l less?)
  (if (or (null? l) (null? (cdr l)))
      l
      (let loop ((rest (cdr l)) (best (car l)) (others '()))
        (cond ((null? rest) (cons best (sort* (reverse others) less?)))
              ((less? (car rest) best) (loop (cdr rest) (car rest) (cons best others)))
              (else (loop (cdr rest) best (cons (car rest) others)))))))

;;; --- adding and removing ----------------------------------------------------

;; A name for a new placement of this module, unlike any already used.
(define (unique-instance s name)
  ;; Nor any group's, whose first piece may be left out.
  (let ((used (append (map (lambda (p) (value p 'instance)) (layout-places s))
                      (map place-group (layout-places s)))))
    (if (not (member name used))
        name
        (let loop ((i 2))
          (let ((n (sprintf "~a ~a" name i)))
            (if (member n used) (loop (+ i 1)) n))))))

;; Places a module, clear of the rest: to the right of everything placed, with
;; its own bounds' lower left corner level with theirs. Returns (layout .
;; instance).
(define (add-placed s given #!optional at)
  (let* ((m (layout-admit s given))
         (name (unique-instance s (or (module-name m) "module")))
         (own (module-bounds m))
         (all (layout-bounds s))
         (pos (cond (at at)
                    ((not own) '(0.0 0.0))
                    ((not all) (list (- (car own)) (- (cadr own))))
                    (else (list (- (+ (caddr all) 12.0) (car own))
                                (- (cadr all) (cadr own)))))))
    (let ((pieces (module-pieces m)))
      (if (< (length pieces) 2)
          (cons (sync-connections (layout-add-module s m name (car pos) (cadr pos) 0.0))
                name)
          ;; Separable: each piece a place, all in one group, joined.
          (let* ((with-copy (layout-add-module s m name (car pos) (cadr pos) 0.0))
                 (s1 (replace-entries with-copy 'place
                                      (lambda (p) (if (equal? (value p 'instance) name) #f p)))))
            (cons (sync-connections
                   (let loop ((d s1) (ps pieces) (first #t))
                     (if (null? ps)
                         d
                         (let ((inst (if first name
                                         (unique-instance d (sprintf "~a ~a" name
                                                                     (string-intersperse (car ps) " ")))))
                               (sec (car ps)))
                           (loop (add-entry d (list 'place (list 'instance inst)
                                                    (list 'module (module-id m))
                                                    (list 'revision (module-revision m))
                                                    (list 'pos (car pos) (cadr pos)) (list 'angle 0.0)
                                                    (list 'group name)
                                                    (cons 'sections sec)))
                                 (cdr ps) #f)))))
                  name))))))

(define (module-bounds m)
  (let ((pts (mapcat (lambda (sec) (section-polygon (entry m 'sketch) sec))
                     (module-sections m))))
    (and (pair? pts)
         (list (smallest (map car pts)) (smallest (map cadr pts))
               (largest (map car pts)) (largest (map cadr pts))))))

;; The pieces of separable modules left out of the layout: (group module
;; pieces) for each group with some pieces placed and others not, pieces
;; listed in the module's order. A group with none placed is gone whole, its
;; copy with it, and is added again as any module is.
(define (left-out-pieces s)
  (let loop ((ps (layout-places s)) (seen '()) (out '()))
    (cond ((null? ps) (reverse out))
          ((or (not (entry (car ps) 'group)) (member (place-group (car ps)) seen))
           (loop (cdr ps) seen out))
          (else
           (let* ((g (place-group (car ps)))
                  (m (whole-module s (car ps)))
                  (here (map (lambda (p) (args p 'sections)) (group-places s g)))
                  (gone (if m (keep (lambda (piece) (not (member piece here))) (module-pieces m)) '())))
             (loop (cdr ps) (cons g seen)
                   (if (pair? gone) (cons (list g m gone) out) out)))))))

(define (group-places s g)
  (keep (lambda (p) (equal? (place-group p) g)) (layout-places s)))

;; The embedded module a place is a copy or piece of, whole.
(define (whole-module s p)
  (let ((f (keep (lambda (m) (and (equal? (module-id m) (value p 'module))
                                   (equal? (module-revision m) (value p 'revision))))
                 (layout-modules s))))
    (and (pair? f) (car f))))

;; Places a left-out piece of group g again, the piece holding these sections,
;; joined to a piece of the group it meets at a separable joint, as it was when
;; the module arrived; failing one, where the group's first piece stands.
;; Returns (layout . instance).
(define (restore-piece s g sections)
  (let* ((placed (group-places s g))
         (m (and (pair? placed) (whole-module s (car placed)))))
    (unless m (rj-error "no module placed as ~a" g))
    (let* ((pieces (module-pieces m))
           (piece (let ((f (keep (lambda (pc) (equal? pc sections)) pieces)))
                    (if (pair? f) (car f) (rj-error "~a has no piece of ~a" (module-name m)
                                                    (string-intersperse sections ", ")))))
           (_ (when (member piece (map (lambda (p) (args p 'sections)) placed))
                (rj-error "~a is already placed" (string-intersperse piece ", "))))
           (meets? (lambda (p)
                     (any-link? (lambda (j)
                                  (let ((ab (args j 'sections)))
                                    (or (and (member (car ab) piece) (member (cadr ab) (args p 'sections)))
                                        (and (member (cadr ab) piece) (member (car ab) (args p 'sections))))))
                                (entries m 'joint))))
           (beside (let ((f (keep meets? placed))) (if (pair? f) (car f) (car placed))))
           (inst (if (and (equal? piece (car pieces))
                          (not (member g (map (lambda (p) (value p 'instance)) (layout-places s)))))
                     g
                     (unique-instance s (sprintf "~a ~a" g (string-intersperse piece " "))))))
      (cons (sync-connections
             (add-entry s (list 'place (list 'instance inst)
                                (list 'module (value beside 'module))
                                (list 'revision (value beside 'revision))
                                (cons 'pos (args beside 'pos)) (list 'angle (value beside 'angle))
                                (list 'group g)
                                (cons 'sections piece))))
            inst))))

;; Takes these placements away, and any embedded copy no longer placed.
(define (remove-places s instances)
  (for-each (lambda (i) (place-of s i)) instances)
  (let* ((s1 (replace-entries s 'place
                              (lambda (p) (if (member (value p 'instance) instances) #f p))))
         (used (map (lambda (p) (cons (value p 'module) (value p 'revision)))
                    (layout-places s1))))
    (sync-connections
     (replace-entries s1 'module
                      (lambda (m) (if (member (cons (module-id m) (module-revision m)) used)
                                      m
                                      #f))))))
)
