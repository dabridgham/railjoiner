;;; part.scm - a part drawn in the editor, for a parts file. Pure Scheme, no UI.
;;;
;;; A part is drawn with the module editor's sketch tools, but has no edges,
;;; sections, endplates or standard. While it is open it is a document of its
;;; own, (part ...), holding its sketch and one section, "part", that the sketch's
;;; track is mirrored into, as a module's is. It is saved as an object in a parts
;;; file (.rjp), with the sketch kept beside the shapes so it can be opened and
;;; changed again:
;;;
;;;   (object (title maker name number) (scale "N") (kind track)
;;;           (end ...) ... (path "Normal" 1 2) ... (geometry ...)
;;;           (sketch ...) (sketch-origin x y angle))
;;;
;;; Its ends are the track ends that nothing continues from, its routes the
;;; ways through from end to end, and both are found from the track each time.
;;; The object's own coordinates put the end most routes use at the origin,
;;; facing 270 as XTrackCAD's turnouts do; sketch-origin says where that is in
;;; the sketch. See docs/file-format.md, "Parts files".

(module rj-part
  (new-part part? part-object object->part parts-file-titles part-from-file
   save-part part-title part-ends part-routes part-route-names set-part-text)

(import scheme
        (chicken base) (chicken file) (chicken format) (chicken io) (chicken pathname)
        (chicken sort) (chicken string)
        rj-sexp rj-node rj-geometry rj-model rj-edit)

(define (iota n) (let loop ((i (- n 1)) (out '())) (if (< i 0) out (loop (- i 1) (cons i out)))))
(define (part? doc) (and (pair? doc) (eq? (car doc) 'part)))

(define part-section "part")

(define (new-part name #!optional (scale "N"))
  (when (string=? name "") (rj-error "a part needs a name"))
  (list 'part (list 'format-version format-version) (list 'name name)
        (list 'scale scale) (list 'units 'inch)
        (list 'sketch)
        (list 'section (list 'name part-section))))

;; (maker name number), as an object's title has them.
(define (part-title p)
  (list (value p 'maker "") (value p 'name) (value p 'number "")))

(define (set-part-text p key text)
  (unless (memq key '(name maker number group scale))
    (rj-error "cannot edit ~a" key))
  (cond ((and (memq key '(name scale)) (string=? text ""))
         (rj-error "a part needs a ~a" key))
        ((string=? text "") (remove-entries p key))
        (else (set-entry p key text))))

;;; --- ends and routes ---------------------------------------------------------

(define track-tags '(straight curve cornu))

;; The track items mirrored from the sketch, in order.
(define (part-items p)
  (let ((s (entries p 'section)))
    (if (null? s)
        '()
        (keep (lambda (x) (and (pair? x) (memq (car x) track-tags) (entry x 'sketch)))
              (cdar s)))))

(define (wrap a) (- a (* 360.0 (floor (/ a 360.0)))))
(define (apart a b) (let ((d (abs (- (wrap a) (wrap b))))) (min d (- 360.0 d))))
;; Ends this close are one place, and headings this close the same way: loose
;; enough for parts read from drawings, whose pieces meet a little short and a
;; few degrees off.
(define near 0.01)
(define same-heading 10.0)
;; Pieces this close to in line are held so when a part is opened.
(define held-heading 0.5)

;; Every item end as (item-index end-index pos angle).
(define (item-ends items)
  (let loop ((l items) (i 0))
    (if (null? l)
        '()
        (append (let el ((es (entries (car l) 'end)) (k 0))
                  (if (null? es)
                      '()
                      (cons (list i k (args (car es) 'pos) (value (car es) 'angle))
                            (el (cdr es) (+ k 1)))))
                (loop (cdr l) (+ i 1))))))

;; The item ends at the same place, as lists, in the order first met.
(define (end-groups all)
  (let loop ((l all) (groups '()))
    (if (null? l)
        (reverse (map reverse groups))
        (let* ((e (car l))
               (g (let find ((gs groups))
                    (cond ((null? gs) #f)
                          ((< (dist (caddr (caar gs)) (caddr e)) near) (car gs))
                          (else (find (cdr gs)))))))
          (loop (cdr l)
                (if g
                    (map (lambda (x) (if (eq? x g) (cons e x) x)) groups)
                    (cons (list e) groups)))))))

;; The part's ends, as ((x y) angle): places where every track leaves the same
;; way, so that nothing runs on from them.
(define (part-ends p)
  (map (lambda (g) (list (caddr (car g)) (cadddr (car g))))
       (keep (lambda (g)
               (let ((a (cadddr (car g))))
                 (let all ((l g)) (or (null? l) (and (< (apart (cadddr (car l)) a) same-heading)
                                                     (all (cdr l)))))))
             (end-groups (item-ends (part-items p))))))

(define (end-index ends pos)
  (let loop ((l ends) (i 0))
    (cond ((null? l) #f)
          ((< (dist (caar l) pos) near) i)
          (else (loop (cdr l) (+ i 1))))))

;; Each way through, as (from-end to-end item-index ...), from an end to a
;; later one, going straight on wherever track meets: from an item's end on to
;; any other leaving the opposite way.
(define (part-routes p)
  (let* ((items (part-items p))
         (ends (part-ends p))
         (all (item-ends items))
         (groups (end-groups all))
         (group-of (lambda (pos) (let f ((gs groups))
                                   (cond ((null? gs) '())
                                         ((< (dist (caddr (caar gs)) pos) near) (car gs))
                                         (else (f (cdr gs)))))))
         (other-end (lambda (e) (let ((f (keep (lambda (x) (and (= (car x) (car e))
                                                                 (not (= (cadr x) (cadr e)))))
                                                 all)))
                                  (and (pair? f) (car f)))))
         (out '()))
    (define (walk start e path)
      ;; e is the end of an item being entered.
      (let ((far (other-end e)))
        (when (and far (not (memv (car e) path)))
          (let* ((path (cons (car e) path))
                 (at (end-index ends (caddr far))))
            (if at
                (when (> at start)
                  (set! out (cons (cons start (cons at (reverse path))) out)))
                (for-each (lambda (n) (walk start n path))
                          (keep (lambda (x) (and (not (= (car x) (car far)))
                                                 (< (apart (cadddr x) (+ 180.0 (cadddr far)))
                                                    same-heading)))
                                (group-of (caddr far)))))))))
    (let loop ((es ends) (i 0))
      (unless (null? es)
        (for-each (lambda (e) (walk i e '()))
                  (keep (lambda (x) (< (dist (caddr x) (caar es)) near)) all))
        (loop (cdr es) (+ i 1))))
    (reverse out)))

;;; --- the object -----------------------------------------------------------

(define (tidy v) (let ((r (/ (round (* v 1e7)) 1e7))) (if (= r 0.0) 0.0 r)))

;; A shape moved by f, a function of points, and turned by turn degrees.
(define (move-shape g f turn)
  (let* ((marks (shape-marks g))
         (b (shape-body g))
         (pt (lambda (x y) (map tidy (f (list x y)))))
         (moved
          (case (car b)
            ((track-line line table-edge benchwork dimension)
             (append (list (car b)) (apply pt (take2 (cdr b))) (apply pt (take2 (cdddr b)))
                     (list-tail b 5)))
            ((track-arc arc)
             (append (list (car b) (list-ref b 1)) (pt (list-ref b 2) (list-ref b 3))
                     (list (tidy (wrap (+ turn (list-ref b 4)))))
                     (list-tail b 5)))
            ((disc)
             (append (list 'disc (list-ref b 1)) (pt (list-ref b 2) (list-ref b 3)) (list-tail b 4)))
            ((text)
             (append (list 'text) (pt (list-ref b 1) (list-ref b 2))
                     (list (tidy (wrap (+ turn (list-ref b 3)))))
                     (list-tail b 4)))
            ((track-bezier bezier)
             (cons (car b) (let loop ((l (cdr b)))
                             (if (or (null? l) (null? (cdr l))) l
                                 (append (pt (car l) (cadr l)) (loop (cddr l)))))))
            ((polygon filled-polygon track-polyline)
             (cons (car b) (map (lambda (q) (apply pt q)) (cdr b))))
            (else b))))
    (append moved marks)))

(define (take2 l) (list (car l) (cadr l)))

;; A curve item as (track-arc r cx cy start sweep), compass, sweeping clockwise.
(define (curve-shape item)
  (let* ((c (args item 'center)) (r (value item 'radius))
         (es (entries item 'end))
         (p0 (args (car es) 'pos)) (p1 (args (cadr es) 'pos))
         (b0 (bearing c p0)) (b1 (bearing c p1))
         ;; The first end faces back along a clockwise sweep where it starts one.
         (first? (< (apart (value (car es) 'angle) (- b0 90.0)) 90.0)))
    (if first?
        (list 'track-arc r (car c) (cadr c) b0 (wrap (- b1 b0)))
        (list 'track-arc r (car c) (cadr c) b1 (wrap (- b0 b1))))))

(define (bearing from to)
  (wrap (/ (* 180.0 (atan (- (car to) (car from)) (- (cadr to) (cadr from)))) pi)))

(define (item-shape item)
  (case (car item)
    ((straight) (cons 'track-line (mapcat (lambda (e) (args e 'pos)) (entries item 'end))))
    ((curve) (curve-shape item))
    (else (cons 'track-polyline (cddr (car (item-polylines item)))))))

;; The drawing items: first the one mirroring the sketch's drawings and
;; labels, then any kept as they came from a part saved without a sketch.
(define (drawn-items p)
  (let* ((s (entries p 'section))
         (all (if (null? s) '()
                  (keep (lambda (x) (and (pair? x) (eq? (car x) 'drawing))) (cdar s)))))
    (append (keep drawing-item? all) (keep (lambda (x) (not (drawing-item? x))) all))))

;; The object a part is saved as, with where its origin lies in the sketch.
(define (part-object p)
  (let* ((items (part-items p))
         (ends (part-ends p))
         (routes (part-routes p))
         (drawn (drawn-items p))
         (_ (when (and (null? items) (null? drawn))
              (rj-error "the part has nothing drawn yet")))
         ;; The end most routes use, then the leftmost, is the origin.
         (uses (lambda (i) (length (keep (lambda (r) (or (= (car r) i) (= (cadr r) i))) routes))))
         (origin (and (pair? ends)
                      (let loop ((i 1) (best 0))
                        (if (= i (length ends))
                            best
                            (loop (+ i 1)
                                  (let ((ui (uses i)) (ub (uses best)))
                                    (if (or (> ui ub)
                                            (and (= ui ub) (< (car (car (list-ref ends i)))
                                                              (car (car (list-ref ends best))))))
                                        i best)))))))
         (order (if origin (cons origin (keep (lambda (i) (not (= i origin))) (iota (length ends)))) '()))
         (world-shapes (append (map item-shape items)
                               (mapcat (lambda (d)
                                         (let ((o (args d 'origin)) (a (value d 'angle 0.0)))
                                           (map (lambda (g) (move-shape g (lambda (q) (world o a q)) a))
                                                (args d 'geometry))))
                                       drawn)))
         (o (if origin
                (car (list-ref ends origin))
                (box-centre (mapcat (lambda (it) (map (lambda (pl) (cddr pl)) (item-polylines it)))
                                    (append items drawn)))))
         (turn (if origin (wrap (- 270.0 (cadr (list-ref ends origin)))) 0.0))
         (local (lambda (q) (world '(0.0 0.0) turn (list (- (car q) (car o)) (- (cadr q) (cadr o))))))
         (shapes (map (lambda (g) (move-shape g local turn)) world-shapes))
         (names (route-names (map (lambda (r) (list (car r) (cadr r))) routes) ends)))
    (append
     (list 'object (cons 'title (part-title p)) (list 'scale (value p 'scale))
           (list 'kind (if (null? ends) 'structure 'track)))
     (keep (lambda (e) (and (pair? e) (not (memq (car e) known-part-entries)))) (cdr p))
     (map (lambda (i)
            (let ((e (list-ref ends i)))
              (list 'end (cons 'pos (map tidy (local (car e))))
                    (list 'angle (tidy (wrap (+ turn (cadr e))))))))
          order)
     (map (lambda (r name) (cons 'path (cons name (map (lambda (i) (+ i 1)) (cddr r)))))
          routes names)
     (list (cons 'geometry shapes))
     (list (entry p 'sketch)
           (list 'sketch-origin (tidy (car o)) (tidy (cadr o)) (tidy turn))
           ;; How many shapes, from the first, the sketch makes; the rest are
           ;; kept as they came.
           (list 'sketch-shapes
                 (+ (length items)
                    (apply + (map (lambda (d) (length (args d 'geometry)))
                                  (keep drawing-item? drawn)))))))))

(define known-part-entries
  '(format-version name maker number group scale units sketch section))

(define (box-centre polylines)
  (let ((pts (concat polylines)))
    (if (null? pts)
        '(0.0 0.0)
        (list (/ (+ (smallest (map car pts)) (largest (map car pts))) 2.0)
              (/ (+ (smallest (map cadr pts)) (largest (map cadr pts))) 2.0)))))

;; The straightest route is Normal; with two, the other is Reverse.
(define (route-names routes ends)
  (let* ((turning (lambda (r)
                    (let ((a (cadr (list-ref ends (car r)))) (b (cadr (list-ref ends (cadr r)))))
                      (apart b (+ a 180.0)))))
         (ranked (sort (iota (length routes))
                       (lambda (i j) (< (turning (list-ref routes i)) (turning (list-ref routes j))))))
         (name-of (lambda (rank)
                    (cond ((= rank 0) "Normal")
                          ((= (length routes) 2) "Reverse")
                          (else (sprintf "Route ~a" (+ rank 1)))))))
    (map (lambda (i) (name-of (let f ((l ranked) (k 0)) (if (= (car l) i) k (f (cdr l) (+ k 1))))))
         (iota (length routes)))))

;; The routes' names, as part-routes lists them.
(define (part-route-names p)
  (route-names (map (lambda (r) (list (car r) (cadr r))) (part-routes p)) (part-ends p)))

;;; --- opening a part ---------------------------------------------------------

;; A part from an object of a parts file, in group (or #f), the file giving
;; scale where the object does not. An object saved from the editor brings its
;; sketch back; any other has its track lines and arcs made sketch track, held
;; where they meet, and its other shapes kept as they are.
(define (object->part o group file-scale)
  (let* ((t (args o 'title))
         (field (lambda (i) (if (> (length t) i) (list-ref t i) "")))
         (name (if (string=? (field 1) "") (field 0) (field 1)))
         (maker (if (string=? (field 1) "") "" (field 0)))
         (scale (value o 'scale file-scale))
         (sk (entry o 'sketch))
         (frame (if (and sk (entry o 'sketch-origin)) (args o 'sketch-origin) '(0.0 0.0 0.0)))
         (shapes (args o 'geometry))
         (track? (lambda (g) (memq (car g) '(track-line track-arc track-bezier track-polyline))))
         (others (cond ((not sk) (keep (lambda (g) (not (track? g))) shapes))
                       ((entry o 'sketch-shapes)
                        (let ((k (value o 'sketch-shapes)))
                          (if (<= k (length shapes)) (list-tail shapes k) '())))
                       (else (keep (lambda (g) (not (track? g))) shapes))))
         (_ (when (and (not sk) (pair? (keep (lambda (g) (memq (car g) '(track-bezier track-polyline)))
                                           shapes)))
              (rj-error "its track has curves the editor cannot change yet")))
         (sketch (or sk (shapes->sketch (keep track? shapes))))
         (base (append
                (list 'part (list 'format-version format-version) (list 'name name))
                (if (string=? maker "") '() (list (list 'maker maker)))
                (if (string=? (field 2) "") '() (list (list 'number (field 2))))
                (if group (list (list 'group group)) '())
                (list (list 'scale (or scale "N")) (list 'units 'inch))
                (keep (lambda (e) (and (pair? e)
                                       (not (memq (car e) '(title scale kind end path geometry sketch
                                                            sketch-origin sketch-shapes
                                                            library collection group from)))))
                      (cdr o))
                (list sketch)
                (list (append (list 'section (list 'name part-section))
                              (if (null? others)
                                  '()
                                  ;; Back where they were drawn: world = origin + turned back.
                                  (list (list 'drawing (list 'id 1)
                                              (list 'origin (car frame) (cadr frame))
                                              (list 'angle (wrap (- (caddr frame))))
                                              (cons 'geometry others)))))))))
    (sync-outlines base)))

;; Sketch track from track-line and track-arc shapes: ends meeting share a
;; point, and pieces meeting in line are held so.
;; Pieces are split where another starts partway along them, as a turnout's
;; diverging route leaves its straight, so that they meet at a point.
(define (split-shapes shapes)
  (let* ((tips (mapcat (lambda (g)
                         (let ((g (shape-body g)))
                           (if (eq? (car g) 'track-line)
                               (list (list (list-ref g 1) (list-ref g 2)) (list (list-ref g 3) (list-ref g 4)))
                               (let ((c (list (list-ref g 2) (list-ref g 3))) (r (list-ref g 1)))
                                 (list (on-circle c r (list-ref g 4))
                                       (on-circle c r (+ (list-ref g 4) (list-ref g 5))))))))
                       shapes)))
    (mapcat
     (lambda (g0)
       (let ((g (shape-body g0)))
         (if (eq? (car g) 'track-line)
             (let* ((a (list (list-ref g 1) (list-ref g 2))) (b (list (list-ref g 3) (list-ref g 4)))
                    (len (dist a b))
                    (ts (sort (keep (lambda (t) (< (* 2.0 near) (* t len) (- len (* 2.0 near))))
                                    (map (lambda (q)
                                           (if (< (segment-distance q a b) near)
                                               (/ (+ (* (- (car q) (car a)) (- (car b) (car a)))
                                                     (* (- (cadr q) (cadr a)) (- (cadr b) (cadr a))))
                                                  (* len len))
                                               -1.0))
                                         tips))
                              <))
                    (at (lambda (t) (list (+ (car a) (* t (- (car b) (car a))))
                                          (+ (cadr a) (* t (- (cadr b) (cadr a))))))))
               (let loop ((from 0.0) (l (append ts '(1.0))))
                 (if (null? l)
                     '()
                     (let ((p (at from)) (q (at (car l))))
                       (cons (list 'track-line (car p) (cadr p) (car q) (cadr q))
                             (loop (car l) (cdr l)))))))
             (let* ((r (list-ref g 1)) (c (list (list-ref g 2) (list-ref g 3)))
                    (s (list-ref g 4)) (w (list-ref g 5))
                    (ds (sort (keep (lambda (d) (< (* 2.0 near) (* (rad d) r) (- (* (rad w) r) (* 2.0 near))))
                                    (map (lambda (q)
                                           (if (< (abs (- (dist q c) r)) near)
                                               (wrap (- (bearing c q) s))
                                               -1.0))
                                         tips))
                              <)))
               (let loop ((from 0.0) (l (append ds (list w))))
                 (if (null? l)
                     '()
                     (cons (list 'track-arc r (car c) (cadr c) (wrap (+ s from)) (- (car l) from))
                           (loop (car l) (cdr l)))))))))
     shapes)))

(define (on-circle c r b) (list (+ (car c) (* r (sin (rad b)))) (+ (cadr c) (* r (cos (rad b))))))

(define (shapes->sketch shapes0)
  (let* ((shapes (split-shapes shapes0))
         (points '()) (next 0)
         (point! (lambda (q #!optional fresh)
                   (let ((f (and (not fresh)
                                 (let find ((l points))
                                   (cond ((null? l) #f)
                                         ((< (dist (cdar l) q) near) (caar l))
                                         (else (find (cdr l))))))))
                     (or f (begin (set! next (+ next 1))
                                  (set! points (cons (cons next q) points))
                                  next)))))
         (on (lambda (c r b) (list (+ (car c) (* r (sin (rad b)))) (+ (cadr c) (* r (cos (rad b)))))))
         ;; Each piece as (line id a b) or (arc id c a b), all marked track.
         (pieces
          (let loop ((l shapes) (li 0) (ai 0))
            (if (null? l)
                '()
                (let ((g (shape-body (car l))))
                  (if (eq? (car g) 'track-line)
                      (let ((a (point! (list (list-ref g 1) (list-ref g 2))))
                            (b (point! (list (list-ref g 3) (list-ref g 4)))))
                        (cons (list 'line (+ li 1) a b 'track) (loop (cdr l) (+ li 1) ai)))
                      (let* ((r (list-ref g 1)) (c (list (list-ref g 2) (list-ref g 3)))
                             (s (list-ref g 4)) (w (list-ref g 5))
                             ;; Anticlockwise from a to b: a where the clockwise sweep ends.
                             (a (point! (on c r (+ s w))))
                             (b (point! (on c r s)))
                             (cp (point! c #t)))
                        (cons (list 'arc (+ ai 1) cp a b 'track) (loop (cdr l) li (+ ai 1)))))))))
         (xy (lambda (id) (cdr (assv id points))))
         ;; The heading out of a piece at point id.
         (out (lambda (pc id)
                (if (eq? (car pc) 'line)
                    (let ((other (if (= id (caddr pc)) (cadddr pc) (caddr pc))))
                      (bearing (xy other) (xy id)))
                    (let* ((c (xy (caddr pc))) (b (bearing c (xy id)))
                           ;; Anticlockwise runs from a to b: leaving at b goes on anticlockwise.
                           (at-b (= id (list-ref pc 4))))
                      (wrap (if at-b (- b 90.0) (+ b 90.0)))))))
         (ends-of (lambda (pc) (if (eq? (car pc) 'line) (list (caddr pc) (cadddr pc))
                                   (list (cadddr pc) (list-ref pc 4)))))
         (cid 0)
         ;; Pieces meeting tangentially, either way, are held so: each to the
         ;; first before it at that point, so none is held twice.
         (in-line? (lambda (p q at) (or (< (apart (out p at) (out q at)) held-heading)
                                        (< (apart (out p at) (+ 180.0 (out q at))) held-heading))))
         (constraints
          (mapcat
           (lambda (pair)
             (let* ((p (car pair)) (q (cadr pair)) (at (caddr pair)))
               (set! cid (+ cid 1))
               (list
                (cond ((and (eq? (car p) 'line) (eq? (car q) 'line))
                       (list 'constraint cid 'parallel (caddr p) (cadddr p) (caddr q) (cadddr q)))
                      ((eq? (car p) 'line)
                       (list 'constraint cid 'tangent (caddr q) at (caddr p) (cadddr p)))
                      ((eq? (car q) 'line)
                       (list 'constraint cid 'tangent (caddr p) at (caddr q) (cadddr q)))
                      (else (list 'constraint cid 'tangent-arcs (caddr p) at (caddr q)))))))
           (let each ((l pieces) (before '()))
             (if (null? l)
                 '()
                 (append (mapcat (lambda (at)
                                   (let ((f (keep (lambda (p) (and (memv at (ends-of p)) (in-line? p (car l) at)))
                                                  (reverse before))))
                                     (if (pair? f) (list (list (car f) (car l) at)) '())))
                                 (ends-of (car l)))
                         (each (cdr l) (cons (car l) before))))))))
    (append (list 'sketch)
            (map (lambda (pt) (list 'point (car pt) (cadr pt) (caddr pt))) (reverse points))
            pieces
            constraints)))

;;; --- parts files ----------------------------------------------------------

(define (read-parts path)
  (let ((doc (read-sexp-file path)))
    (unless (and (pair? doc) (eq? (car doc) 'parts))
      (rj-error "~a is not a Railjoiner parts file" (pathname-strip-directory path)))
    (let ((v (value doc 'format-version #f)))
      (when (and (number? v) (> v parts-format))
        (rj-error "~a is format ~a; this Railjoiner reads up to ~a"
                  (pathname-strip-directory path) v parts-format)))
    doc))

;; Every object of a parts file as (title group object), in file order.
(define (file-objects doc)
  (mapcat (lambda (e)
            (cond ((not (pair? e)) '())
                  ((eq? (car e) 'object) (list (list (args e 'title) #f e)))
                  ((eq? (car e) 'group)
                   (map (lambda (o) (list (args o 'title) (value e 'name) o)) (entries e 'object)))
                  (else '())))
          (cdr doc)))

;; Each part's title and group, for choosing one to open.
(define (parts-file-titles path)
  (map (lambda (x) (list (car x) (cadr x))) (file-objects (read-parts path))))

;; The index'th part of a parts file, as a part, and its place in the file, as
;; file-objects gives it, for save-part to find it again.
(define (part-from-file path index)
  (let* ((doc (read-parts path))
         (all (file-objects doc)))
    (unless (and (exact-integer? index) (< -1 index (length all)))
      (rj-error "~a has no part ~a" (pathname-strip-directory path) index))
    (let ((x (list-ref all index)))
      (values (object->part (caddr x) (cadr x) (value doc 'scale #f)) x))))

(define (same-title? a b) (equal? (trim-title a) (trim-title b)))
(define (trim-title t)
  (let loop ((l (reverse t)))
    (if (and (pair? l) (string=? (car l) "")) (loop (cdr l)) (reverse l))))

;; Writes part p into the parts file at path, which is made if it is not
;; there. It replaces the part it came from, was, as part-from-file or an
;; earlier save gave it (#f for none), in place unless its group changed. Parts
;; of one title in different groups or scales are different parts; another
;; with all three the same is refused unless force says to replace it. Returns
;; where it was saved, as was is.
(define (save-part path p was force)
  (let* ((obj (part-object p))
         (title (part-title p))
         (group (value p 'group #f))
         (doc (if (file-exists? path)
                  (read-parts path)
                  (list 'parts (list 'format-version 1))))
         (all (file-objects doc))
         (scale-of (lambda (o) (value o 'scale (value doc 'scale #f))))
         (same-part? (lambda (x y) (and (same-title? (car x) (car y)) (equal? (cadr x) (cadr y))
                                        (equal? (scale-of (caddr x)) (scale-of (caddr y))))))
         (saved (list title group obj))
         ;; As it was read; or changed since, in another window say, by name.
         (old (and was (let ((exact (keep (lambda (x) (equal? x was)) all))
                             (alike (keep (lambda (x) (same-part? x was)) all)))
                         (cond ((pair? exact) (car exact)) ((pair? alike) (car alike)) (else #f)))))
         (clash (keep (lambda (x) (and (not (eq? x old)) (same-part? x saved))) all)))
    (when (and (pair? clash) (not force))
      (rj-error "exists: ~a in ~a" (string-intersperse (keep (lambda (t) (not (string=? t ""))) title) " ")
                (pathname-strip-directory path)))
    (let* ((gone? (lambda (o) (pair? (keep (lambda (c) (eq? (caddr c) o)) (if old (cons old clash) clash)))))
           (in-place (and old (equal? (cadr old) group) (caddr old)))
           ;; Replaced where it was, or taken out to be added below.
           (swap (lambda (o) (cond ((eq? o in-place) obj) ((gone? o) #f) (else o))))
           (doc1 (let loop ((l (cdr doc)))
                   (cond ((null? l) '())
                         ((and (pair? (car l)) (eq? (caar l) 'object))
                          (let ((o (swap (car l)))) (if o (cons o (loop (cdr l))) (loop (cdr l)))))
                         ((and (pair? (car l)) (eq? (caar l) 'group))
                          (cons (keep (lambda (x) x)
                                      (map (lambda (x) (if (and (pair? x) (eq? (car x) 'object)) (swap x) x))
                                           (car l)))
                                (loop (cdr l))))
                         (else (cons (car l) (loop (cdr l)))))))
           (doc2 (cond (in-place (cons 'parts doc1))
                       ((not group) (append (cons 'parts doc1) (list obj)))
                       ((pair? (keep (lambda (e) (and (pair? e) (eq? (car e) 'group)
                                                      (equal? (value e 'name) group)))
                                     doc1))
                        (cons 'parts
                              (map (lambda (e) (if (and (pair? e) (eq? (car e) 'group)
                                                        (equal? (value e 'name) group))
                                                   (append e (list obj))
                                                   e))
                                   doc1)))
                       (else (append (cons 'parts doc1) (list (list 'group (list 'name group) obj))))))
           ;; A group left empty goes, unless it holds something else.
           (doc3 (keep (lambda (e) (not (and (pair? e) (eq? (car e) 'group)
                                             (null? (remove-entries (cdr e) 'name)))))
                       doc2)))
      (when (and (pathname-directory path) (not (directory-exists? (pathname-directory path))))
        (rj-error "there is no folder ~a" (pathname-directory path)))
      ;; Comments at the head of the file, such as whose parts these are,
      ;; stay; the rest of the file is written afresh.
      (let ((head (if (file-exists? path) (head-comments path) "")))
        (write-text-file path (string-append head (write-sexp-string doc3))))
      saved)))

;; The lines of comment, and blank lines, before a file's first entry.
(define (head-comments path)
  (call-with-input-file path
    (lambda (in)
      (let loop ((out '()))
        (let ((line (read-line in)))
          (if (and (string? line)
                   (let ((t (string-trim-both line)))
                     (or (string=? t "") (char=? (string-ref t 0) #\;))))
              (loop (cons line out))
              (apply string-append (map (lambda (l) (string-append l "\n")) (reverse out)))))))
    #:binary))

(define (string-trim-both s)
  (let loop ((a 0) (b (string-length s)))
    (cond ((and (< a b) (char-whitespace? (string-ref s a))) (loop (+ a 1) b))
          ((and (< a b) (char-whitespace? (string-ref s (- b 1)))) (loop a (- b 1)))
          (else (substring s a b)))))

) ; module
