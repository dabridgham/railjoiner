;;; model.scm - modules, sections, endplates and layouts, plus load and save.
;;;
;;; Pure Scheme, with no UI. Distances are inches. Angles are compass degrees,
;;; matching XTrackCAD: 0 is +y, 90 is +x, clockwise. The format is described in
;;; docs/file-format.md.

(module rj-model
  (format-version
   document-errors load-document save-document
   new-id make-module make-section module-id module-name module-revision
   module-sections module-endplates bump-revision
   add-section add-endplate add-joint separable-joints add-track set-mss set-needs-power
   default-bridge-depth bridge-depth set-bridge-depth
   make-layout layout-modules layout-places layout-connections
   parts-format layout-admit other-ids
   layout-add-module layout-connect layout-updates layout-update-module
   make-venue venue-labels layout-venue layout-set-venue)

(import scheme
        (chicken base) (chicken format) (chicken random) (chicken string)
        rj-sexp rj-node)

;; Bump only for changes old programs cannot read. New optional entries do not
;; need a bump, because unknown entries are preserved.
(define format-version 1)

;; The same for parts files.
(define parts-format 1)

;;; --- schema ---------------------------------------------------------------

(define specs
  '((module
     (format-version 1 1 positive-integer)
     (id 1 1 nonempty-string)
     (name 1 1 nonempty-string)
     (owner 0 1 string)
     (revision 1 1 positive-integer)
     (units 1 1 (enum inch))
     (standard 1 1 symbol)
     (scale 0 1 string)
     (subtitle 0 1 string)
     (mss 0 1 (enum crossover cascade))
     (needs-power 0 1 boolean)
     (bridge-depth 0 1 number)
     (sketch 0 1 node)
     (section 1 #f node)
     (joint 0 #f node)
     (endplate 0 #f node)
     (label 0 #f node))
    (sketch)
    (section
     (name 1 1 nonempty-string)
     (corners 0 1 any)
     (outline 0 1 points)
     (sides 0 1 any)
     (straight 0 #f node)
     (curve 0 #f node)
     (cornu 0 #f node)
     (bezier 0 #f node)
     (turnout 0 #f node)
     (turntable 0 #f node)
     (drawing 0 #f node)
     (signal 0 #f node))
    (joint
     (sections 1 1 string-pair)
     (corners 0 1 any)
     (line 0 1 points)
     (separable 0 1 boolean))
    (endplate
     (name 1 1 nonempty-string)
     (section 1 1 nonempty-string)
     (pos 1 1 point)
     (angle 1 1 number)
     (track 0 #f integer)
     (proposed 0 1 any))
    (end
     (pos 1 1 point)
     (angle 1 1 number)
     (to 0 1 integer)
     (elevation 0 1 number)
     (radius 0 1 number)
     (center 0 1 point))
    (straight (id 1 1 integer) (end 2 2 node))
    (curve
     (id 1 1 integer) (center 1 1 point) (radius 1 1 number) (end 2 2 node))
    (cornu (id 1 1 integer) (end 2 2 node))
    (bezier (id 1 1 integer) (control 1 1 points) (end 2 2 node))
    (turnout
     (id 1 1 integer) (title 1 1 string) (origin 1 1 point)
     (angle 1 1 number) (end 1 #f node))
    (turntable
     (id 1 1 integer) (center 1 1 point) (radius 1 1 number) (end 0 #f node))
    (drawing
     (id 1 1 integer) (origin 1 1 point) (angle 1 1 number))
    (signal
     (id 1 1 integer) (pos 1 1 point) (angle 1 1 number))
    (venue
     (format-version 1 1 positive-integer)
     (id 1 1 nonempty-string)
     (name 1 1 nonempty-string)
     (revision 1 1 positive-integer)
     (units 1 1 (enum inch))
     (display-units 0 1 (enum feet metres))
     (sketch 0 1 node)
     (section 0 #f node)
     (joint 0 #f node)
     (label 0 #f node))
    (part
     (format-version 1 1 positive-integer)
     (name 1 1 nonempty-string)
     (maker 0 1 string)
     (number 0 1 string)
     (group 0 1 nonempty-string)
     (scale 1 1 nonempty-string)
     (units 1 1 (enum inch))
     (sketch 0 1 node)
     (section 1 1 node)
     (label 0 #f node))
    (label
     (text 1 1 string)
     (pos 1 1 point)
     (size 0 1 number)
     (angle 0 1 number)
     (colour 0 1 string))
    (layout
     (format-version 1 1 positive-integer)
     (name 1 1 nonempty-string)
     (drawn-by 0 1 string)
     (paper 0 1 (enum letter legal tabloid a4 a3))
     (print-crop 0 1 boolean)
     (aisle 0 1 number)
     (hall 0 1 points)
     (venue 0 1 node)
     (module 0 #f node)
     (place 0 #f node)
     (connect 0 #f node))
    (place
     (instance 1 1 nonempty-string)
     (module 1 1 nonempty-string)
     (revision 1 1 positive-integer)
     (pos 1 1 point)
     (angle 1 1 number)
     (group 0 1 nonempty-string)
     (sections 0 1 any))
    (connect
     (from 1 1 string-pair)
     (to 1 1 string-pair))))

;;; --- whole-document checks -------------------------------------------------

(define (duplicates l)
  (let loop ((l l) (seen '()) (dups '()))
    (cond ((null? l) (reverse dups))
          ((member (car l) dups) (loop (cdr l) seen dups))
          ((member (car l) seen) (loop (cdr l) seen (cons (car l) dups)))
          (else (loop (cdr l) (cons (car l) seen) dups)))))


(define (duplicate-errors what vals)
  (map (lambda (d) (sprintf "duplicate ~a ~s" what d)) (duplicates vals)))

(define track-kinds '(straight curve cornu bezier turnout turntable))

(define (section-track s)
  (keep (lambda (x) (and (pair? x) (memq (car x) track-kinds))) (cdr s)))

(define (module-track m) (mapcat section-track (module-sections m)))

(define (module-errors m)
  (let* ((sections (module-sections m))
         (names (map (lambda (s) (value s 'name)) sections))
         (track (module-track m))
         (ids (map (lambda (t) (value t 'id)) track))
         (plates (module-endplates m))
         (name-known? (lambda (n) (member n names))))
    (append
     (duplicate-errors "section name" names)
     (duplicate-errors "track id" ids)
     (duplicate-errors "endplate name"
                       (map (lambda (e) (value e 'name)) plates))
     (mapcat
      (lambda (e)
        (append
         (if (name-known? (value e 'section))
             '()
             (list (sprintf "endplate ~s: no section named ~s"
                            (value e 'name) (value e 'section))))
         (mapcat
          (lambda (t)
            (if (memv (cadr t) ids)
                '()
                (list (sprintf "endplate ~s: no track ~a"
                               (value e 'name) (cadr t)))))
          (entries e 'track))))
      plates)
     (mapcat
      (lambda (j)
        (mapcat
         (lambda (n)
           (if (name-known? n) '()
               (list (sprintf "joint: no section named ~s" n))))
         (args j 'sections)))
      (entries m 'joint))
     (mapcat
      (lambda (t)
        (mapcat
         (lambda (e)
           (let ((to (value e 'to #f)))
             (if (or (not to) (memv to ids))
                 '()
                 (list (sprintf "track ~a: connects to missing track ~a"
                                (value t 'id) to)))))
         (entries t 'end)))
      track))))

(define (embedded-key m) (cons (module-id m) (module-revision m)))

(define (venue-errors v)
  (duplicate-errors "area name" (map (lambda (s) (value s 'name)) (entries v 'section))))

(define (layout-errors s)
  (let* ((mods (layout-modules s))
         (places (layout-places s))
         (keys (map embedded-key mods))
         (instances (map (lambda (p) (value p 'instance)) places))
         (plate-names
          (lambda (inst)
            (let ((p (find-place s inst)))
              (if p
                  (let ((m (placed-module s p)))
                    (if m
                        (append
                         (map (lambda (e) (value e 'name)) (module-endplates m))
                         ;; A piece of a separable module also has an endplate
                         ;; at each separable joint, named "own/other".
                         (if (entry p 'sections)
                             (mapcat cdr (separable-joints m))
                             '()))
                        '()))
                  '()))))
         (ends (mapcat (lambda (c) (list (args c 'from) (args c 'to)))
                       (layout-connections s))))
    (append
     (let ((v (layout-venue s)))
       (cond ((not v) '())
             ((> (value v 'format-version) format-version)
              (list (sprintf "venue ~s was saved by a newer Railjoiner" (value v 'name))))
             (else (venue-errors v))))
     (duplicate-errors "instance" instances)
     (duplicate-errors "embedded module" keys)
     (mapcat
      (lambda (m)
        (if (> (value m 'format-version) format-version)
            (list (sprintf "module ~s was saved by a newer Railjoiner"
                           (module-name m)))
            (module-errors m)))
      mods)
     (mapcat
      (lambda (p)
        (if (placed-module s p)
            '()
            (list (sprintf "place ~s: module ~a revision ~a is not embedded"
                           (value p 'instance) (value p 'module)
                           (value p 'revision)))))
      places)
     (mapcat
      (lambda (e)
        (let ((inst (car e)) (plate (cadr e)))
          (cond ((not (member inst instances))
                 (list (sprintf "connection: no instance ~s" inst)))
                ((not (member plate (plate-names inst)))
                 (list (sprintf "connection: ~s has no endplate ~s"
                                inst plate)))
                (else '()))))
      ends)
     (map (lambda (e)
            (sprintf "endplate ~s of ~s is connected more than once"
                     (cadr e) (car e)))
          (duplicates ends)))))

;; All problems with a document, as a list of messages.
(define (document-errors doc)
  (case (and (pair? doc) (car doc))
    ((module)
     (let ((e (validate-node specs doc 'module)))
       (if (null? e) (module-errors doc) e)))
    ((layout)
     (let ((e (validate-node specs doc 'layout)))
       (if (null? e) (layout-errors doc) e)))
    ((venue)
     (let ((e (validate-node specs doc 'venue)))
       (if (null? e) (venue-errors doc) e)))
    ;; A part being drawn, which is saved into a parts file (see rj-part).
    ((part)
     (let ((e (validate-node specs doc 'part)))
       (if (null? e) (module-errors doc) e)))
    (else (list "not a Railjoiner module, layout or venue"))))

;;; --- load and save --------------------------------------------------------

(define (check-version doc)
  (let ((v (value doc 'format-version #f)))
    (cond ((not (exact-integer? v))
           (rj-error "file has no format-version"))
          ((> v format-version)
           (rj-error "file is format ~a; this Railjoiner reads up to ~a"
                     v format-version))
          ;; Older formats would be migrated here; none exist yet.
          (else doc))))

(define (fail-if-errors doc path)
  (let ((errors (document-errors doc)))
    (unless (null? errors)
      (rj-error "~a:\n  ~a" path (string-intersperse errors "\n  ")))))

(define (load-document path)
  (let ((doc (read-sexp-file path)))
    (unless (and (pair? doc) (memq (car doc) '(module layout venue)))
      (rj-error "~a: not a Railjoiner module, layout or venue" path))
    (check-version doc)
    (fail-if-errors doc path)
    doc))

;; An invalid document is refused, leaving any existing file untouched.
(define (save-document path doc)
  (fail-if-errors doc path)
  (write-sexp-file path doc))

;;; --- modules --------------------------------------------------------------

(define hex "0123456789abcdef")

(define (new-id)
  (let* ((b (random-bytes (make-string 16)))
         (out (make-string 32)))
    (do ((i 0 (+ i 1))) ((= i 16) out)
      (let ((v (char->integer (string-ref b i))))
        (string-set! out (* 2 i) (string-ref hex (quotient v 16)))
        (string-set! out (+ 1 (* 2 i)) (string-ref hex (modulo v 16)))))))

(define (make-section name . items) (append (list 'section (list 'name name)) items))

(define (make-module name #!key (id (new-id)) owner (standard 'free-mon)
                     (sections (list (make-section "main"))))
  (append
   (list 'module
         (list 'format-version format-version)
         (list 'id id)
         (list 'name name))
   (if owner (list (list 'owner owner)) '())
   (list (list 'revision 1)
         (list 'units 'inch)
         (list 'standard standard))
   sections))

(define (module-id m) (value m 'id))
(define (module-name m) (value m 'name))
(define (module-revision m) (value m 'revision))
(define (module-sections m) (entries m 'section))
(define (module-endplates m) (entries m 'endplate))

(define (bump-revision m) (set-entry m 'revision (+ 1 (module-revision m))))

(define (add-section m s) (add-entry m s))

(define (add-endplate m name section x y angle)
  (add-entry m (list 'endplate (list 'name name) (list 'section section)
                     (list 'pos x y) (list 'angle angle))))

;; The separable joints, each (joint name back): what a piece calls its endplate
;; there, "own/other", from the first section and from the second. A second
;; joint between the same two is numbered, "own/other (2)".
(define (separable-joints m)
  (let loop ((l (entries m 'joint)) (seen '()) (out '()))
    (cond ((null? l) (reverse out))
          ((not (eq? (value (car l) 'separable #f) #t)) (loop (cdr l) seen out))
          (else
           (let* ((a (car (args (car l) 'sections))) (b (cadr (args (car l) 'sections)))
                  (n (+ 1 (length (keep (lambda (s) (or (equal? s (list a b)) (equal? s (list b a)))) seen))))
                  (tail (if (> n 1) (sprintf " (~a)" n) "")))
             (loop (cdr l) (cons (list a b) seen)
                   (cons (list (car l) (sprintf "~a/~a~a" a b tail) (sprintf "~a/~a~a" b a tail)) out)))))))

;; The indexes of records XTrackCAD gave a module that import does not
;; understand, a note's say. Track is not to be numbered the same.
(define (other-ids m)
  (mapcat (lambda (r)
            (let* ((f (if (and (pair? (cdr r)) (string? (cadr r))) (string-split (cadr r)) '()))
                   (n (and (> (length f) 1) (string->number (cadr f)))))
              (if (exact-integer? n) (list n) '())))
          (entries m 'xtc-other)))

(define (add-joint m a b) (add-entry m (list 'joint (list 'sections a b))))

(define (add-track m section-name item)
  (replace-entries m 'section
                   (lambda (s)
                     (if (equal? (value s 'name) section-name)
                         (add-entry s item)
                         s))))

;; kind is crossover, cascade or #f for none.
(define (set-mss m kind)
  (if kind (set-entry m 'mss kind) (remove-entries m 'mss)))

;; A module needing a power outlet of its own at a show, as for lighting or a
;; yard's controls. Only #t is written.
(define (set-needs-power m on)
  (if on (set-entry m 'needs-power #t) (remove-entries m 'needs-power)))

;; How deep a bridge carrying track over track is taken to be, from its
;; railhead to its underside, for the clearance below it: the module's own
;; figure, or a typical N scale one. #f takes the module's away.
(define default-bridge-depth 0.25)
(define (bridge-depth m)
  (let ((v (value m 'bridge-depth #f)))
    (if (and (number? v) (>= v 0)) (exact->inexact v) default-bridge-depth)))
(define (set-bridge-depth m v)
  (cond ((not v) (remove-entries m 'bridge-depth))
        ((or (not (number? v)) (< v 0)) (rj-error "a bridge's depth is a length of 0 or more"))
        (else (set-entry m 'bridge-depth (exact->inexact v)))))

;;; --- venues ---------------------------------------------------------------
;;;
;;; The space a layout goes in. Its sketch's edges are walls; each area they
;;; close off is a section, the room or, inside it, an obstruction.

;; units is feet or metres, for showing sizes; the file is in inches anyway.
(define (make-venue name #!key (id (new-id)) (units 'feet) sketch (sections '()))
  (append
   (list 'venue
         (list 'format-version format-version)
         (list 'id id)
         (list 'name name)
         (list 'revision 1)
         (list 'units 'inch)
         (list 'display-units units))
   (if sketch (list sketch) '())
   sections))

(define (venue-labels v) (entries v 'label))

;;; --- layouts --------------------------------------------------------------

(define (make-layout name)
  (list 'layout (list 'format-version format-version) (list 'name name)))

(define (layout-modules s) (entries s 'module))
(define (layout-places s) (entries s 'place))
(define (layout-connections s) (entries s 'connect))

(define (find-place s instance)
  (let ((f (keep (lambda (p) (equal? (value p 'instance) instance))
                 (layout-places s))))
    (and (pair? f) (car f))))

(define (find-embedded s id revision)
  (let ((f (keep (lambda (m) (equal? (embedded-key m) (cons id revision)))
                 (layout-modules s))))
    (and (pair? f) (car f))))

(define (placed-module s place)
  (find-embedded s (value place 'module) (value place 'revision)))

;; The venue the layout is in: a copy, so the file is complete when shared.
(define (layout-venue s) (entry s 'venue))

(define (layout-set-venue s v)
  (let ((s1 (remove-entries s 'venue)))
    (if v (add-entry s1 v) s1)))

;; The module as layout s is to hold it. Ids and revisions tell embedded copies
;; apart, but two files can share both and yet differ, as copies made outside
;; Railjoiner do; then the newcomer gets an id of its own, unless a copy just
;; like it is there already.
(define (layout-admit s m)
  (let ((same (find-embedded s (module-id m) (module-revision m)))
        (rest (lambda (x) (remove-entries x 'id))))
    (if (or (not same) (equal? same m))
        m
        (let ((twin (keep (lambda (x) (equal? (rest x) (rest m))) (layout-modules s))))
          (if (pair? twin) (car twin) (set-entry m 'id (new-id)))))))

;; Places a module, embedding a copy unless that revision is already embedded.
(define (layout-add-module s m instance x y angle)
  (let ((with-copy (if (find-embedded s (module-id m) (module-revision m))
                       s
                       (add-entry s m))))
    (add-entry with-copy
               (list 'place (list 'instance instance)
                     (list 'module (module-id m))
                     (list 'revision (module-revision m))
                     (list 'pos x y) (list 'angle angle)))))

(define (layout-connect s a plate-a b plate-b)
  (add-entry s (list 'connect (list 'from a plate-a) (list 'to b plate-b))))

;; Compares placed modules with a library, a list of modules. Returns entries
;; of (instance name placed-revision newest-revision).
(define (layout-updates s library)
  (define (newest id)
    (foldl (lambda (best m)
             (if (equal? (module-id m) id)
                 (max best (module-revision m))
                 best))
           0 library))
  (mapcat
   (lambda (p)
     (let ((id (value p 'module)) (rev (value p 'revision)))
       (if (> (newest id) rev)
           (list (list (value p 'instance)
                       (module-name (placed-module s p))
                       rev (newest id)))
           '())))
   (layout-places s)))

;; Moves every placement of this module to the given revision, and drops any
;; older embedded copy. Connections to endplates that no longer exist are
;; removed. Returns two values: the new layout and the removed connections.
(define (layout-update-module s m)
  (let* ((id (module-id m))
         (rev (module-revision m))
         (plates (map (lambda (e) (value e 'name)) (module-endplates m)))
         (instances (map (lambda (p) (value p 'instance))
                         (keep (lambda (p) (equal? (value p 'module) id))
                               (layout-places s))))
         (gone? (lambda (end)
                  (and (member (car end) instances)
                       (not (member (cadr end) plates)))))
         (dropped (keep (lambda (c) (or (gone? (args c 'from))
                                        (gone? (args c 'to))))
                        (layout-connections s)))
         (s1 (replace-entries s 'module
                              (lambda (x)
                                (if (equal? (module-id x) id) #f x))))
         (s2 (add-entry s1 m))
         (s3 (replace-entries s2 'place
                              (lambda (p)
                                (if (equal? (value p 'module) id)
                                    (set-entry p 'revision rev)
                                    p))))
         (s4 (replace-entries s3 'connect
                              (lambda (c) (if (member c dropped) #f c)))))
    (values s4 dropped)))

) ; module
