;;; library.scm - static objects: turnouts, sectional track, buildings and the
;;; like, read from Railjoiner's own parts files (.rjp) and from XTrackCAD's
;;; parameter files. Pure Scheme, no UI.
;;;
;;; Each object is
;;;
;;;   (object (title "Peco-55" "Small Right" "SL-E391F") (scale "N")
;;;           (kind track) (library "XTrackCAD")
;;;           (collection "Peco N Scale Code 55 Finescale Track")
;;;           (group "Peco Code 55 - Turnouts") (from "N-PecoCode55Finescale.xtp")
;;;           (end (pos 0.0 0.0) (angle 270.0)) ...
;;;           (path "Normal" 1 2) ...
;;;           (geometry ...))
;;;
;;; with its ends and shapes in its own coordinates, as a placed turnout keeps
;;; its shapes. A library holds collections, each of groups. A parts file is
;;; one collection, written as a module is (see docs/file-format.md, "Parts
;;; files"), its objects as above less where they came from, which the file
;;; gives. XTrackCAD's files are GPL, so they are never bundled: they are read
;;; where the person's own install keeps them. Each is a collection, named by
;;; CONTENTS, and SUBCONTENTS starts a group; each TURNOUT record (track, with
;;; ends) and STRUCTURE record (a drawing, such as a building) becomes an
;;; object. See docs/file-format.md, "Objects".

(module rj-library
  (library-files parts-files library-objects parts-objects library-catalogue
   object-title-text)

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken pathname)
        (chicken format) (chicken sort) (chicken string)
        rj-sexp rj-node rj-model rj-xtc)


;; The files in dirs with the extension given, sorted by path.
(define (files-in dirs ext)
  (sort (mapcat (lambda (d)
                  (map (lambda (f) (make-pathname d f))
                       (keep (lambda (f) (equal? (path-ending f) ext)) (directory d))))
                dirs)
        string<?))

(define (library-files dirs) (files-in dirs "xtp"))
(define (parts-files dirs) (files-in dirs "rjp"))

;; Whether a line's first field starts with word, told without reading the rest
;; of it: most lines of the parameter files are passed over so.
(define (starts? line word)
  (let ((n (string-length line)) (w (string-length word)))
    (let skip ((i 0))
      (cond ((>= i n) #f)
            ((char-whitespace? (string-ref line i)) (skip (+ i 1)))
            ((> (+ i w) n) #f)
            (else (let same ((k 0))
                    (or (= k w)
                        (and (char=? (string-ref line (+ i k)) (string-ref word k))
                             (same (+ k 1))))))))))

(define (first-field line)
  (let ((f (tokens line))) (if (pair? f) (car f) "")))

;; A record runs from its header to a line starting END.
(define (closes? line)
  (starts? line "END"))

;; The TURNOUT and STRUCTURE records of one file in the scale asked for, as
;; objects. A record that cannot be read is passed over. A file is a
;; collection, named by its CONTENTS line (the last, where it has several),
;; and SUBCONTENTS lines start groups within it.
(define (library-objects path scale)
  (let-values (((lines crlf recoded) (read-xtc-lines path)))
    (let* ((from (pathname-strip-directory path))
           (collection (or (last-contents lines) (pathname-strip-extension from))))
      (let loop ((l lines) (group #f) (out '()))
        (if (null? l)
            (reverse out)
            (let* ((line (car l)) (f (if (or (starts? line "TURNOUT") (starts? line "STRUCTURE") (starts? line "SUBCONTENTS"))
                                        (tokens line)
                                        '()))
                   (tag (if (pair? f) (car f) "")))
              (cond
               ((string=? tag "SUBCONTENTS")
                (loop (cdr l) (string-intersperse (cdr f) " ") out))
               ((and (member tag '("TURNOUT" "STRUCTURE")) (>= (length f) 3)
                     (string=? (cadr f) scale))
                (let body ((r (cdr l)) (acc '()))
                  (cond ((null? r) (loop r group out))
                        ((closes? (car r))
                         (let ((o (record->object f (reverse acc) from collection group)))
                           (loop (cdr r) group (if o (cons o out) out))))
                        (else (body (cdr r) (cons (car r) acc))))))
               (else (loop (cdr l) group out)))))))))

(define (last-contents lines)
  (let loop ((l lines) (found #f))
    (if (null? l)
        found
        (let ((f (if (starts? (car l) "CONTENTS") (tokens (car l)) '())))
          (loop (cdr l)
                (if (and (pair? f) (string=? (car f) "CONTENTS") (pair? (cdr f)))
                    (string-intersperse (cdr f) " ")
                    found))))))

(define (record->object head body from collection group)
  (handle-exceptions e
    (if (rj-error? e) #f (abort e))
    (let ((ends (mapcat (lambda (line)
                          (let ((f (tokens line)))
                            (if (and (pair? f) (string=? (car f) "E") (>= (length f) 4))
                                (list (list 'end (list 'pos (num f 1) (num f 2))
                                            (list 'angle (num f 3))))
                                '())))
                        body))
          (geometry (lenient-segments body 5))
          (track (string=? (car head) "TURNOUT")))
      (and (if track (pair? ends) (pair? geometry))
           (append (list 'object
                         (cons 'title (title-fields (caddr head)))
                         (list 'scale (cadr head))
                         (list 'kind (if track 'track 'structure))
                         (list 'library "XTrackCAD")
                         (list 'collection collection))
                   (if group (list (list 'group group)) '())
                   (list (list 'from from))
                   ends
                   (paths body)
                   (if (null? geometry) '() (list (cons 'geometry geometry))))))))

;; Shapes, passing over a line that cannot be read, as where a file has a typo
;; such as 0..000000: the rest of a building is still worth having.
(define (lenient-segments body tries)
  (handle-exceptions e
    (if (and (rj-error? e) (> tries 0))
        (let ((bad (first-bad body)))
          (if bad
              (lenient-segments (remove-line body bad) (- tries 1))
              (abort e)))
        (abort e))
    (decode-segments body (lambda (tag) #f))))

;; The first line that cannot be read on its own, other than a polygon's.
(define (first-bad body)
  (let loop ((l body))
    (cond ((null? l) #f)
          ((member (first-field (car l)) '("F" "F3" "F4" "Y3" "Y4")) (loop (cdr l)))
          ((handle-exceptions e #t (decode-segments (list (car l)) (lambda (t) #f)) #f) (car l))
          (else (loop (cdr l))))))

(define (remove-line body line)
  (let loop ((l body))
    (cond ((null? l) '())
          ((eq? (car l) line) (cdr l))
          (else (cons (car l) (loop (cdr l)))))))

;;; --- parts files ----------------------------------------------------------


(define parts-specs
  '((parts
     (format-version 1 1 positive-integer)
     (library 0 1 nonempty-string)
     (collection 0 1 nonempty-string)
     (scale 0 1 nonempty-string)
     (group 0 #f node)
     (object 0 #f node))
    (group
     (name 1 1 nonempty-string)
     (object 0 #f node))
    (object
     (title 1 1 string)
     (scale 0 1 nonempty-string)
     (kind 0 1 (enum track structure))
     (end 0 #f node)
     (path 0 #f nonempty-string)
     (geometry 0 1 any))
    (end
     (pos 1 1 point)
     (angle 1 1 number))))

;; What is wrong with an object beyond its entries' types, or #f.
(define (object-problem o)
  (let* ((worded (every? string? (args o 'title)))
         (title (if worded (object-title-text o) (sprintf "~s" (args o 'title))))
         (ends (entries o 'end))
         (shapes (args o 'geometry))
         (n (length shapes)))
    (cond ((not worded)
           (sprintf "object ~s: its title is maker, name and part number, each a string" title))
          ((string=? title "")
           (sprintf "an object has no name"))
          ((not (every? (lambda (s) (and (pair? s) (symbol? (car s)))) shapes))
           (sprintf "object ~s: each shape is a list such as (track-line x0 y0 x1 y1)" title))
          ((and (eq? (value o 'kind 'track) 'track) (null? ends))
           (sprintf "object ~s: track needs at least one end" title))
          ((and (eq? (value o 'kind 'track) 'structure) (null? shapes))
           (sprintf "object ~s: a structure needs geometry" title))
          ((let loop ((ps (entries o 'path)))
             (and (pair? ps)
                  (if (every? (lambda (i) (and (exact-integer? i) (<= 1 i n))) (cddar ps))
                      (loop (cdr ps))
                      (car ps))))
           => (lambda (p) (sprintf "object ~s: path ~s names shapes 1 to ~a only" title (cadr p) n)))
          (else #f))))

(define (every? pred l) (or (null? l) (and (pred (car l)) (every? pred (cdr l)))))

;; The objects of a parts file in the scale asked for, each told where it came
;; from: the file's library (Railjoiner unless it says), its collection (the
;; file's name unless it says) and its group. An object without a scale takes
;; the file's. A file that is not a parts file, or any object in it that is not
;; right, is an error naming the problem.
(define (parts-objects path scale)
  (let ((doc (read-sexp-file path))
        (from (pathname-strip-directory path)))
    (unless (and (pair? doc) (eq? (car doc) 'parts))
      (rj-error "not a Railjoiner parts file"))
    (let ((v (value doc 'format-version #f)))
      (unless (exact-integer? v) (rj-error "file has no format-version"))
      (when (> v parts-format)
        (rj-error "file is format ~a; this Railjoiner reads up to ~a" v parts-format)))
    (let ((errors (validate-node parts-specs doc 'parts)))
      (when (pair? errors) (rj-error "~a" (car errors))))
    (let ((library (value doc 'library "Railjoiner"))
          (collection (value doc 'collection (pathname-strip-extension from)))
          (default-scale (value doc 'scale #f)))
      (define (take o group)
        (let ((p (object-problem o)))
          (when p (rj-error "~a" p)))
        (let ((sc (value o 'scale default-scale)))
          (unless sc (rj-error "object ~s has no scale, nor has the file" (object-title-text o)))
          (and (equal? sc scale)
               (append (list 'object
                             (entry o 'title)
                             (list 'scale sc)
                             (list 'kind (value o 'kind (if (null? (entries o 'end)) 'structure 'track)))
                             (list 'library library)
                             (list 'collection collection))
                       (if group (list (list 'group group)) '())
                       (list (list 'from from))
                       ;; The sketch a part was drawn from is the editor's alone.
                       (keep (lambda (e) (not (and (pair? e) (memq (car e) '(title scale kind library collection group from
                                                                              sketch sketch-origin sketch-shapes
                                                                              label)))))
                             (cdr o))))))
      (let loop ((l (cdr doc)) (out '()))
        (cond ((null? l) (reverse out))
              ((and (pair? (car l)) (eq? (caar l) 'object))
               (let ((o (take (car l) #f)))
                 (loop (cdr l) (if o (cons o out) out))))
              ((and (pair? (car l)) (eq? (caar l) 'group))
               (let ((g (value (car l) 'name)))
                 (loop (cdr l)
                       (let gl ((os (entries (car l) 'object)) (out out))
                         (if (null? os)
                             out
                             (let ((o (take (car os) g)))
                               (gl (cdr os) (if o (cons o out) out))))))))
              (else (loop (cdr l) out)))))))

;; Every object in the scale asked for: from the parts files in parts-dirs,
;; then XTrackCAD's in xtp-dirs. Returns the objects and, for each file
;; that could not be read, a string saying why; such a file is passed over.
(define (library-catalogue parts-dirs xtp-dirs scale)
  (let loop ((fs (append (map (lambda (f) (cons parts-objects f)) (parts-files parts-dirs))
                         (map (lambda (f) (cons library-objects f)) (library-files xtp-dirs))))
             (objs '()) (problems '()))
    (if (null? fs)
        (values (reverse objs) (reverse problems))
        (let ((r (handle-exceptions e
                   (string-append (pathname-strip-directory (cdar fs)) ": "
                                  (if (rj-error? e)
                                      (rj-error-message e)
                                      (sprintf "it could not be read (~a)"
                                               ((condition-property-accessor 'exn 'message "no reason given") e))))
                   ((caar fs) (cdar fs) scale))))
          (if (string? r)
              (loop (cdr fs) objs (cons r problems))
              (loop (cdr fs) (append (reverse r) objs) problems))))))

;; A title as one line: maker, description and part number.
(define (object-title-text o)
  (let ((t (let ((e (assq 'title (cdr o)))) (if e (cdr e) '()))))
    (string-intersperse (keep-nonempty t) " ")))

(define (keep-nonempty l)
  (let loop ((l l) (out '()))
    (cond ((null? l) (reverse out))
          ((string=? (car l) "") (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

)
