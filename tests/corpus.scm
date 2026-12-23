;;; corpus.scm - imports real XTrackCAD files and checks nothing was lost.
;;; Not part of `make test`, because these files are not in the repository.

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken format)
        (chicken io) (chicken pathname) (chicken process-context)
        (chicken sort) (chicken string)
        rj-sexp rj-node rj-model rj-xtc rj-xtc-out rj-standards rj-geometry)

(define failures 0)
(define (fail! file what)
  (set! failures (+ failures 1))
  (printf "FAIL ~a: ~a\n" file what))

(define (xtc-file? name)
  (member (pathname-extension name) '("xtc" "xti")))

;; Every (xtc-source ...) block in a tree, however deep.
(define (sources d)
  (cond ((not (pair? d)) '())
        ((eq? (car d) 'xtc-source) (list (cdr d)))
        ((not (list? d)) '())
        (else (apply append (map sources d)))))

(define (other-blocks d)
  (cond ((not (pair? d)) '())
        ((eq? (car d) 'xtc-other) (list (cdr d)))
        ((not (list? d)) '())
        (else (apply append (map other-blocks d)))))

;; Object records as read straight from the file, with no shared code. A
;; file with any byte that cannot be UTF-8 is taken as Latin-1 and recoded,
;; as import does.
(define (latin1? lines)
  (let loop ((l lines))
    (and (pair? l)
         (or (let ((s (car l)))
               (let scan ((i 0))
                 (and (< i (string-length s))
                      (let ((c (char->integer (string-ref s i))))
                        (cond ((< c #x80) (scan (+ i 1)))
                              ((and (>= c #xc2) (<= c #xdf) (< (+ i 1) (string-length s))
                                    (= (quotient (char->integer (string-ref s (+ i 1))) 64) 2))
                               (scan (+ i 2)))
                              ((>= c #xe0) (scan (+ i 1)))
                              (else #t))))))
             (loop (cdr l))))))

(define (to-utf8 s)
  (apply string-append
         (map (lambda (ch)
                (let ((c (char->integer ch)))
                  (if (< c #x80)
                      (string ch)
                      (string (integer->char (+ #xc0 (quotient c 64)))
                              (integer->char (+ #x80 (modulo c 64)))))))
              (string->list s))))

(define (file-records path)
  (let loop ((l (let* ((raw (map (lambda (s)
                                   (let ((n (string-length s)))
                                     (if (and (> n 0)
                                              (char=? (string-ref s (- n 1)) #\return))
                                         (substring s 0 (- n 1))
                                         s)))
                                 (call-with-input-file path read-lines))))
                  (if (latin1? raw) (map to-utf8 raw) raw)))
             (cur #f) (out '()))
    (if (null? l)
        out
        (let* ((line (car l))
               (f (string-split line))
               (tag (if (pair? f) (car f) "")))
          (cond
           (cur
            ;; Files before XTrackCAD 5 close records with an indented END.
            (if (or (member tag '("END$SEGS" "END$SIGNAL"))
                    (and (string=? tag "END") (> (string-length line) 0)
                         (char-whitespace? (string-ref line 0))))
                (loop (cdr l) #f (cons (reverse (cons line cur)) out))
                (loop (cdr l) (cons line cur) out)))
           ((member tag '("STRAIGHT" "CURVE" "CORNU" "TURNOUT" "STRUCTURE" "DRAW" "SIGNAL"
                          "TURNTABLE" "BEZIER" "BZRLIN" "JOINT"))
            (loop (cdr l) (list line) out))
           ;; Old records of one line.
           ((and (member tag '("TABLEEDGE" "TEXT"))
                 (not (and (pair? (cdr l)) (> (string-length (cadr l)) 0)
                           (char-whitespace? (string-ref (cadr l) 0)))))
            (loop (cdr l) #f (cons (list line) out)))
           (else (loop (cdr l) #f out)))))))

(define (record<? a b) (string<? (string-intersperse a "\n")
                                 (string-intersperse b "\n")))

(define (check-file path out)
  (let-values (((doc report) (import-xtc path)))
    (let ((errors (document-errors doc)))
      (unless (null? errors)
        (fail! path (sprintf "invalid: ~a" (take-some errors)))))
    (save-document out doc)
    (unless (equal? (load-document out) doc)
      (fail! path "changed by native save and load"))
    (unless (equal? (sort (sources doc) record<?)
                    (sort (file-records path) record<?))
      (fail! path (sprintf "source records differ: ~a imported, ~a in file"
                           (length (sources doc))
                           (length (file-records path)))))
    ;; A module exported back to XTrackCAD unedited is the file it came from.
    (when (eq? (car doc) 'module)
      (let ((back (string-append out "." (pathname-extension path))))
        (export-module-xtc doc back)
        (unless (equal? (call-with-input-file back read-lines #:binary)
                        (call-with-input-file path read-lines #:binary))
          (fail! path "exported back, not the same file")))
      (check-afresh path doc out))
    (for-each module-issues
              (if (eq? (car doc) 'layout) (layout-modules doc) (list doc)))
    (printf "~a ~a mod ~a sec ~a jnt ~a plate ~a conn ~a~a~a\n"
            (string-pad (pathname-strip-directory path) 34)
            (cdr (assq 'kind report))
            (cdr (assq 'modules report))
            (cdr (assq 'sections report))
            (cdr (assq 'joints report))
            (cdr (assq 'endplates report))
            (cdr (assq 'connections report))
            (let ((u (cdr (assq 'unknown-segments report))))
              (if (null? u) "" (sprintf " UNKNOWN-SEGS ~a" u)))
            (let ((u (cdr (assq 'unknown-records report))))
              (if (null? u) "" (sprintf " UNKNOWN-RECS ~a" u))))))

;; What must come through a file written afresh, whatever version it came from:
;; each kind of track, its turnouts' names, its heights, how far its drawn
;; track runs, and that nothing is laid out as an older version had it.
(define (gist doc)
  (let* ((mods (if (eq? (car doc) 'layout) (layout-modules doc) (list doc)))
         (items (mapcat (lambda (m) (mapcat (lambda (s) (keep (lambda (x) (and (pair? x) (entry* x 'id))) (cdr s)))
                                            (module-sections m)))
                        mods))
         (of (lambda (kind) (keep (lambda (x) (eq? (car x) kind)) items))))
    (list (map (lambda (k) (length (of k))) '(straight curve cornu bezier turnout turntable signal))
          (sort (map (lambda (t) (string-intersperse (map (lambda (x) (sprintf "~a" x)) (args t 'title)) "/")) (of 'turnout)) string<?)
          (apply + (map (lambda (x) (length (keep (lambda (e) (and (entry e 'elevation) (memq 'set (args e 'elevation)) #t))
                                                  (entries x 'end))))
                        items))
          (apply + (map (lambda (x) (if (memq (car x) '(cornu bezier curve turnout)) (drawn-length x) 0.0)) items)))))
(define (entry* x key) (and (list? x) (entry x key)))
(define (drawn-length x)
  (apply + (map (lambda (pl)
                  (if (eq? (car pl) 't)
                      (let loop ((l (cddr pl)) (sum 0.0))
                        (if (or (null? l) (null? (cdr l))) sum (loop (cdr l) (+ sum (dist (car l) (cadr l))))))
                      0.0))
                (item-polylines x))))
(define (same-gist? a b)
  (and (equal? (car a) (car b)) (equal? (cadr a) (cadr b)) (= (caddr a) (caddr b))
       ;; An easement worked out again may differ a little from one drawn.
       (< (abs (- (cadddr a) (cadddr b))) (+ 0.5 (* 0.005 (cadddr a))))))

(define (check-afresh path doc out)
  (let ((want (gist doc))
        (other (string-append out (if (equal? (pathname-extension path) "xti") ".xtc" ".xti")))
        (turned (string-append out "-layout.xtc")))
    (define (back! what file write)
      (write)
      (when (pair? (keep (lambda (l) (equal? (string-split l) '("END"))) (call-with-input-file file read-lines)))
        (fail! path (sprintf "~a has a bare END" what)))
      (let-values (((d r) (import-xtc file)))
        (unless (same-gist? want (gist d))
          (fail! path (sprintf "~a differs: ~a" what
                               (map (lambda (a b) (if (equal? a b) '= (list a b))) (cons-short want) (cons-short (gist d))))))))
    (when (> (apply + (car want)) 0)
      (back! "the other kind of file" other (lambda () (export-module-xtc doc other)))
      (back! "a layout" turned
             (lambda () (export-layout-xtc (layout-add-module (make-layout "L") doc "M" 7.0 -3.0 30.0) turned))))))
(define (cons-short g) (list (car g) (length (cadr g)) (caddr g) (cadddr g)))

(define (take-some l) (if (> (length l) 4) (list (car l) (cadr l) (caddr l) '...) l))
(define (string-pad s n)
  (if (< (string-length s) n)
      (string-append s (make-string (- n (string-length s)) #\space))
      s))

(define temp-dir (create-temporary-directory))
(define count 0)

;; --part K N first does every Nth file only, from the Kth, so that N of these
;; running at once do them all.
(define part 0)
(define parts 1)
(define folders
  (let ((a (command-line-arguments)))
    (if (and (> (length a) 2) (string=? (car a) "--part"))
        (begin (set! part (string->number (cadr a))) (set! parts (string->number (caddr a))) (cdddr a))
        a)))
(define seen 0)
(define (mine?) (set! seen (+ seen 1)) (= (modulo seen parts) (modulo part parts)))

(for-each
 (lambda (dir)
   (when (directory-exists? dir)
     (for-each
      (lambda (name)
        (when (and (xtc-file? name) (mine?))
          (set! count (+ count 1))
          (handle-exceptions e
            (fail! name (if (rj-error? e)
                            (rj-error-message e)
                            ((condition-property-accessor 'exn 'message) e)))
            (check-file (make-pathname dir name)
                        (make-pathname temp-dir "out.rj")))))
      (sort (directory dir) string<?))))
 folders)

(delete-directory temp-dir #t)
(printf "~a files, ~a failures\n" count failures)
(exit (if (= failures 0) 0 1))
