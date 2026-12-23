;;; rj-import.scm - imports an XTrackCAD file and reports what it found.
;;;
;;;   build/rj-import IN.xtc [OUT]
;;;   build/rj-import --version
;;;
;;; OUT defaults to the input name with .rjm or .rjl. Existing files are left
;;; alone unless --force is given, as import starts a new document.

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken format)
        (chicken pathname) (chicken process-context)
        rj-sexp rj-node rj-model rj-xtc rj-version)

(define (report-line r key label)
  (printf "  ~a: ~a\n" label (cdr (assq key r))))

(define (main args)
  (when (equal? args '("--version"))
    (print railjoiner-version-text)
    (exit 0))
  (let* ((force (and (pair? args) (string=? (car args) "--force")))
         (rest (if force (cdr args) args)))
    (unless (and (pair? rest) (<= (length rest) 2))
      (print "usage: rj-import [--force] IN.xtc [OUT]")
      (exit 2))
    (let-values (((doc report) (import-xtc (car rest))))
      (let ((out (if (pair? (cdr rest))
                     (cadr rest)
                     (pathname-replace-extension
                      (pathname-strip-directory (car rest))
                      (if (eq? (car doc) 'layout) "rjl" "rjm")))))
        (when (and (file-exists? out) (not force))
          (printf "~a already exists; use --force to replace it\n" out)
          (exit 1))
        (save-document out doc)
        (printf "~a -> ~a\n" (car rest) out)
        (report-line report 'kind "kind")
        (report-line report 'objects "objects")
        (report-line report 'modules "modules")
        (report-line report 'sections "sections")
        (report-line report 'joints "joints")
        (report-line report 'endplates "proposed endplates")
        (when (eq? (car doc) 'layout)
          (report-line report 'connections "connections"))
        (for-each
         (lambda (key label)
           (let ((v (cdr (assq key report))))
             (when (pair? v) (printf "  ~a: ~a\n" label v))))
         '(unknown-records unknown-segments)
         '("kept, not understood" "drawing tags skipped"))
        (when (cdr (assq 'recoded report))
          (print "  text was recoded from Latin-1 to UTF-8"))))))

(handle-exceptions e
  (begin
    (print (if (rj-error? e)
               (rj-error-message e)
               ((condition-property-accessor 'exn 'message "error") e)))
    (exit 1))
  (main (command-line-arguments)))
