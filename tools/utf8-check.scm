;;; utf8-check.scm - Windows only: opens, saves and lists files under a folder
;;; whose name is not ASCII, as Railjoiner's programs do. Run by
;;; tools/utf8-check, which makes the folder and its first files under their
;;; true names beforehand and looks for what this makes afterwards, since a
;;; program could otherwise read back its own garbled names and pass.
;;;
;;;   utf8-check TOP FIXTURES
;;;
;;; TOP holds "Gare de l'Est – essai", holding "Château d'eau.rjm" (a copy of
;;; FIXTURES/sample.rjm) and "Gare – nord.xtc" (of FIXTURES/module.xtc).
;;; Makes "Copie – été.rjm" and the folder "Dépôt" there. Prints a line for
;;; each check and "N passed, M failed"; exits non-zero on any failure.

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken format)
        (chicken pathname) (chicken process-context)
        rj-sexp rj-model rj-xtc)

(define passed 0)
(define failed 0)

(define (check name thunk)
  (let ((ok (handle-exceptions e
              (begin (printf "FAIL ~a: ~a\n" name
                             ((condition-property-accessor 'exn 'message "error") e))
                     #f)
              (or (thunk) (begin (printf "FAIL ~a\n" name) #f)))))
    (if ok (set! passed (+ passed 1)) (set! failed (+ failed 1)))
    (when ok (printf "ok   ~a\n" name))))

(define (main top fixtures)
  (let* ((name "Gare de l'Est – essai")
         (dir (make-pathname top name))
         (sample (load-document (make-pathname fixtures "sample.rjm"))))
    (check "the folder is listed under its name"
           (lambda () (member name (directory top))))
    (check "its files are listed under their names"
           (lambda () (let ((l (directory dir)))
                        (and (member "Château d'eau.rjm" l) (member "Gare – nord.xtc" l)))))
    (check "open a module there"
           (lambda () (equal? (load-document (make-pathname dir "Château d'eau.rjm")) sample)))
    (check "save over it"
           (lambda () (save-document (make-pathname dir "Château d'eau.rjm") sample) #t))
    (check "save a new module there"
           (lambda () (save-document (make-pathname dir "Copie – été.rjm") sample) #t))
    (check "make a folder there"
           (lambda () (create-directory (make-pathname dir "Dépôt")) #t))
    (check "import an XTrackCAD file from there"
           (lambda () (let-values (((doc report) (import-xtc (make-pathname dir "Gare – nord.xtc"))))
                        (pair? doc))))
    (printf "~a passed, ~a failed\n" passed failed)
    (exit (if (= failed 0) 0 1))))

(let ((args (command-line-arguments)))
  (if (= (length args) 2)
      (main (car args) (cadr args))
      (begin (print "usage: utf8-check TOP FIXTURES") (exit 2))))
