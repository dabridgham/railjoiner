;;; version.scm - which Railjoiner this is, and the notices it carries.
;;;
;;; The version is the VERSION file at the top of the repository; the commit
;;; is build/commit, written by the Makefile from git when it changes (empty
;;; when built outside git). Both, and the licences, are read when this file
;;; is compiled, so the program needs nothing beside it to say what it is.
;;; Paths are taken from this file's own place, so it compiles from build/
;;; and build/libs alike.

(module rj-version
  (railjoiner-version railjoiner-commit railjoiner-version-text
   railjoiner-notices)

(import scheme (chicken base))
(import-for-syntax scheme (chicken base) (chicken io) (chicken pathname)
                   (chicken file) (chicken string))

;; (embed-top "VERSION") is that file's text, from the repository's top;
;; (embed-top "build/commit" #t) is "" if it is missing.
(define-syntax embed-top
  (er-macro-transformer
   (lambda (x r c)
     (let* ((here (pathname-directory ##sys#current-source-filename))
            (path (make-pathname (list (or here ".") "..") (cadr x)))
            (optional (and (pair? (cddr x)) (caddr x))))
       (if (and optional (not (file-exists? path)))
           ""
           (call-with-input-file path
             (lambda (p) (let ((s (read-string #f p))) (if (eof-object? s) "" s)))))))))

(define (trim s)
  (let loop ((l (reverse (string->list s))))
    (if (and (pair? l) (char-whitespace? (car l)))
        (loop (cdr l))
        (let skip ((l (reverse l)))
          (if (and (pair? l) (char-whitespace? (car l)))
              (skip (cdr l))
              (list->string l))))))

(define railjoiner-version (trim (embed-top "VERSION")))
(define railjoiner-commit (trim (embed-top "build/commit" #t)))

;; "Railjoiner 0.1.0 (d8c17cf)", as --version and the About box give it.
(define railjoiner-version-text
  (string-append "Railjoiner " railjoiner-version
                 (if (string=? railjoiner-commit "")
                     ""
                     (string-append " (" railjoiner-commit ")"))))

;; Railjoiner's own licence, and those of what is built into every copy:
;; Chicken's runtime and webview, linked in, whose licences ask that their
;; notices go with the program; on Windows also MinGW-w64's runtime (its
;; printf brings gdtoa) and winpthreads, linked in by its compiler. Each is
;; (name what licence text).
(define railjoiner-notices
  (append
   (list (list "Railjoiner" "this program" "MIT" (embed-top "LICENSE"))
         (list "CHICKEN Scheme" "the language and its runtime, built in" "BSD"
               (embed-top "third_party/chicken/LICENSE"))
         (list "webview" "the window round the drawing, built in" "MIT"
               (embed-top "third_party/webview/LICENSE")))
   (cond-expand
     (windows
      (list (list "MinGW-w64 runtime" "the C runtime, built in" "ZPL and others"
                  (embed-top "third_party/mingw-w64/COPYING.MinGW-w64-runtime.txt"))
            (list "winpthreads" "threads for the window, built in" "MIT"
                  (embed-top "third_party/mingw-w64/winpthreads-COPYING"))))
     (else '()))))

)
