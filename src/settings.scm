;;; settings.scm - the person's settings folder and the settings file in it.
;;;
;;; The folder is ~/.config/railjoiner on Linux (see settings-folder);
;;; RAILJOINER_CONFIG names another, which the tests and --selftest use so as
;;; to leave the real one alone. The file there named "settings" is set from
;;; the window's Settings, or by hand, an S-expression as the documents are:
;;;
;;;   (settings
;;;     (name "Pat Smith")                          ; owner and drawer
;;;     (aisle 36.0)                                ; new layouts' aisles, inches
;;;     (paper letter)                              ; new layouts' paper
;;;     (narrowest-gap 12.0)                        ; narrower is no way through
;;;     (grade-colours #f)                          ; track not coloured by grade
;;;     (library "/home/pat/parts")                 ; more folders of .rjp files
;;;     (xtrackcad "/usr/share/xtrkcad/params"))    ; where XTrackCAD's .xtp are
;;;
;;; The window writes it whole, keeping entries it does not know but not
;;; comments, and says so at its top. See docs/file-format.md, "Settings". A
;;; file that cannot be read counts as no settings, rather than a reason not
;;; to start.

(module rj-settings
  (settings-folder settings-path read-settings setting-values setting-value home-folder
   parts-dirs xtrackcad-dirs default-xtrackcad library-folder
   write-settings change-setting settings-header settings-problem)

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken pathname)
        (chicken platform) (chicken process-context)
        rj-sexp)

(define (settings-folder)
  (let ((env get-environment-variable))
    (cond ((env "RAILJOINER_CONFIG"))
          ((env "XDG_CONFIG_HOME") => (lambda (d) (make-pathname d "railjoiner")))
          ((env "APPDATA") => (lambda (d) (make-pathname d "Railjoiner")))
          ((eq? (software-version) 'macosx)
           (make-pathname (list (or (env "HOME") "") "Library" "Application Support")
                          "Railjoiner"))
          (else (make-pathname (list (or (env "HOME") "") ".config") "railjoiner")))))

(define (settings-path) (make-pathname (settings-folder) "settings"))

;; The entries of the settings file, or none. It is small, so read each time.
(define (read-settings)
  (handle-exceptions e '()
    (if (file-exists? (settings-path))
        (let ((d (read-sexp-file (settings-path))))
          (if (and (pair? d) (eq? (car d) 'settings)) (keep-pairs (cdr d)) '()))
        '())))

;; Why the settings file, being there, cannot be read, or #f. While it
;; cannot, the window leaves it alone, so hand edits are not written over.
(define (settings-problem)
  (and (file-exists? (settings-path))
       (handle-exceptions e
           (if (rj-error? e) (rj-error-message e) "it could not be read")
         (let ((d (read-sexp-file (settings-path))))
           (and (not (and (pair? d) (eq? (car d) 'settings)))
                "it does not start with (settings")))))

(define (keep-pairs l)
  (cond ((null? l) '())
        ((pair? (car l)) (cons (car l) (keep-pairs (cdr l))))
        (else (keep-pairs (cdr l)))))

;; Every string given by entries named key, in order: (library "a" "b") and
;; two (library ...) entries alike.
(define (setting-values settings key)
  (let loop ((l settings) (out '()))
    (cond ((null? l) (reverse out))
          ((eq? (caar l) key)
           (loop (cdr l) (append (reverse (strings (cdar l))) out)))
          (else (loop (cdr l) out)))))

(define (strings l)
  (cond ((null? l) '())
        ((string? (car l)) (cons (home (car l)) (strings (cdr l))))
        (else (strings (cdr l)))))

;; The first value of the entry named key, or default.
(define (setting-value settings key #!optional default)
  (let ((e (assq key settings)))
    (if (and e (pair? (cdr e))) (cadr e) default)))

;; The settings with every entry named key replaced by one holding vals, in
;; the first one's place, or taken away when vals is empty.
(define (change-setting settings key vals)
  (let loop ((l settings) (done #f))
    (cond ((null? l) (if (or done (null? vals)) '() (list (cons key vals))))
          ((eq? (caar l) key)
           (if (or done (null? vals))
               (loop (cdr l) done)
               (cons (cons key vals) (loop (cdr l) #t))))
          (else (cons (car l) (loop (cdr l) done))))))

(define settings-header
  (string-append
   "; Railjoiner's settings, written by its Settings in the window. They may\n"
   "; be changed by hand too, but comments are lost when the window writes\n"
   "; this file again, this one excepted. In a folder's path write \\ as \\\\,\n"
   "; or use / instead (C:/Users/pat/parts), as \\ alone starts an escape.\n"))

;; Writes the settings file, making the folder if need be.
(define (write-settings settings)
  (create-directory (settings-folder) #t)
  (let ((text (string-append settings-header (write-sexp-string (cons 'settings settings)))))
    (write-text-file (settings-path) text "change that first, and the setting again")))

;; The person's home folder, or #f. On Windows USERPROFILE comes first: a
;; program started there has no HOME, and one started from an MSYS2 shell
;; has MSYS2's own.
(define (home-folder)
  (let ((env get-environment-variable))
    (if (eq? (software-type) 'windows)
        (or (env "USERPROFILE") (env "HOME"))
        (or (env "HOME") (env "USERPROFILE")))))

;; ~/ at the start of a folder is the person's home.
(define (home s)
  (let ((h (home-folder)))
    (if (and h (>= (string-length s) 2) (string=? (substring s 0 2) "~/"))
        (string-append h (substring s 1 (string-length s)))
        s)))

(define (existing l)
  (cond ((null? l) '())
        ((directory-exists? (car l)) (cons (car l) (existing (cdr l))))
        (else (existing (cdr l)))))

;; Folders of Railjoiner's own parts files: the settings folder's library
;; folder, then those the settings name. Only those that exist.
(define (library-folder) (make-pathname (settings-folder) "library"))

(define (parts-dirs #!optional (settings (read-settings)))
  (existing (cons (library-folder) (setting-values settings 'library))))

;; Folders of XTrackCAD's parameter files: those the settings name, or else
;; wherever XTrackCAD is usually installed. Its Windows installer puts it in
;; Program Files\XTrackCAD, the files in share\xtrkcad\params.
(define (default-xtrackcad)
  (append
   (map (lambda (pf) (make-pathname (list pf "XTrackCAD" "share" "xtrkcad") "params"))
        (keep-strings (list (get-environment-variable "ProgramFiles")
                            (get-environment-variable "ProgramFiles(x86)"))))
   '("/usr/share/xtrkcad/params" "/usr/local/share/xtrkcad/params"
     "/opt/homebrew/share/xtrkcad/params")))

(define (keep-strings l)
  (cond ((null? l) '())
        ((string? (car l)) (cons (car l) (keep-strings (cdr l))))
        (else (keep-strings (cdr l)))))

(define (xtrackcad-dirs #!optional (settings (read-settings)))
  (let ((given (setting-values settings 'xtrackcad)))
    (existing (if (pair? given) given (default-xtrackcad)))))

)
