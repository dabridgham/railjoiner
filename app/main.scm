;;; main.scm - the window. A thin shell: it opens a webview and passes each UI
;;; request to the session as JSON. All behaviour lives in src/session.scm.
;;;
;;;   railjoiner [FILE]
;;;   railjoiner --selftest FILE   scripted use of the real UI; prints REPORT
;;;   railjoiner --version         which Railjoiner this is
;;;   railjoiner --shots SCRIPT DIR  the manual's pictures: SCRIPT, run in the
;;;                                page, sets each scene and calls rjShot,
;;;                                which saves the screen to DIR (Linux, on
;;;                                a virtual display; see tools/make-shots)

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken foreign)
        (chicken pathname) (chicken platform) (chicken process-context)
        (chicken io) (chicken process) (chicken string) (chicken time)
        rj-sexp rj-json rj-session rj-version)
(import-for-syntax (chicken io))

(define-syntax embed-file
  (er-macro-transformer
   (lambda (x r c)
     (call-with-input-file (cadr x) (lambda (p) (read-string #f p))))))

(define ui-html (embed-file "../app/ui.html"))

(foreign-declare "#include <webview/webview.h>\n#include <string.h>")

(define-foreign-type webview c-pointer)

(define wv-create (foreign-lambda webview "webview_create" int c-pointer))
;; Ending the window runs what is still waiting, which may call back here.
(define wv-destroy (foreign-safe-lambda int "webview_destroy" webview))
(define wv-run (foreign-safe-lambda int "webview_run" webview))
(define wv-terminate (foreign-lambda int "webview_terminate" webview))
(define wv-set-title (foreign-lambda int "webview_set_title" webview c-string))
(define wv-set-size
  (foreign-lambda* int ((webview w) (int width) (int height))
    "C_return(webview_set_size(w, width, height, WEBVIEW_HINT_NONE));"))
(define wv-set-html (foreign-lambda int "webview_set_html" webview c-string))
(define wv-init (foreign-lambda int "webview_init" webview c-string))
(define wv-return
  (foreign-lambda int "webview_return" webview c-string int c-string))
(define wv-bind
  (foreign-lambda* int ((webview w) (c-string name) (c-pointer fn) (long n))
    "C_return(webview_bind(w, name,
       (void (*)(const char *, const char *, void *))fn, (void *)n));"))

(define rj-file-dialog
  (foreign-lambda void "rj_file_dialog" webview c-string int c-string c-string))
(define rj-catch-close (foreign-lambda void "rj_catch_close" webview))
(define rj-press-close (foreign-lambda void "rj_press_close" webview))
;; The message box on Windows runs its own message loop, which may call back.
(define rj-farewell (foreign-safe-lambda void "rj_farewell" webview c-string c-string))
(define rj-open-address (foreign-lambda void "rj_open_address" webview c-string c-string))
(define rj-crash-page (foreign-lambda void "rj_crash_page" webview))
(define rj-attach-console (foreign-lambda void "rj_attach_console"))
(define rj-name-program (foreign-lambda void "rj_name_program"))
(define rj-documents-folder (foreign-lambda c-string "rj_documents_folder"))
(foreign-declare
  "void rj_file_dialog(webview_t, const char *, int, const char *, const char *);
   void rj_catch_close(webview_t);
   void rj_press_close(webview_t);
   void rj_farewell(webview_t, const char *, const char *);
   void rj_crash_page(webview_t);
   void rj_open_address(webview_t, const char *, const char *);
   void rj_attach_console(void);
   void rj_name_program(void);
   const char *rj_documents_folder(void);")

(define window #f)
(define session (make-session))
(define handlers '())

;; The request, a C string of any size, copied into a string on the heap.
;; Taken as a c-string it would be copied into the nursery, and one larger
;; than that (about 1 MB: a wide PNG export) hung the window.
(define c-strlen (foreign-lambda size_t "strlen" c-pointer))
(define copy-bytes!
  (foreign-lambda* void ((scheme-pointer to) (c-pointer from) (size_t n))
    "memcpy(to, from, n);"))
(define (heap-string p)
  (let* ((n (c-strlen p)) (s (make-string n)))
    (copy-bytes! s p n)
    s))

;; A handler returns its JSON reply, or #f when it will answer later itself,
;; as the file dialog does once the person has chosen.
(define-external (rj_dispatch (c-string id) (c-pointer req) (long n)) void
  ;; An error let through here would close the program, and lose what is unsaved.
  (let ((reply (handle-exceptions e
                 "{\"ok\":false,\"error\":\"internal error\"}"
                 ((cdr (assv n handlers)) id (heap-string req)))))
    (when reply (wv-return window id 0 reply))))

;; The page's process has ended. What is open is held here, so the page is
;; loaded again and asks for it. One that has ended three times in a minute, or
;; for good (fatal, where Windows' whole browser has gone), is given up: what
;; is unsaved goes to a file of its own, and the window closes.
(define ended '())                      ; when, in seconds, the latest first
(define closing #f)
(define testing #f)
(define-external (rj_page_ended (int fatal)) void
  (unless closing
    (let ((now (current-seconds)))
      (set! ended (cons now (let loop ((l ended))
                              (cond ((null? l) '())
                                    ((< (- now (car l)) 60) (cons (car l) (loop (cdr l))))
                                    (else '())))))
      (if (and (zero? fatal) (< (length ended) 3))
          (wv-set-html window ui-html)
          (give-up)))))

(define (give-up)
  (set! closing #t)
  (let* ((failed #f)
         (path (handle-exceptions e
                 (begin (set! failed (or ((condition-property-accessor 'exn 'message "") e) "")) #f)
                 (session-recover! session))))
    (if testing
        (report-recovery path)
        (rj-farewell
         window "Railjoiner's window has stopped working"
         (cond (path
                (string-append "Your unsaved work is safe, in:\n" path
                               "\n\nStart Railjoiner again, open that file, the first under Recent, "
                               "and save it where you want it."))
               (failed (string-append "Your unsaved work could not be written to a file: " failed))
               ((session-doc session) "Everything was saved. Start Railjoiner again to carry on.")
               (else "Start Railjoiner again to carry on."))))))

;; For --selftest --crash: whether the file reads back as what was open.
(define (report-recovery path)
  (let* ((s (make-session))
         (same (and path (begin (session-open! s path) #t)
                    (equal? (session-doc s) (session-doc session)))))
    (print "REPORT {\"gaveUp\":true,\"recoveredSame\":" (if same "true" "false")
           ",\"recoveredUnsaved\":" (if (and same (session-dirty? s)) "true" "false") "}")
    (flush-output)
    (wv-terminate window)))

(define (bind! name proc)
  (let ((n (length handlers)))
    (set! handlers (cons (cons n proc) handlers))
    (wv-bind window name (location rj_dispatch) n)))

(define (json-text s)
  (string-append
   "\""
   (let loop ((c (string->list s)) (out '()))
     (cond ((null? c) (list->string (reverse out)))
           ((memv (car c) '(#\" #\\))
            (loop (cdr c) (cons (car c) (cons #\\ out))))
           (else (loop (cdr c) (cons (car c) out)))))
   "\""))

;; webview passes arguments as a JSON array, which is the session's own format.
(define (run file selftest #!optional shots)
  (rj-name-program)
  (set! window (wv-create 0 #f))
  (wv-set-title window "Railjoiner")
  ;; The manual's pictures are taken larger, as most screens are.
  (if shots (wv-set-size window 1440 900) (wv-set-size window 1280 800))
  (bind! "rjCall" (lambda (id req) (session-dispatch session req)))
  (bind! "rjReport" (lambda (id req) (print "REPORT " req) (flush-output) "null"))
  ;; rjOpenAddress(url): a web address in the person's own browser, and nothing
  ;; else: a file or a program is refused. A self-test opens nothing.
  (bind! "rjOpenAddress"
         (lambda (id req)
           (let ((url (car (json-read req))))
             (cond ((not (web-address? url)) "false")
                   (testing "true")
                   (else (rj-open-address window id url) #f)))))
  (bind! "rjQuit" (lambda (id req) (wv-terminate window) "null"))
  ;; rjShot(name, x, y, w, h): the window, or that part of it, saved as
  ;; DIR/name.png by ImageMagick's import. The window is at the virtual
  ;; display's corner, there being no window manager to move it.
  (when shots
    (bind! "rjShot"
           (lambda (id req)
             (let* ((args (json-read req))
                    (name (car args))
                    (box (if (= (length args) 5) (cdr args) '(0 0 1440 900)))
                    (n (lambda (v) (number->string (inexact->exact (round v))))))
               (unless (and (> (string-length name) 0)
                            (every-char? (lambda (c) (or (char-alphabetic? c) (char-numeric? c)
                                                         (char=? c #\-)))
                                         name))
                 (error "a picture's name is letters, digits and dashes" name))
               (let ((status (system (string-append
                                      "import -window root -crop "
                                      (n (caddr box)) "x" (n (cadddr box)) "+"
                                      (n (car box)) "+" (n (cadr box)) " +repage "
                                      (qs (make-pathname (cadr shots) name "png"))))))
                 (if (zero? status) "true" "false"))))))
  (when selftest
    (set! testing #t)
    (bind! "rjCrash" (lambda (id req) (rj-crash-page window) "null"))
    (bind! "rjPressClose" (lambda (id req) (rj-press-close window) "null")))
  (rj-catch-close window)
  ;; rjPick("open" | "save" | "save-layout" | "save-venue" | "venue" | "pdf",
  ;; folder, name): the system file dialog. Answers the chosen path, or null if
  ;; cancelled. "venue" chooses a layout's venue, "pdf" where it prints, and
  ;; "export-xtc" and "export-xti" where an XTrackCAD file is exported to, and
  ;; "export-dxf" where a module's DXF goes, and "save-part" the parts file a
  ;; part is saved into, "folder" a folder for the settings, and
  ;; "export-png" where a picture goes.
  (bind! "rjPick"
         (lambda (id req)
           (let ((args (json-read req)))
             (rj-file-dialog window id (cond ((equal? (car args) "save") 1)
                                             ((equal? (car args) "save-layout") 2)
                                             ((equal? (car args) "save-venue") 3)
                                             ((equal? (car args) "venue") 4)
                                             ((equal? (car args) "pdf") 5)
                                             ((equal? (car args) "export-xtc") 6)
                                             ((equal? (car args) "export-xti") 7)
                                             ((equal? (car args) "export-dxf") 8)
                                             ((equal? (car args) "save-part") 9)
                                             ((equal? (car args) "folder") 10)
                                             ((equal? (car args) "export-png") 11)
                                             (else 0))
                             (cadr args) (caddr args))
             #f)))
  (let ((setup (string-append
                "window.RJ_FILE=" (if file (json-text file) "null") ";"
                "window.RJ_SELFTEST=" (if selftest "true" "false") ";"
                (if shots (car shots) ""))))
    (wv-init window setup))
  (wv-set-html window ui-html)
  (wv-run window)
  (set! closing #t)
  (wv-destroy window))

(define (web-address? url)
  (and (string? url)
       (or (eqv? (substring-index "http://" url) 0) (eqv? (substring-index "https://" url) 0))
       (every-char? (lambda (c) (and (char>? c #\space) (not (memv c '(#\" #\\))))) url)))

(define (same-folder? a b)
  (let ((tidy (lambda (d)
                (let* ((d (normalize-pathname (string-translate d "\\" "/")))
                       (d (if (and (> (string-length d) 1)
                                   (char=? (string-ref d (- (string-length d) 1)) #\/))
                              (substring d 0 (- (string-length d) 1))
                              d)))
                  (if (eq? (software-type) 'windows)
                      (list->string (map char-downcase (string->list d)))
                      d)))))
    (string=? (tidy a) (tidy b))))

;; Started from its own folder, as the Start menu does on Windows, the
;; program would offer that folder to open and save in: the person's
;; Documents, or home, are offered instead.
(define (leave-program-folder)
  (let ((exe (executable-pathname)))
    (when (and exe (pathname-directory exe)
               (same-folder? (current-directory) (pathname-directory exe)))
      (let loop ((ds (list (rj-documents-folder)
                           (get-environment-variable "USERPROFILE")
                           (get-environment-variable "HOME"))))
        (cond ((null? ds))
              ((and (car ds) (directory-exists? (car ds)))
               (change-directory (car ds)))
              (else (loop (cdr ds))))))))

(define (every-char? ok? s)
  (let loop ((i 0))
    (or (= i (string-length s)) (and (ok? (string-ref s i)) (loop (+ i 1))))))

(define (main args)
  ;; A self-test opens and saves files of its own, which belong in no one's
  ;; recent-files list, and reads the test library (run from the source tree,
  ;; as tools/selftest does), not the person's.
  (when (and (pair? args) (member (car args) '("--selftest" "--shots")))
    (let ((dir (create-temporary-directory))
          (params (make-pathname (list (current-directory) "tests" "data") "params")))
      (set-environment-variable! "RAILJOINER_CONFIG" dir)
      (when (directory-exists? params)
        (call-with-output-file (make-pathname dir "settings")
          (lambda (p) (write (list 'settings (list 'xtrackcad params)) p))))))
  ;; A file named is found before leaving the folder it was named from.
  (when (and (= (length args) 1) (not (absolute-pathname? (car args)))
             (not (equal? args '("--version"))))
    (set! args (list (make-pathname (current-directory) (car args)))))
  (unless (and (pair? args) (member (car args) '("--selftest" "--shots" "--version")))
    (leave-program-folder))
  (cond ((null? args) (run #f #f))
        ((equal? args '("--version"))
         (rj-attach-console)
         (print railjoiner-version-text))
        ((and (= (length args) 2) (string=? (car args) "--selftest"))
         (run (cadr args) #t))
        ((and (= (length args) 3) (string=? (car args) "--shots"))
         (run "--shots" #f
              (list (call-with-input-file (cadr args) (lambda (p) (read-string #f p)))
                    (caddr args))))
        ((= (length args) 1) (run (car args) #f))
        (else (print "usage: railjoiner [FILE]  or  railjoiner --version"))))

(main (command-line-arguments))
