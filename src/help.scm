;;; help.scm - the manual, built into the program.
;;;
;;; The pages are docs/manual/*.md, and their pictures docs/manual/images/,
;;; read when this file is compiled (as version.scm reads the licences), so
;;; Help needs nothing installed beside the program. @VERSION@ in a page is
;;; the version, from VERSION. A page is asked for by
;;; its file's name, "index.md" the contents; its links to other pages stay
;;; as written, for the window to follow, and its pictures come as data
;;; URLs.

(module rj-help
  (help-pages help-page help-web-page help-images manual-site)

(import scheme (chicken base) (chicken string) rj-markdown)
(import-for-syntax scheme (chicken base) (chicken io) (chicken pathname)
                   (chicken file) (chicken sort) (chicken string))

;; (embed-folder "docs/manual" "md") is ((name . text) ...), sorted, of the
;; files there with that extension, from the repository's top; read as
;; bytes, so pictures come whole on Windows too.
(define-syntax embed-folder
  (er-macro-transformer
   (lambda (x r c)
     (let* ((here (pathname-directory ##sys#current-source-filename))
            (dir (make-pathname (list (or here ".") "..") (cadr x)))
            (ext (caddr x))
            (names (if (directory-exists? dir)
                       (sort (let keep ((fs (directory dir)))
                               (cond ((null? fs) '())
                                     ((equal? (pathname-extension (car fs)) ext)
                                      (cons (car fs) (keep (cdr fs))))
                                     (else (keep (cdr fs)))))
                             string<?)
                       '())))
       (list (r 'quote)
             (map (lambda (f)
                    (cons f
                          (let* ((p (open-input-file (make-pathname dir f) #:binary))
                                 (s (read-string #f p)))
                            (close-input-port p)
                            (if (eof-object? s) "" s))))
                  names))))))

(define-syntax embed-version
  (er-macro-transformer
   (lambda (x r c)
     (let* ((here (pathname-directory ##sys#current-source-filename))
            (p (open-input-file (make-pathname (list (or here ".") "..") "VERSION")))
            (s (read-line p)))
       (close-input-port p)
       ;; Without a CR, from a checkout on Windows, or spaces.
       (let trim ((n (string-length s)))
         (if (and (> n 0) (char-whitespace? (string-ref s (- n 1))))
             (trim (- n 1))
             (substring s 0 n)))))))

(define version (embed-version))

;; Where the manual is on the web. A link in it to neither a page nor a heading
;; is an address from there: the downloads are "/railjoiner-setup.exe", say, at
;; the top of the site.
(define manual-site "https://railjoiner.org/manual/")

;; Each @VERSION@ in s as the version.
(define (with-version s)
  (let loop ((i 0) (acc '()))
    (let ((j (substring-index "@VERSION@" s i)))
      (if j
          (loop (+ j 9) (cons version (cons (substring s i j) acc)))
          (apply string-append (reverse (cons (substring s i (string-length s)) acc)))))))

(define pages
  (map (lambda (p) (cons (car p) (with-version (cdr p))))
       (embed-folder "docs/manual" "md")))
(define images (embed-folder "docs/manual/images" "png"))

;; ---------------------------------------------------------------- base64

(define alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(define (base64 s)
  (let* ((n (string-length s))
         (out (make-string (* 4 (quotient (+ n 2) 3)) #\=)))
    (define (byte i) (if (< i n) (char->integer (string-ref s i)) 0))
    (let loop ((i 0) (o 0))
      (when (< i n)
        (let ((v (+ (* 65536 (byte i)) (* 256 (byte (+ i 1))) (byte (+ i 2)))))
          (string-set! out o (string-ref alphabet (quotient v 262144)))
          (string-set! out (+ o 1) (string-ref alphabet (modulo (quotient v 4096) 64)))
          (when (< (+ i 1) n)
            (string-set! out (+ o 2) (string-ref alphabet (modulo (quotient v 64) 64))))
          (when (< (+ i 2) n)
            (string-set! out (+ o 3) (string-ref alphabet (modulo v 64))))
          (loop (+ i 3) (+ o 4)))))
    out))

;; ---------------------------------------------------------------- pages

;; The pages index.md links to, in its order, after it: (name page ...).
(define (linked-from-index)
  (let ((index (assoc "index.md" pages)))
    (if (not index)
        '()
        (let ((t (cdr index)))
          (let loop ((i 0) (acc '()))
            (let ((j (substring-index "](" t i)))
              (if (not j)
                  (reverse acc)
                  (let* ((end (let scan ((k (+ j 2)))
                                (if (and (< k (string-length t))
                                         (not (memv (string-ref t k) '(#\) #\# #\space))))
                                    (scan (+ k 1))
                                    k)))
                         (name (substring t (+ j 2) end))
                         (hit (assoc name pages)))
                    (loop end (if (and hit (not (assoc name acc)) (not (equal? name "index.md")))
                                  (cons hit acc)
                                  acc))))))))))

;; Each page's name and title: the contents first, then the pages in the
;; order it lists them, then any it leaves out.
(define (help-pages)
  (let* ((index (assoc "index.md" pages))
         (listed (linked-from-index))
         (rest (let keep ((ps pages))
                 (cond ((null? ps) '())
                       ((or (eq? (car ps) index) (memq (car ps) listed)) (keep (cdr ps)))
                       (else (cons (car ps) (keep (cdr ps))))))))
    (map (lambda (p) (cons (car p) (or (markdown-title (cdr p)) (car p))))
         (append (if index (list index) '()) listed rest))))

;; "images/editor.png" as a data URL, or as written where there is none.
(define (picture src)
  (let* ((name (if (substring=? src "images/") (substring src 7 (string-length src)) src))
         (hit (assoc name images)))
    (if hit
        (string-append "data:image/png;base64," (base64 (cdr hit)))
        src)))

;; The pictures, ((name . bytes) ...), for the manual written as web pages.
(define (help-images) images)

;; A link to another page, "keys.md#moving", as a web page's, "keys.html#moving";
;; others as written.
(define (web-link l)
  (let* ((hash (substring-index "#" l))
         (file (if hash (substring l 0 hash) l))
         (rest (if hash (substring l hash (string-length l)) "")))
    (if (and (not (substring-index ":" file)) (assoc file pages))
        (string-append (substring file 0 (- (string-length file) 3)) ".html" rest)
        l)))

;; (title html) of the page of that name, written for the web: links to
;; other pages go to their .html, pictures stay as written, beside it in
;; images/. Or #f.
(define (help-web-page name)
  (let ((hit (assoc name pages)))
    (and hit
         (list (or (markdown-title (cdr hit)) name)
               (markdown->html (cdr hit) web-link (lambda (src) src))))))

;; (title html) of the page of that name, or #f.
(define (help-page name)
  (let ((hit (assoc name pages)))
    (and hit
         (list (or (markdown-title (cdr hit)) name)
               (markdown->html (cdr hit) (lambda (l) l) picture)))))

)
