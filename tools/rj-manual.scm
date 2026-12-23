;;; rj-manual.scm - writes the manual built into the program as web pages.
;;;
;;;   build/rj-manual OUTDIR
;;;
;;; Each page becomes OUTDIR/page.html, index.html the contents, with its
;;; pictures in OUTDIR/images/: the same pages Help shows, for putting on a
;;; web server with the downloads.

(import scheme
        (chicken base) (chicken file) (chicken format) (chicken io)
        (chicken pathname) (chicken process-context) (chicken string)
        rj-help rj-version)

(define style #<<END
body { font-family: system-ui, sans-serif; color: #222; background: #fffdf8;
       max-width: 52em; margin: 0 auto; padding: 0 1.5em 3em; line-height: 1.5; }
nav { display: flex; gap: 1.5em; padding: 0.8em 0; border-bottom: 1px solid #ddd;
      font-size: 90%; }
nav .grow { flex: 1; }
h1 { font-size: 1.6em; margin: 0.8em 0 0.4em; }
h2 { font-size: 1.25em; margin: 1.4em 0 0.4em; border-bottom: 1px solid #ddd; }
h3 { font-size: 1.05em; margin: 1.1em 0 0.3em; }
h4 { font-size: 1em; margin: 0.9em 0 0.2em; }
img { max-width: 100%; border: 1px solid #ddd; border-radius: 4px; margin: 0.3em 0; }
code { font-family: ui-monospace, monospace; font-size: 92%; background: #f1efe8;
       padding: 0 3px; border-radius: 3px; }
pre { background: #f1efe8; padding: 0.5em 0.8em; border-radius: 4px; overflow-x: auto; }
pre code { padding: 0; }
table { border-collapse: collapse; margin: 0.6em 0; }
th, td { border: 1px solid #ddd; padding: 3px 8px; text-align: left; vertical-align: top; }
th { background: #f1efe8; }
blockquote { margin: 0.6em 0; padding: 2px 12px; border-left: 3px solid #c90; color: #555; }
a { color: #1a5fb4; }
footer { margin-top: 3em; padding-top: 0.6em; border-top: 1px solid #ddd;
         font-size: 85%; color: #666; }
END
)

(define (html-escape s)
  (apply string-append
         (map (lambda (c)
                (case c ((#\&) "&amp;") ((#\<) "&lt;") ((#\>) "&gt;") ((#\") "&quot;")
                      (else (string c))))
              (string->list s))))

(define (html-name page) (string-append (pathname-file page) ".html"))

(define (write-file path s)
  (let ((p (open-output-file path #:binary)))
    (write-string s #f p)
    (close-output-port p)))

(define (nav-link page title label)
  (if page
      (sprintf "<a href=\"~a\">~a ~a</a>" (html-name page) label (html-escape title))
      ""))

(define (main args)
  (when (equal? args '("--version"))
    (print railjoiner-version-text)
    (exit 0))
  (unless (= (length args) 1)
    (print "usage: rj-manual OUTDIR")
    (exit 2))
  (let* ((out (car args))
         (pics (make-pathname out "images"))
         (pages (help-pages))
         (v (list->vector pages))
         (n (vector-length v)))
    (create-directory pics #t)
    (for-each (lambda (img) (write-file (make-pathname pics (car img)) (cdr img)))
              (help-images))
    (write-file (make-pathname out "manual.css") style)
    (do ((i 0 (+ i 1))) ((= i n))
      (let* ((name (car (vector-ref v i)))
             (page (help-web-page name))
             (prev (and (> i 0) (vector-ref v (- i 1))))
             (next (and (< (+ i 1) n) (vector-ref v (+ i 1))))
             (nav (string-append
                   "<nav>"
                   (if (= i 0) "<span>Railjoiner manual</span>"
                       "<a href=\"index.html\">Railjoiner manual</a>")
                   "<span class=\"grow\"></span>"
                   (if prev (nav-link (car prev) (cdr prev) "&larr;") "")
                   (if next (nav-link (car next) (cdr next) "&rarr;") "")
                   "</nav>\n")))
        (write-file
         (make-pathname out (html-name name))
         (string-append
          "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
          "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
          "<title>" (html-escape (car page))
          (if (= i 0) "" " - Railjoiner manual") "</title>\n"
          "<link rel=\"stylesheet\" href=\"manual.css\">\n</head>\n<body>\n"
          nav "<main>\n" (cadr page) "</main>\n"
          "<footer>Railjoiner " (html-escape railjoiner-version)
          ". The same manual is in the program: Help, or F1.</footer>\n"
          "</body>\n</html>\n"))))
    (printf "~a pages and ~a pictures in ~a\n" n (length (help-images)) out)))

(main (command-line-arguments))
