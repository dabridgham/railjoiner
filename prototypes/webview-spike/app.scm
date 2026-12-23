;;; app.scm - webview spike: draw an .xtc file, drag Cornu ends, print 1:1.
;;;
;;;   ./spike FILE.xtc            open the window
;;;   ./spike --check DIR         solver test against stored curves, no UI
;;;   ./spike --selftest FILE     scripted drag; prints results, then quits
;;;   ./spike --pdf OUT FILE      write the 1:1 template PDF, no UI

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken foreign)
        (chicken process-context)
        (chicken format) (chicken io) (chicken pathname) (chicken port)
        (chicken sort) (chicken string)
        (chicken time))

(define (cons* x . rest)
  (if (null? rest) x (cons x (apply cons* rest))))

(define (string-for-each proc s)
  (do ((i 0 (+ i 1))) ((= i (string-length s)))
    (proc (string-ref s i))))

(include "cornu.scm")
(include "xtc.scm")
(include "pdf.scm")

(foreign-declare "#include <time.h>")
(define current-microseconds
  (foreign-lambda* double ()
    "struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t);
     C_return(t.tv_sec * 1e6 + t.tv_nsec / 1e3);"))

(foreign-declare "#include <webview/webview.h>")
;;; --- webview binding ------------------------------------------------------

(define-foreign-type webview c-pointer)

(define wv-create (foreign-lambda webview "webview_create" int c-pointer))
(define wv-destroy (foreign-lambda int "webview_destroy" webview))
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

(define *window* #f)
(define *handlers* '())

(define-external (spike_dispatch (c-string id) (c-string req) (long n)) void
  (let ((proc (cdr (assv n *handlers*))))
    (handle-exceptions e
      (wv-return *window* id 1
                 (json-string
                  (with-output-to-string (lambda () (print-error-message e)))))
      (wv-return *window* id 0 (proc req)))))

(define (bind! name proc)
  (let ((n (length *handlers*)))
    (set! *handlers* (cons (cons n proc) *handlers*))
    (wv-bind *window* name (location spike_dispatch) n)))

;;; --- JSON output and request parsing -------------------------------------

(define (json-number n) (number->string (exact->inexact n)))

(define (json-string s)
  (with-output-to-string
    (lambda ()
      (write-char #\")
      (string-for-each
       (lambda (ch)
         (let ((c (char->integer ch)))
           (cond ((memv ch '(#\" #\\)) (write-char #\\) (write-char ch))
                 ((or (< c 32) (> c 126)) (write-char #\?))
                 (else (write-char ch)))))
       s)
      (write-char #\"))))

(define (json-points pts)
  (string-intersperse
   (map (lambda (p)
          (string-append (json-number (car p)) "," (json-number (cdr p))))
        pts)
   ","))

(define (json-array items)
  (string-append "[" (string-intersperse items ",") "]"))

;; Requests are JSON arrays of numbers; that is all the spike ever sends.
(define (request-numbers req)
  (map string->number (string-split req "[], ")))

(define (model-json m)
  (string-append
   "{\"title\":" (json-string (model-title m))
   ",\"room\":[" (json-number (car (model-room m))) ","
   (json-number (cdr (model-room m))) "]"
   ",\"polys\":"
   (json-array
    (map (lambda (p)
           (string-append "{\"k\":\"" (symbol->string (car p))
                          "\",\"id\":" (number->string (cadr p))
                          ",\"p\":[" (json-points (cddr p)) "]}"))
         (model-polys m)))
   ",\"texts\":"
   (json-array
    (map (lambda (t)
           (string-append "{\"x\":" (json-number (car t))
                          ",\"y\":" (json-number (cadr t))
                          ",\"s\":" (json-number (caddr t))
                          ",\"t\":" (json-string (cadddr t)) "}"))
         (model-texts m)))
   ",\"cornus\":"
   (json-array
    (map (lambda (c)
           (string-append "{\"id\":" (number->string (cornu-id c))
                          ",\"ends\":[" (json-number (cornu-x0 c)) ","
                          (json-number (cornu-y0 c)) ","
                          (json-number (cornu-x1 c)) ","
                          (json-number (cornu-y1 c)) "]}"))
         (vector->list (model-cornus m))))
   "}"))

;;; --- application handlers ------------------------------------------------

;; Cornu id -> world polyline, for curves changed in this session.
(define *edited* '())

(define (remove-edited id l)
  (cond ((null? l) '())
        ((= (caar l) id) (cdr l))
        (else (cons (car l) (remove-edited id (cdr l))))))

(define (export-pdf model out)
  (let ((lines
         (append
          (let loop ((p (model-polys model)) (acc '()))
            (cond ((null? p) (reverse acc))
                  ((and (eq? (caar p) 'c) (assv (cadar p) *edited*))
                   (loop (cdr p) acc))
                  (else
                   (loop (cdr p)
                         (cons (cons (if (eq? (caar p) 'd) 0.01 0.02)
                                     (cddar p))
                               acc)))))
          (map (lambda (e) (cons 0.02 (cdr e))) *edited*))))
    (write-template-pdf out lines)))

(define (handle-solve model req)
  (let* ((n (request-numbers req))
         (i (inexact->exact (car n)))
         (c (vector-ref (model-cornus model) i))
         (start (current-microseconds))
         (x0 (exact->inexact (list-ref n 1)))
         (y0 (exact->inexact (list-ref n 2)))
         (x1 (exact->inexact (list-ref n 3)))
         (y1 (exact->inexact (list-ref n 4)))
         (r (cornu-solve c x0 y0 x1 y1 (cornu-state c))))
    (if (not r)
        "{\"ok\":false}"
        (let* ((s (car r)) (th0 (cadr r)) (k0 (caddr r))
               (pts (cornu-points s x0 y0 th0 k0 96))
               (us (- (current-microseconds) start)))
          (cornu-state-set! c s)
          (set! *edited* (cons (cons (cornu-id c) pts)
                               (remove-edited (cornu-id c) *edited*)))
          (string-append
           "{\"ok\":true,\"p\":[" (json-points pts)
           "],\"length\":" (json-number (vector-ref s 0))
           ",\"minRadius\":" (json-number (cornu-min-radius s k0))
           ",\"us\":" (number->string (round us)) "}")))))

(define (open-window path mode)
  (let* ((model (read-xtc path))
         (dir (or (pathname-directory (program-name)) "."))
         (html (call-with-input-file (make-pathname dir "ui.html")
                 (lambda (p) (read-string #f p))))
         (w (wv-create (if (string=? (or (get-environment-variable
                                          "SPIKE_DEBUG") "") "") 0 1)
                       #f)))
    (set! *window* w)
    (wv-set-title w (string-append "Module spike - " (pathname-strip-directory path)))
    (wv-set-size w 1100 760)
    (bind! "rpcModel" (lambda (req) (model-json model)))
    (bind! "rpcSolve" (lambda (req) (handle-solve model req)))
    (bind! "rpcReport" (lambda (req) (print "REPORT " req) "null"))
    (bind! "rpcQuit" (lambda (req) (wv-terminate *window*) "null"))
    (bind! "rpcExportPdf"
           (lambda (req)
             (let* ((name (string-append
                           (pathname-file path) "-template.pdf"))
                    (out (make-pathname (current-directory) name))
                    (pages (export-pdf model out)))
               (string-append "{\"path\":" (json-string out)
                              ",\"pages\":" (number->string pages) "}"))))
    (when (and (pair? mode) (eq? (car mode) 'selftest))
      (wv-init w "window.SPIKE_MODE='selftest';"))
    (wv-set-html w html)
    (wv-run w)
    (wv-destroy w)))

;;; --- solver check against xtrkcad's stored curves -------------------------

;; Squared distance from point p to the segment a-b, so that the result
;; measures the curve and not the spacing of its flattened points.
(define (segment-dist2 p a b)
  (let* ((ax (car a)) (ay (cdr a))
         (dx (- (car b) ax)) (dy (- (cdr b) ay))
         (len2 (+ (* dx dx) (* dy dy)))
         (u (if (= len2 0.0)
                0.0
                (max 0.0 (min 1.0 (/ (+ (* (- (car p) ax) dx)
                                        (* (- (cdr p) ay) dy))
                                     len2)))))
         (ex (- (car p) (+ ax (* u dx))))
         (ey (- (cdr p) (+ ay (* u dy)))))
    (+ (* ex ex) (* ey ey))))

(define (bezier-deviation curve bez)
  (let loop ((pts (let ((all (bezier-points bez)))
                    (list (list-ref all 0) (list-ref all 3) (list-ref all 6)
                          (list-ref all 9) (list-ref all 12) (list-ref all 15)
                          (list-ref all 18) (list-ref all 21) (list-ref all 24))))
             (worst 0.0))
    (if (null? pts)
        worst
        (let* ((p (car pts))
               (best (let scan ((c curve) (b 1e30))
                       (if (or (null? c) (null? (cdr c)))
                           b
                           (scan (cdr c)
                                 (min b (segment-dist2 p (car c) (cadr c))))))))
          (loop (cdr pts) (max worst (sqrt best)))))))

(define (percentile sorted q)
  (list-ref sorted
            (inexact->exact (floor (* q (- (length sorted) 1))))))

(define (check-cornu c)
  ;; Returns (deviation cold-us warm-us), or #f if unsolved.
  (let* ((t0 (current-microseconds))
         (r (cornu-solve c (cornu-x0 c) (cornu-y0 c)
                         (cornu-x1 c) (cornu-y1 c)))
         (t1 (current-microseconds)))
    (and r
         (let* ((s (car r))
                ;; A small drag, as the UI would ask for.
                (w (cornu-solve c (+ (cornu-x0 c) 0.05) (+ (cornu-y0 c) 0.03)
                                (cornu-x1 c) (cornu-y1 c) s))
                (t2 (current-microseconds))
                (curve (cornu-points s (cornu-x0 c) (cornu-y0 c)
                                     (cadr r) (caddr r) 600))
                (dev (apply max (map (lambda (b) (bezier-deviation curve b))
                                     (cornu-beziers c)))))
           (list dev (- t1 t0) (- t2 t1))))))

(define (run-check dir)
  (let ((seen '()) (results '()) (unsolved 0) (empty 0))
    (for-each
     (lambda (name)
       (when (member (pathname-extension name) '("xtc" "xti"))
         (vector-for-each
          (lambda (c)
            (let ((key (list (cornu-x0 c) (cornu-y0 c) (cornu-a0 c)
                             (cornu-x1 c) (cornu-y1 c) (cornu-a1 c))))
              (unless (member key seen)
                (set! seen (cons key seen))
                (if (null? (cornu-beziers c))
                    (set! empty (+ empty 1))
                    (let ((r (check-cornu c)))
                      (if r
                          (set! results (cons r results))
                          (set! unsolved (+ unsolved 1))))))))
          (model-cornus (read-xtc (make-pathname dir name))))))
     (sort (directory dir) string<?))
    (let* ((sorted (sort (map car results) <)) (n (length sorted))
           (mean (lambda (f) (/ (apply + (map f results)) n))))
      (printf "compared ~a; no W3 data ~a; unsolved ~a\n" n empty unsolved)
      (printf "p50 ~a  p90 ~a  p99 ~a  max ~a (inches)\n"
              (percentile sorted 0.5) (percentile sorted 0.9)
              (percentile sorted 0.99) (percentile sorted 1.0))
      (printf "mean cold solve ~a us; mean warm solve ~a us\n"
              (round (mean cadr)) (round (mean caddr))))))

(define (vector-for-each proc v)
  (do ((i 0 (+ i 1))) ((= i (vector-length v)))
    (proc (vector-ref v i))))

;;; --- entry point ---------------------------------------------------------

(define (main args)
  (cond
   ((and (= (length args) 2) (string=? (car args) "--check"))
    (run-check (cadr args)))
   ((and (= (length args) 2) (string=? (car args) "--selftest"))
    (open-window (cadr args) '(selftest)))
   ((and (= (length args) 3) (string=? (car args) "--pdf"))
    (print (export-pdf (read-xtc (caddr args)) (cadr args)) " pages"))
   ((= (length args) 1)
    (open-window (car args) '()))
   (else
    (print "usage: spike FILE.xtc | --check DIR | --selftest FILE"
           " | --pdf OUT FILE"))))

(main (command-line-arguments))
