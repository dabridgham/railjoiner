;;; sexp.scm - strict S-expression reader and writer for Railjoiner files.
;;;
;;; Chicken's own `read` is not used. Files are shared between people, so only
;;; plain data is accepted: lists, strings, symbols, integers, decimals and
;;; booleans. Errors carry line numbers because people edit these by hand.
;;; Comments are accepted on reading but are not preserved on saving.

(module rj-sexp
  (path-ending with-ending rj-error rj-error? rj-error-message
   decimal->number
   read-sexp-string read-sexp-file
   write-sexp-string write-sexp-file write-text-file
   read-whole-file spare-name move-aside)

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken file posix) (chicken flonum)
        (chicken format) (chicken io) (chicken pathname) (chicken platform) (chicken port) (chicken string))

(define max-depth 200)
(define line-width 78)

;; A file name's ending in small letters, "rjm" for Yard.RJM too, or #f. What
;; follows a dot is an ending only if it is letters: "Yard v1.2" has none.
(define (path-ending path)
  (let ((x (pathname-extension path)))
    (and x (> (string-length x) 0)
         (let loop ((l (string->list x)))
           (or (null? l) (and (char-alphabetic? (car l)) (loop (cdr l)))))
         (list->string (map char-downcase (string->list x))))))

;; A name typed without an ending, given this one.
(define (with-ending path ext)
  (if (path-ending path) path (string-append path "." ext)))

;;; --- errors ---------------------------------------------------------------

(define (rj-error fmt . args)
  (let ((msg (apply sprintf fmt args)))
    (abort (make-composite-condition
            (make-property-condition 'exn 'message msg 'arguments '()
                                     'location 'railjoiner)
            (make-property-condition 'railjoiner)))))

(define rj-error? (condition-predicate 'railjoiner))
(define rj-error-message (condition-property-accessor 'exn 'message))

;;; --- atoms ----------------------------------------------------------------

(define (digit? c) (and (char>=? c #\0) (char<=? c #\9)))
(define (letter? c)
  (or (and (char>=? c #\a) (char<=? c #\z))
      (and (char>=? c #\A) (char<=? c #\Z))))

(define (symbol-start? c)
  (or (letter? c) (memv c '(#\_ #\* #\/ #\< #\> #\= #\! #\?))))

(define (symbol-char? c)
  (or (letter? c) (digit? c)
      (memv c '(#\_ #\* #\/ #\< #\> #\= #\! #\? #\- #\+ #\. #\:))))

(define (all-chars? pred s)
  (let loop ((i 0))
    (or (= i (string-length s))
        (and (pred (string-ref s i)) (loop (+ i 1))))))

(define (valid-symbol-name? s)
  (and (> (string-length s) 0)
       (symbol-start? (string-ref s 0))
       (all-chars? symbol-char? s)))

(define (number-like? s)
  (let ((c (string-ref s 0)))
    (or (digit? c)
        (and (memv c '(#\+ #\- #\.))
             (> (string-length s) 1)
             (let ((d (string-ref s 1)))
               (or (digit? d) (char=? d #\.)))))))

;; Integers and finite decimals only. Decimals go through exact arithmetic:
;; string->number misreads about 2% of 17-digit values, which would break
;; round trips, and it also accepts ratios and turns 1e400 into infinity.
(define (decimal->number s)
  (let ((n (string-length s)))
    (define (digits i)                  ; index after a run of digits
      (if (and (< i n) (digit? (string-ref s i))) (digits (+ i 1)) i))
    (let* ((signed (and (> n 0) (memv (string-ref s 0) '(#\+ #\-))))
           (start (if signed 1 0))
           (int-end (digits start))
           (dot (and (< int-end n) (char=? (string-ref s int-end) #\.)))
           (frac-start (if dot (+ int-end 1) int-end))
           (frac-end (digits frac-start))
           (int-text (substring s start int-end))
           (frac-text (substring s frac-start frac-end))
           (expo? (and (< frac-end n)
                       (memv (string-ref s frac-end) '(#\e #\E))))
           (exp-text (if expo? (substring s (+ frac-end 1) n) "")))
      (and (or expo? (= frac-end n))
           (> (+ (string-length int-text) (string-length frac-text)) 0)
           (or (not expo?)
               (let ((m (string-length exp-text)))
                 (and (> m 0)
                      (let ((k (if (memv (string-ref exp-text 0) '(#\+ #\-))
                                   1 0)))
                        (and (> m k) (= (digits-end exp-text k) m))))))
           (let ((sign (if (and signed (char=? (string-ref s 0) #\-)) -1 1))
                 (e (if expo? (string->number (trim-plus exp-text)) 0)))
             (if (and (not dot) (not expo?))
                 (* sign (string->number int-text))
                 (and (< (abs e) 400)
                      (let* ((mant (string->number
                                    (string-append int-text frac-text)))
                             (scale (- e (string-length frac-text)))
                             ;; Up to 15 digits and a small power of ten are
                             ;; both exact as floats, and so one rounding,
                             ;; right by IEEE 754, gives the nearest: most
                             ;; numbers in files are such, and ratios are slow.
                             (x (if (and (< mant 1000000000000000) (<= -22 scale 0))
                                    (/ (exact->inexact mant) (vector-ref tens (- scale)))
                                    (exact->inexact (* mant (expt 10 scale))))))
                        (and (finite? x)
                             (if (= sign -1) (fpneg x) x))))))))))

(define tens (list->vector (let loop ((i 22) (out '()))
                             (if (< i 0) out (loop (- i 1) (cons (exact->inexact (expt 10 i)) out))))))

(define (digits-end s i)
  (if (and (< i (string-length s)) (digit? (string-ref s i)))
      (digits-end s (+ i 1))
      i))

(define (trim-plus s)
  (if (char=? (string-ref s 0) #\+) (substring s 1) s))

;;; --- reader ---------------------------------------------------------------

(define (read-sexp-string s)
  (let ((pos 0) (line 1) (n (string-length s)))
    (define (fail fmt . args)
      (rj-error "line ~a: ~a" line (apply sprintf fmt args)))
    (define (more?) (< pos n))
    (define (peek) (string-ref s pos))
    (define (advance!)
      (when (char=? (peek) #\newline) (set! line (+ line 1)))
      (set! pos (+ pos 1)))
    (define (skip-space!)
      (when (more?)
        (let ((c (peek)))
          (cond ((memv c '(#\space #\tab #\newline #\return))
                 (advance!) (skip-space!))
                ((char=? c #\;)
                 (let loop ()
                   (when (and (more?) (not (char=? (peek) #\newline)))
                     (advance!)
                     (loop)))
                 (skip-space!))))))
    (define (delimiter? c)
      (memv c '(#\space #\tab #\newline #\return #\( #\) #\" #\;)))
    (define (read-string-token)
      (advance!)                        ; opening quote
      (let ((out (open-output-string)) (start line))
        (let loop ()
          (unless (more?)
            (rj-error "line ~a: string is not closed" start))
          (let ((c (peek)))
            (cond
             ((char=? c #\") (advance!))
             ((char=? c #\\)
              (advance!)
              (unless (more?)
                (rj-error "line ~a: string is not closed" start))
              (let ((e (peek)))
                (if (char=? e #\x)
                    ;; \x followed by hex digits and a semicolon.
                    (let hex ((digits '()))
                      (advance!)
                      (unless (more?) (rj-error "line ~a: string is not closed" start))
                      (let ((d (peek)))
                        (if (char=? d #\;)
                            (let ((n (and (pair? digits)
                                          (string->number (list->string (reverse digits)) 16))))
                              (unless (and n (< n #x110000)) (fail "bad \\x escape"))
                              (write-char (integer->char n) out))
                            (if (and (< (length digits) 6)
                                     (or (char-numeric? d) (memv (char-downcase d) '(#\a #\b #\c #\d #\e #\f))))
                                (hex (cons d digits))
                                (fail "bad \\x escape")))))
                    (write-char
                     (case e
                       ((#\\) #\\) ((#\") #\") ((#\n) #\newline)
                       ((#\t) #\tab) ((#\r) #\return)
                       (else (fail "unknown string escape \\~a" e)))
                     out)))
              (advance!)
              (loop))
             (else (write-char c out) (advance!) (loop)))))
        (get-output-string out)))
    (define (read-atom)
      (let ((start pos))
        (let loop ()
          (when (and (more?) (not (delimiter? (peek))))
            (advance!)
            (loop)))
        (let ((t (substring s start pos)))
          (cond ((string=? t "#t") #t)
                ((string=? t "#f") #f)
                ((number-like? t)
                 (or (decimal->number t) (fail "bad number ~s" t)))
                ((valid-symbol-name? t) (string->symbol t))
                (else (fail "unexpected ~s" t))))))
    (define (read-list depth)
      (when (> depth max-depth) (fail "nested too deeply"))
      (let ((start line))
        (advance!)                      ; opening paren
        (let loop ((items '()))
          (skip-space!)
          (cond ((not (more?))
                 (rj-error "line ~a: list is not closed" start))
                ((char=? (peek) #\))
                 (advance!)
                 (reverse items))
                (else (loop (cons (read-datum depth) items)))))))
    (define (read-datum depth)
      (let ((c (peek)))
        (cond ((char=? c #\() (read-list (+ depth 1)))
              ((char=? c #\)) (fail "unexpected )"))
              ((char=? c #\") (read-string-token))
              (else (read-atom)))))
    ;; A UTF-8 byte order mark is what some Windows editors add.
    (when (and (>= n 3) (string=? (substring s 0 3) "\xef\xbb\xbf"))
      (set! pos 3))
    (skip-space!)
    (unless (more?) (fail "file is empty"))
    (let ((d (read-datum 0)))
      (skip-space!)
      (when (more?) (fail "unexpected text after the end of the document"))
      d)))

(define (read-sexp-file path)
  (read-sexp-string (read-whole-file path)))

;; A file's whole contents. One that is there but will not open, held by
;; another program on Windows say, is told of plainly.
(define (read-whole-file path)
  (handle-exceptions e
      (if (and (file-exists? path) (not (directory-exists? path)))
          (rj-error "~a could not be opened: is another program using it, or is it not yours to read?" path)
          (abort e))
    (call-with-input-file path (lambda (p) (read-string #f p)) #:binary)))

;;; --- writer ---------------------------------------------------------------

;; The shortest form that reads back exactly. Chicken's default of 15 digits
;; changes values, and a fixed 17 prints 0.1 as 0.10000000000000001.
(define (flonum->text x)
  (let ((saved (flonum-print-precision)))
    (dynamic-wind
     void
     (lambda ()
       (let loop ((p 15))
         (flonum-print-precision p)
         (let ((t (number->string x)))
           (if (or (= p 17) (eqv? (decimal->number t) x))
               t
               (loop (+ p 1))))))
     (lambda () (flonum-print-precision saved)))))

(define (string->text s)
  (with-output-to-string
    (lambda ()
      (write-char #\")
      (let loop ((i 0))
        (when (< i (string-length s))
          (let ((c (string-ref s i)))
            (case c
              ((#\\) (display "\\\\"))
              ((#\") (display "\\\""))
              ((#\newline) (display "\\n"))
              ((#\tab) (display "\\t"))
              ((#\return) (display "\\r"))
              (else
               ;; Other control characters, as an imported file may hold,
               ;; as R7RS writes them: \x8; for a backspace.
               (if (or (char<? c #\space) (char=? c #\delete))
                   (begin (display "\\x")
                          (display (number->string (char->integer c) 16))
                          (display ";"))
                   (write-char c)))))
          (loop (+ i 1))))
      (write-char #\"))))

(define (atom->text d)
  (cond ((string? d) (string->text d))
        ((symbol? d)
         (let ((s (symbol->string d)))
           (unless (valid-symbol-name? s)
             (rj-error "cannot write symbol ~s" s))
           s))
        ((exact-integer? d) (number->string d))
        ((flonum? d)
         (unless (finite? d) (rj-error "cannot write non-finite number"))
         (flonum->text d))
        ((eq? d #t) "#t")
        ((eq? d #f) "#f")
        (else (rj-error "cannot write value ~s" d))))

(define (proper-list? d)
  (cond ((null? d) #t)
        ((pair? d) (proper-list? (cdr d)))
        (else #f)))

(define (flat-text d)
  (cond ((null? d) "()")
        ((pair? d)
         (unless (proper-list? d) (rj-error "cannot write dotted list"))
         (string-append "(" (string-intersperse (map flat-text d) " ") ")"))
        (else (atom->text d))))

;; d on one line, or #f where that takes more than room characters: given up as
;; soon as it is known, as a document's outer lists would otherwise be written
;; out again at every depth.
(define (flat-within d room)
  (let ((left room))
    (define (take t)
      (set! left (- left (string-length t)))
      (and (>= left 0) t))
    (define (flat d)
      (if (pair? d)
          (begin
            (unless (proper-list? d) (rj-error "cannot write dotted list"))
            (and (take "()")
                 (let loop ((l d) (out '()))
                   (if (null? l)
                       (string-append "(" (string-intersperse (reverse out) " ") ")")
                       (and (or (null? out) (take " "))
                            (let ((t (flat (car l)))) (and t (loop (cdr l) (cons t out)))))))))
          (take (flat-text d))))
    (flat d)))

;; A list goes on one line if it fits. Otherwise its leading atoms stay with
;; the opening paren and everything else gets a line of its own, which keeps
;; version control diffs small.
(define (write-pretty d indent port)
  (let ((flat (if (pair? d) (flat-within d (- line-width indent)) (flat-text d))))
    (if flat
        (display flat port)
        (let loop ((items d) (first #t))
          (cond
           ((null? items) (display ")" port))
           ((and first (not (pair? (car items))))
            (display "(" port)
            (display (flat-text (car items)) port)
            (let leading ((rest (cdr items)))
              (if (and (pair? rest) (not (pair? (car rest))))
                  (begin (display " " port)
                         (display (flat-text (car rest)) port)
                         (leading (cdr rest)))
                  (loop rest #f))))
           (else
            (when first (display "(" port))
            (unless first
              (newline port)
              (display (make-string (+ indent 2) #\space) port))
            (write-pretty (car items) (+ indent (if first 1 2)) port)
            (loop (cdr items) #f)))))))

(define (write-sexp-string d)
  (with-output-to-string
    (lambda ()
      (write-pretty d 0 (current-output-port))
      (newline))))

;; Any error in the document happens before the file is touched.
(define (write-sexp-file path d)
  (write-text-file path (write-sexp-string d)))

;; Every file is written here: beside the target and renamed into place, so
;; that a failed save cannot damage the one already there. Chicken's ports do
;; not say when a write fails, as on a full disk, so the new file's size is
;; checked before it takes the old one's place. Binary mode keeps LF endings on
;; Windows. A link is written through, and the file keeps its permissions. A
;; file marked read-only is left alone: a rename would replace it all the same;
;; instead is what the message says can be done about it.
(define (write-text-file path text #!optional (instead "save under another name, or change that first"))
  (let* ((target (link-target path))
         (there (file-exists? target))
         (temp (begin
                 (when (and there (not (file-writable? target)))
                   (rj-error "~a is read-only, so it was not saved: ~a" path instead))
                 ((spare-name) target ".tmp")))
         (failed (lambda ()
                   (quietly (lambda () (delete-file* temp)))
                   (rj-error "~a could not be written: is the disk full, the folder read-only, or another program using it?" path))))
    (unless (handle-exceptions e #f
              (call-with-output-file temp (lambda (p) (write-string text #f p)) #:binary)
              (= (file-size temp) (string-length text)))
      (failed))
    (when there
      (quietly (lambda () (set-file-permissions! temp (file-permissions target)))))
    (unless (handle-exceptions e #f (replace-file temp target) #t)
      (failed))
    path))

(define (quietly thunk) (handle-exceptions e #f (thunk)))

;; The name for a file that lies beside path for a moment: one not in use, as
;; Yard.rjm.old may be a copy the person made. A parameter so that the tests
;; can name a full disk.
(define spare-name
  (make-parameter
   (lambda (path ending)
     (let loop ((n 1))
       (let ((name (string-append path (if (= n 1) "" (sprintf ".~a" n)) ending)))
         (if (file-exists? name) (loop (+ n 1)) name))))))

;; Where a chain of links leads, or path itself. Windows' are left to it.
(define (link-target path)
  (if (and (not (eq? (software-type) 'windows))
           (quietly (lambda () (symbolic-link? path))))
      (or (quietly (lambda () (read-symbolic-link path #t))) path)
      path))

;; Moves temp over path. Windows will not rename onto an existing file, so
;; there the old one steps aside first, and comes back if temp cannot take
;; its place, as when a virus scanner holds it.
(define (replace-file temp path)
  (if (and (eq? (software-type) 'windows) (file-exists? path))
      (move-aside temp path)
      (rename-file temp path #t)))

(define (move-aside temp path)
  (let ((old ((spare-name) path ".old")))
    (rename-file path old)
    (handle-exceptions e (begin (rename-file old path) (abort e))
      (rename-file temp path))
    (quietly (lambda () (delete-file* old)))))

) ; module
