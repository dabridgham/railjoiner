;;; pdf.scm - a small vector PDF writer. Pure Scheme, no UI.
;;;
;;; Pages are built from strings of PDF drawing operators made by the procedures
;;; here, in points (72 to the inch) from the lower left of the sheet, and
;;; written by pdf-write. Browser engines apply their own print scaling, so
;;; Railjoiner writes PDFs itself rather than printing through the webview.
;;;
;;; Text is Helvetica or Helvetica-Bold, which every PDF reader has, in the
;;; WinAnsi encoding: Latin-1 letters print, and anything else shows as ?.

(module rj-pdf
  (pdf-num pdf-stroke pdf-fill pdf-fill-stroke pdf-clip pdf-text text-width
   pdf-circle pdf-write)

(import scheme (chicken base) (chicken bitwise) (chicken format) (chicken string) (chicken io)
        (chicken port) rj-sexp)

;; A number as PDF wants it: plain decimals, never an exponent.
(define (pdf-num v)
  (let* ((n (inexact->exact (round (* v 100))))
         (neg (< n 0)) (a (abs n))
         (whole (quotient a 100)) (frac (remainder a 100)))
    (string-append (if (and neg (> a 0)) "-" "")
                   (number->string whole)
                   (cond ((= frac 0) "")
                         ((= (remainder frac 10) 0) (sprintf ".~a" (quotient frac 10)))
                         ((< frac 10) (sprintf ".0~a" frac))
                         (else (sprintf ".~a" frac))))))

(define (xy p) (string-append (pdf-num (car p)) " " (pdf-num (cadr p))))

(define (path-ops pts closed)
  (if (null? pts)
      ""
      (string-append
       (xy (car pts)) " m\n"
       (apply string-append (map (lambda (p) (string-append (xy p) " l\n")) (cdr pts)))
       (if closed "h\n" ""))))

;; A colour is a grey level from 0 (black) to 1 (white), or (r g b).
(define (colour c stroke?)
  (if (pair? c)
      (sprintf "~a ~a ~a ~a\n" (pdf-num (car c)) (pdf-num (cadr c)) (pdf-num (caddr c))
               (if stroke? "RG" "rg"))
      (sprintf "~a ~a\n" (pdf-num c) (if stroke? "G" "g"))))

(define (dash-ops dash)
  (if dash
      (sprintf "[~a] 0 d\n" (string-intersperse (map pdf-num dash) " "))
      ""))

;; A line through points; closed joins the last back to the first.
(define (pdf-stroke pts #!key (width 1.0) (colour 0) (dash #f) (closed #f))
  (if (or (null? pts) (null? (cdr pts)))
      ""
      (string-append "q\n" (sprintf "~a w 1 J 1 j\n" (pdf-num width))
                     (colour* colour #t) (dash-ops dash)
                     (path-ops pts closed) "S\nQ\n")))

(define colour* colour)

(define (pdf-fill pts #!key (colour 0))
  (if (or (null? pts) (null? (cdr pts)))
      ""
      (string-append "q\n" (colour* colour #f) (path-ops pts #t) "f\nQ\n")))

(define (pdf-fill-stroke pts #!key (fill 1) (colour 0) (width 1.0))
  (if (or (null? pts) (null? (cdr pts)))
      ""
      (string-append "q\n" (sprintf "~a w 1 J 1 j\n" (pdf-num width))
                     (colour* fill #f) (colour* colour #t) (path-ops pts #t) "B\nQ\n")))

;; Clips what follows, up to the Q that closes the q the caller opened.
(define (pdf-clip pts) (string-append (path-ops pts #t) "W n\n"))

;; A circle as a polygon, fine enough for the small marks it is used for.
(define (pdf-circle c r)
  (let loop ((i 0) (out '()))
    (if (= i 16)
        (reverse out)
        (let ((t (* i (/ 3.141592653589793 8))))
          (loop (+ i 1) (cons (list (+ (car c) (* r (cos t))) (+ (cadr c) (* r (sin t)))) out))))))

;;; --- text -------------------------------------------------------------------

;; Helvetica's widths, in thousandths of the size, for characters 32 to 126.
(define helvetica-widths
  '#(278 278 355 556 556 889 667 191 333 333 389 584 278 333 278 278
     556 556 556 556 556 556 556 556 556 556 278 278 584 584 584 556
     1015 667 667 722 722 667 611 778 722 278 500 667 556 833 722 778
     667 778 722 667 611 722 667 944 667 667 611 278 278 278 469 556
     333 556 556 500 556 556 278 556 556 222 222 500 222 833 556 556
     556 556 333 500 278 556 500 722 500 500 500 334 260 334 584))

;; Characters of a UTF-8 string as code points; a stray byte stands for itself.
(define (code-points s)
  (let ((n (string-length s)))
    (let loop ((i 0) (out '()))
      (if (>= i n)
          (reverse out)
          (let* ((b (char->integer (string-ref s i)))
                 (k (cond ((< b #x80) 0) ((= (bitwise-and b #xe0) #xc0) 1)
                          ((= (bitwise-and b #xf0) #xe0) 2) ((= (bitwise-and b #xf8) #xf0) 3)
                          (else 0))))
            (if (or (= k 0) (> (+ i k) (- n 1)))
                (loop (+ i 1) (cons b out))
                (let more ((j 1) (cp (bitwise-and b (case k ((1) #x1f) ((2) #x0f) (else #x07)))))
                  (if (> j k)
                      (loop (+ i k 1) (cons cp out))
                      (more (+ j 1) (+ (* cp 64)
                                       (bitwise-and (char->integer (string-ref s (+ i j))) #x3f)))))))))))

;; The WinAnsi byte for a code point, or ? for one it lacks.
(define winansi-extra
  '((#x2018 . #x91) (#x2019 . #x92) (#x201c . #x93) (#x201d . #x94) (#x2022 . #x95)
    (#x2013 . #x96) (#x2014 . #x97) (#x2026 . #x85) (#x20ac . #x80) (#x2122 . #x99)))

(define (winansi cp)
  (cond ((< cp 128) cp)
        ((<= 160 cp 255) cp)
        ((assv cp winansi-extra) => cdr)
        (else 63)))

(define (char-width b)
  (if (<= 32 b 126) (vector-ref helvetica-widths (- b 32)) 556))

;; How wide text is at this size, in points. Bold is a little wider.
(define (text-width text size #!optional bold)
  (* size (if bold 1.06 1.0) 0.001
     (apply + (map (lambda (cp) (char-width (winansi cp))) (code-points text)))))

(define (pdf-string text)
  (string-append
   "("
   (apply string-append
          (map (lambda (cp)
                 (let ((b (winansi cp)))
                   (cond ((memv b '(40 41 92)) (string #\\ (integer->char b)))
                         ((<= 32 b 126) (string (integer->char b)))
                         (else (let ((o (number->string b 8)))
                                 (string-append "\\" (make-string (- 3 (string-length o)) #\0) o))))))
               (code-points text)))
   ")"))

;; Text at (x y), its baseline there. align is left, centre or right, and angle
;; turns it anticlockwise in degrees about (x y).
(define (pdf-text x y size text #!key bold (align 'left) (angle 0.0) (colour 0))
  (let* ((w (text-width text size bold))
         (shift (case align ((centre) (/ w -2.0)) ((right) (- w)) (else 0.0)))
         (r (* angle (/ 3.141592653589793 180.0)))
         (c (cos r)) (s (sin r)))
    (string-append
     "q\n" (colour* colour #f) "BT\n"
     (sprintf "/~a ~a Tf\n" (if bold "F2" "F1") (pdf-num size))
     (sprintf "~a ~a ~a ~a ~a ~a Tm\n"
              (pdf-num4 c) (pdf-num4 s) (pdf-num4 (- s)) (pdf-num4 c)
              (pdf-num (+ x (* shift c))) (pdf-num (+ y (* shift s))))
     (pdf-string text) " Tj\nET\nQ\n")))

;; Four places, for the turn of text.
(define (pdf-num4 v)
  (let* ((n (inexact->exact (round (* v 10000)))) (a (abs n)))
    (string-append (if (< n 0) "-" "") (number->string (quotient a 10000)) "."
                   (let ((f (number->string (remainder a 10000))))
                     (string-append (make-string (- 4 (string-length f)) #\0) f)))))

;;; --- the file ----------------------------------------------------------------

;; pages: a list of (width height content), sizes in points. Written in binary,
;; so the offsets PDF readers need are the same on every OS.
(define (pdf-write path pages)
  (let* ((n (length pages))
         (page-id (lambda (i) (+ 5 (* 2 i))))
         (bodies
          (append
           (list "<< /Type /Catalog /Pages 2 0 R >>"
                 (sprintf "<< /Type /Pages /Count ~a /Kids [~a] >>" n
                          (string-intersperse
                           (let loop ((i 0)) (if (= i n) '() (cons (sprintf "~a 0 R" (page-id i)) (loop (+ i 1)))))
                           " "))
                 "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>"
                 "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold /Encoding /WinAnsiEncoding >>")
           (let loop ((ps pages) (i 0))
             (if (null? ps)
                 '()
                 (let ((p (car ps)))
                   (append
                    (list (sprintf "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ~a ~a] /Contents ~a 0 R /Resources << /Font << /F1 3 0 R /F2 4 0 R >> >> >>"
                                   (pdf-num (car p)) (pdf-num (cadr p)) (+ 1 (page-id i)))
                          (sprintf "<< /Length ~a >>\nstream\n~a\nendstream"
                                   (string-length (caddr p)) (caddr p)))
                    (loop (cdr ps) (+ i 1))))))))
         (count (length bodies)))
    (write-text-file path
     (call-with-output-string
      (lambda (port)
        (let ((pos 0) (offsets '()))
          (define (emit s) (write-string s #f port) (set! pos (+ pos (string-length s))))
          (emit "%PDF-1.4\n")
          (let loop ((b bodies) (id 1))
            (unless (null? b)
              (set! offsets (cons pos offsets))
              (emit (sprintf "~a 0 obj\n~a\nendobj\n" id (car b)))
              (loop (cdr b) (+ id 1))))
          (let ((xref pos))
            (emit (sprintf "xref\n0 ~a\n0000000000 65535 f \n" (+ count 1)))
            (for-each (lambda (o)
                        (let ((s (number->string o)))
                          (emit (string-append (make-string (- 10 (string-length s)) #\0) s " 00000 n \n"))))
                      (reverse offsets))
            (emit (sprintf "trailer\n<< /Size ~a /Root 1 0 R >>\nstartxref\n~a\n%%EOF\n"
                           (+ count 1) xref)))))))
    n))

) ; module
