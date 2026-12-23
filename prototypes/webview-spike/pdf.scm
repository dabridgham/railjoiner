;;; pdf.scm - full-size template output as a vector PDF. Pure Scheme, no UI.
;;;
;;; Browser engines apply their own print scaling, so 1:1 output is written
;;; here in physical units instead: 72 PDF points to the inch on every OS.
;;; Coordinates are integer milli-points, which avoids exponent notation.

(define page-w 8.5)                     ; Letter portrait, inches
(define page-h 11.0)
(define margin 0.25)                    ; unprintable edge
(define strip 1.25)                     ; ruler marks along the bottom
(define overlap 0.25)                   ; shared between adjacent tiles

(define (mp v) (number->string (inexact->exact (round (* v 72000.0)))))

(define (pdf-path pts)
  (with-output-to-string
    (lambda ()
      (let loop ((p pts) (op " m\n"))
        (unless (null? p)
          (display (mp (caar p))) (display " ")
          (display (mp (cdar p))) (display op)
          (loop (cdr p) " l\n")))
      (display "S\n"))))

;; Page furniture, in inches from the lower left of the sheet.
(define (ruler-marks label)
  (let* ((x margin) (y (+ margin 0.1)))
    (string-append
     "q 720 w\n"
     (mp x) " " (mp y) " " (mp 1.0) " " (mp 1.0) " re S\n"
     (pdf-path (list (cons (+ x 1.25) (+ y 0.4)) (cons (+ x 7.25) (+ y 0.4))))
     (apply string-append
            (map (lambda (i)
                   (pdf-path (list (cons (+ x 1.25 i) (+ y 0.3))
                                   (cons (+ x 1.25 i) (+ y 0.5)))))
                 '(0 1 2 3 4 5 6)))
     "Q\n"
     "q 1000 0 0 1000 0 0 cm BT /F1 10 Tf "
     (number->string (* 72 (+ x 1.25))) " " (number->string (* 72 (+ y 0.65)))
     " Td (" label ") Tj ET Q\n")))

(define (bbox pts)
  (let loop ((p pts) (x0 1e30) (y0 1e30) (x1 -1e30) (y1 -1e30))
    (if (null? p)
        (vector x0 y0 x1 y1)
        (loop (cdr p)
              (min x0 (caar p)) (min y0 (cdar p))
              (max x1 (caar p)) (max y1 (cdar p))))))

(define (hits? b wx0 wy0 wx1 wy1)
  (not (or (< (vector-ref b 2) wx0) (> (vector-ref b 0) wx1)
           (< (vector-ref b 3) wy0) (> (vector-ref b 1) wy1))))

;; lines: list of (width-in-inches . points) in world inches.
;; Returns the number of pages, or 0 if there was nothing to print.
(define (write-template-pdf path lines)
  (let* ((boxes (map (lambda (l) (cons l (bbox (cdr l)))) lines))
         (all (bbox (apply append (map cdr lines))))
         (cw (- page-w (* 2.0 margin)))
         (ch (- page-h (* 2.0 margin) strip))
         (stepx (- cw overlap)) (stepy (- ch overlap))
         (cols (max 1 (inexact->exact
                       (ceiling (/ (- (- (vector-ref all 2) (vector-ref all 0))
                                      overlap)
                                   stepx)))))
         (rows (max 1 (inexact->exact
                       (ceiling (/ (- (- (vector-ref all 3) (vector-ref all 1))
                                      overlap)
                                   stepy)))))
         (ox (vector-ref all 0)) (top (vector-ref all 3))
         (pages '()))
    (do ((r 0 (+ r 1))) ((= r rows))
      (do ((c 0 (+ c 1))) ((= c cols))
        (let* ((wx0 (+ ox (* c stepx))) (wx1 (+ wx0 cw))
               (wy1 (- top (* r stepy))) (wy0 (- wy1 ch))
               (sx (- margin wx0))      ; world inches to sheet inches
               (sy (- (+ margin strip) wy0))
               (inside (filter-boxes boxes wx0 wy0 wx1 wy1)))
          (unless (null? inside)
            (set! pages
              (cons
               (string-append
                "0.001 0 0 0.001 0 0 cm\n1 J 1 j\n"
                (ruler-marks (sprintf "Tile ~a-~a of ~a x ~a, 1 in square, 6 in bar"
                                      (+ r 1) (+ c 1) rows cols))
                "q " (mp margin) " " (mp (+ margin strip)) " "
                (mp cw) " " (mp ch) " re W n\n"
                (apply string-append
                       (map (lambda (l)
                              (string-append
                               (mp (car l)) " w\n"
                               (pdf-path
                                (map (lambda (p) (cons (+ (car p) sx)
                                                       (+ (cdr p) sy)))
                                     (cdr l)))))
                            inside))
                "Q\n")
               pages))))))
    (pdf-assemble path (reverse pages))))

(define (filter-boxes boxes wx0 wy0 wx1 wy1)
  (let loop ((b boxes) (out '()))
    (cond ((null? b) (reverse out))
          ((hits? (cdar b) wx0 wy0 wx1 wy1) (loop (cdr b) (cons (caar b) out)))
          (else (loop (cdr b) out)))))

;; Objects: 1 catalog, 2 page tree, 3 font, then a page and stream per tile.
(define (pdf-assemble path contents)
  (let* ((n (length contents))
         (page-id (lambda (i) (+ 4 (* 2 i))))
         (kids (string-intersperse
                (map (lambda (i) (sprintf "~a 0 R" (page-id i))) (iota* n))
                " "))
         (bodies
          (append
           (list "<< /Type /Catalog /Pages 2 0 R >>"
                 (sprintf "<< /Type /Pages /Count ~a /Kids [~a] >>" n kids)
                 "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>")
           (apply append
                  (map (lambda (i s)
                         (list
                          (sprintf "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 ~a ~a] /Contents ~a 0 R /Resources << /Font << /F1 3 0 R >> >> >>"
                                   (inexact->exact (* 72 page-w))
                                   (inexact->exact (* 72 page-h))
                                   (+ 1 (page-id i)))
                          (sprintf "<< /Length ~a >>\nstream\n~a\nendstream"
                                   (string-length s) s)))
                       (iota* n) contents))))
         (count (length bodies)))
    (call-with-output-file path
      (lambda (port)
        (let ((pos 0) (offsets '()))
          (define (emit s) (display s port)
            (set! pos (+ pos (string-length s))))
          (emit "%PDF-1.4\n")
          (let loop ((b bodies) (id 1))
            (unless (null? b)
              (set! offsets (cons pos offsets))
              (emit (sprintf "~a 0 obj\n~a\nendobj\n" id (car b)))
              (loop (cdr b) (+ id 1))))
          (let ((xref pos))
            (emit (sprintf "xref\n0 ~a\n0000000000 65535 f \n" (+ count 1)))
            (for-each
             (lambda (o)
               (let ((s (number->string o)))
                 (emit (string-append (make-string (- 10 (string-length s)) #\0)
                                      s " 00000 n \n"))))
             (reverse offsets))
            (emit (sprintf "trailer\n<< /Size ~a /Root 1 0 R >>\nstartxref\n~a\n%%EOF\n"
                           (+ count 1) xref))))))
    n))

(define (iota* n)
  (let loop ((i (- n 1)) (out '()))
    (if (< i 0) out (loop (- i 1) (cons i out)))))
