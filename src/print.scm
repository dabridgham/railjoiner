;;; print.scm - a layout printed on one sheet, for handing out at a show to set
;;; up by. Pure Scheme, no UI; the PDF itself is rj-pdf's.
;;;
;;; The drawing is turned to suit the sheet and printed as large as it fits, at
;;; a scale rounded to read cleanly and measured with its scale bar. The data block
;;; takes two lines, to leave the sheet to the drawing: a header with the
;;; layout's name and venue, and a footer with a scale bar, who drew it, the
;;; file's date, the scale and how many modules.

(module rj-print
  (print-layout data-block paper-sizes paper-name placed-shapes)

(import scheme (chicken base) (chicken bitwise) (chicken format) (chicken string)
        rj-sexp rj-node rj-geometry rj-model rj-layout rj-venue rj-pdf rj-checks)


;; Width and height in inches, portrait, and a name to show.
(define paper-sizes
  '((letter 8.5 11.0 "Letter")
    (legal 8.5 14.0 "Legal")
    (tabloid 11.0 17.0 "Tabloid (11 x 17)")
    (a4 8.27 11.69 "A4")
    (a3 11.69 16.54 "A3")))

(define (paper-name p) (let ((f (assq p paper-sizes))) (if f (cadddr f) (symbol->string p))))

(define margin 0.4)                     ; inches, kept clear at the sheet's edge
(define header 0.3)                     ; inches at the top for the name
(define footer 0.3)                     ; inches at the bottom for the rest
(define gap 0.08)                       ; between them and the drawing

;;; --- what is drawn, in layout inches ----------------------------------------

(define track-kinds '(straight curve cornu bezier turnout turntable))

;; Each placed module as (instance module outlines tracks centre long short angle):
;; outlines and tracks in layout coordinates; the centre and sizes of its
;; largest section, and the angle of that section's long side, for its name.
(define (placed-shapes s)
  (mapcat
   (lambda (p)
     (let ((m (placed-module s p)) (at (args p 'pos)) (turn (value p 'angle)))
       (if (not m)
           '()
           (let* ((sk (entry m 'sketch))
                  (local (map (lambda (sec) (section-polygon sk sec)) (module-sections m)))
                  (pts (concat local))
                  (w (lambda (q) (world at turn q)))
                  (tracks (mapcat (lambda (sec)
                                    (mapcat (lambda (item)
                                              (map (lambda (pl) (map w (cddr pl)))
                                                   (keep (lambda (pl) (eq? (car pl) 't))
                                                         (item-polylines item))))
                                            (keep (lambda (x) (and (pair? x) (memq (car x) track-kinds)))
                                                  (cdr sec))))
                                  (module-sections m)))
                  ;; Structures placed from a library, as (points style), style
                  ;; being #f or (colour filled?).
                  (structures
                   (mapcat (lambda (sec)
                             ;; And the module's own drawings, mirrored from its
                             ;; sketch, and those of parts placed with track.
                             (mapcat (lambda (item)
                                       (map (lambda (pl) (list (map w (cdddr pl)) (caddr pl)))
                                            (shown-shapes item)))
                                     (cdr sec)))
                           (module-sections m))))
             ;; One with no outline is its track and drawings, named in the
             ;; box round them.
             (if (and (null? pts) (null? tracks) (null? structures))
                 '()
                 (let* ((big (if (pair? pts)
                                 (biggest-polygon local)
                                 (own-points m)))
                        (x0 (smallest (map car big))) (x1 (largest (map car big)))
                        (y0 (smallest (map cadr big))) (y1 (largest (map cadr big)))
                        (wide (>= (- x1 x0) (- y1 y0)))
                        (dir (world '(0.0 0.0) turn (if wide '(1.0 0.0) '(0.0 1.0)))))
                   ;; A piece other than the first placed is named by its sections alone.
                   (list (list (if (eq? p (car (keep (lambda (q) (equal? (place-group q) (place-group p)))
                                                     (layout-places s))))
                                   (place-group p)
                                   (cons 'piece (string-intersperse (args p 'sections) ", ")))
                               m
                               ;; Holes after the sections, so they are drawn over them.
                               (map (lambda (o) (map w o))
                                    (append (keep pair? local) (mapcat (lambda (sec) (section-holes sk sec))
                                                          (module-sections m))))
                               tracks
                               (w (list (/ (+ x0 x1) 2.0) (/ (+ y0 y1) 2.0)))
                               (max (- x1 x0) (- y1 y0)) (min (- x1 x0) (- y1 y0))
                               (upright (* (/ 180.0 3.141592653589793)
                                           (atan (cadr dir) (car dir))))
                               structures
                               ;; Its labels: centre, height in inches, and
                               ;; angle, turned with the module but never
                               ;; upside down.
                               (let ((d (world '(0.0 0.0) turn '(1.0 0.0))))
                                 (map (lambda (l)
                                        (list (w (args l 'pos)) (value l 'size 1.0) (value l 'text)
                                              (upright (+ (value l 'angle 0.0)
                                                          (* (/ 180.0 3.141592653589793)
                                                             (atan (cadr d) (car d)))))
                                              (value l 'colour #f)))
                                      (entries m 'label)))))))))))
   (layout-places s)))

;; Every point of a module's track and drawings, where it was drawn.
(define (own-points m)
  (mapcat (lambda (sec)
            (mapcat (lambda (item)
                      (append (if (memq (car item) track-kinds)
                                  (mapcat (lambda (pl) (if (eq? (car pl) 't) (cddr pl) '())) (item-polylines item))
                                  '())
                              (mapcat cdddr (shown-shapes item))))
                    (keep pair? (cdr sec))))
          (module-sections m)))

;; The polygon of largest area.
(define (biggest-polygon polys)
  (let loop ((ps polys) (best #f) (most -1.0))
    (if (null? ps)
        best
        (let ((a (abs (area (car ps)))))
          (if (> a most) (loop (cdr ps) (car ps) a) (loop (cdr ps) best most))))))

(define (area poly)
  (if (null? poly)
      0.0
      (let loop ((p poly) (sum 0.0))
        (if (null? p)
            (/ sum 2.0)
            (let ((a (car p)) (b (if (null? (cdr p)) (car poly) (cadr p))))
              (loop (cdr p) (+ sum (- (* (car a) (cadr b)) (* (car b) (cadr a))))))))))

(define (find-module s p)
  (let ((f (keep (lambda (m) (and (equal? (module-id m) (value p 'module))
                                  (equal? (module-revision m) (value p 'revision))))
                 (layout-modules s))))
    (and (pair? f) (car f))))

;; An angle for text, turned so that it never reads upside down.
(define (upright a)
  (let ((a (- a (* 360.0 (floor (/ (+ a 180.0) 360.0))))))
    (cond ((> a 90.0) (- a 180.0)) ((<= a -90.0) (+ a 180.0)) (else a))))

;;; --- scale ------------------------------------------------------------------

;; The scale that fills the sheet, fit being paper inches per layout inch,
;; rounded down to a figure that reads cleanly: so many feet to the inch, to a
;; tenth, or 1:n. As (paper inches per layout inch . text).
(define (fill-scale fit units)
  (if (eq? units 'metres)
      (let ((n (inexact->exact (ceiling (- (/ 1.0 fit) 1e-9)))))
        (cons (/ 1.0 n) (sprintf "1:~a" n)))
      (let* ((tenths (inexact->exact (ceiling (- (/ 10.0 (* 12.0 fit)) 1e-9))))
             (ft (/ tenths 10.0)))
        (cons (/ 1.0 (* 12.0 ft))
              (sprintf "1 in = ~a ft"
                       (if (= 0 (modulo tenths 10)) (quotient tenths 10) ft))))))

;;; --- the data block -----------------------------------------------------------

;; The title, then rows of (label value), as both the window and the sheet show
;; them. date is the file's date as text; scale is #f where none applies.
(define (data-block s date #!optional scale)
  (let* ((v (layout-venue s))
         (places (layout-places s))
         (owners (let loop ((ps places) (out '()))
                   (if (null? ps)
                       out
                       (let* ((m (find-module s (car ps))) (o (and m (value m 'owner #f))))
                         (loop (cdr ps) (if (and o (not (member o out))) (cons o out) out))))))
         ;; A module placed as pieces is one module.
         (n (length (let loop ((ps places) (out '()))
                      (cond ((null? ps) out)
                            ((member (place-group (car ps)) out) (loop (cdr ps) out))
                            (else (loop (cdr ps) (cons (place-group (car ps)) out))))))))
    (cons (value s 'name)
          (append
           (if v (list (list "Venue" (value v 'name))) '())
           (list (list "Drawn by" (value s 'drawn-by "")))
           (list (list "Date" date))
           (if scale (list (list "Scale" scale)) '())
           (list (list "Modules"
                       (string-append
                        (sprintf "~a" n)
                        (if (null? owners) ""
                            (sprintf " from ~a owner~a" (length owners)
                                     (if (= (length owners) 1) "" "s"))))))))))

;;; --- the sheet --------------------------------------------------------------

;; Writes the layout to path on one sheet of paper (a key of paper-sizes), as
;; large as the sheet allows: the whole room, or with crop just the modules
;; and an aisle's width round them, the room cut off beyond.
;; Returns the scale's text and whether the sheet was turned to landscape.
(define (print-layout s path #!key (paper 'letter) (date "") (crop #f))
  (let* ((size (or (assq paper paper-sizes) (rj-error "no paper size ~a" paper)))
         (venue (layout-venue s))
         (units (if venue (value venue 'display-units 'feet) 'feet))
         (shapes (placed-shapes s))
         (areas (if venue (venue-areas venue) '()))
         (strokes (if venue (venue-strokes venue) '()))
         (vlabels (if venue (venue-labels venue) '()))
         (mods (mapcat (lambda (sh) (if (null? (caddr sh)) (concat (cadddr sh)) (concat (caddr sh)))) shapes))
         (all (if (and crop (pair? mods))
                  (let* ((a (layout-aisle s))
                         (x0 (smallest (map car mods))) (x1 (largest (map car mods)))
                         (y0 (smallest (map cadr mods))) (y1 (largest (map cadr mods))))
                    (list (list (- x0 a) (- y0 a)) (list (+ x1 a) (+ y1 a))))
                  (append mods (mapcat cadr areas) (mapcat cadr strokes)))))
    (when (null? all) (rj-error "there is nothing to print yet"))
    (let* ((bx0 (smallest (map car all))) (bx1 (largest (map car all)))
           (by0 (smallest (map cadr all))) (by1 (largest (map cadr all)))
           (bw (max (- bx1 bx0) 1.0)) (bh (max (- by1 by0) 1.0))
           (fit-in (lambda (w h)
                     (min (/ (- w (* 2 margin)) bw)
                          (/ (- h (* 2 margin) header footer (* 2 gap)) bh))))
           (pw (cadr size)) (ph (caddr size))
           (landscape (> (fit-in ph pw) (fit-in pw ph)))
           (W (if landscape ph pw)) (H (if landscape pw ph))
           (sc (fill-scale (fit-in W H) units))
           (r (* 72.0 (car sc)))                      ; points per layout inch
           ;; The drawing area, in points, and the drawing centred in it.
           (ax0 (* 72 margin)) (ax1 (* 72 (- W margin)))
           (ay0 (* 72 (+ margin footer gap))) (ay1 (* 72 (- H margin header gap)))
           (cx (/ (+ bx0 bx1) 2.0)) (cy (/ (+ by0 by1) 2.0))
           (px (/ (+ ax0 ax1) 2.0)) (py (/ (+ ay0 ay1) 2.0))
           (T (lambda (p) (list (+ px (* r (- (car p) cx))) (+ py (* r (- (cadr p) cy))))))
           (area-box (list (list ax0 ay0) (list ax1 ay0) (list ax1 ay1) (list ax0 ay1)))
           (joined (concat (find-connections s)))
           (content
            (string-append
             "q\n" (pdf-clip area-box)
             (draw-venue areas strokes vlabels T r)
             (apply string-append (map (lambda (sh) (draw-module sh T r)) shapes))
             (draw-open-plates s joined T)
             (draw-pinches (layout-pinches s) units T)
             "Q\n"
             (draw-header-footer (data-block s date (cdr sc)) units r W H
                                 (and (pair? (layout-pinches s))
                                      (length-text (layout-aisle s) units))))))
      (pdf-write path (list (list (* 72 W) (* 72 H) content)))
      (list (cdr sc) landscape))))

(define (draw-venue areas strokes labels T r)
  (string-append
   (apply string-append
          (map (lambda (a)
                 (let ((pts (map T (cadr a))))
                   (if (caddr a)
                       (string-append "q\n" (pdf-fill pts #:colour 0.88) (pdf-clip pts)
                                      (hatch pts) "Q\n")
                       (pdf-fill pts #:colour 0.965))))
               areas))
   (apply string-append
          (map (lambda (k)
                 (case (car k)
                   ((edge) (pdf-stroke (map T (cadr k)) #:width 1.0 #:colour 0.3))
                   ;; The edge of the space, not a wall: long dashes.
                   ((boundary) (pdf-stroke (map T (cadr k)) #:width 0.8 #:colour 0.4 #:dash '(6 3)))
                   (else (pdf-stroke (map T (cadr k)) #:width 0.4 #:colour 0.6 #:dash '(3 2)))))
               strokes))
   (apply string-append
          (map (lambda (l)
                 (let* ((p (T (args l 'pos)))
                        (size (max 4.0 (* r (value l 'size default-label-size))))
                        (deg (value l 'angle 0.0))
                        (a (* deg (/ 3.141592653589793 180.0))))
                   ;; Centred: down a third of its height, across the text.
                   (pdf-text (+ (car p) (* 0.35 size (sin a))) (- (cadr p) (* 0.35 size (cos a)))
                             size (value l 'text)
                             #:align 'centre #:angle deg
                             #:colour (let ((c (value l 'colour #f))) (if c (rgb-of c) 0.35)))))
               labels))))

;; Diagonal lines across a polygon's box; clipped by the caller.
(define (hatch pts)
  (let* ((x0 (smallest (map car pts))) (x1 (largest (map car pts)))
         (y0 (smallest (map cadr pts))) (y1 (largest (map cadr pts)))
         (h (- y1 y0)))
    (let loop ((k (- x0 h)) (out ""))
      (if (> k x1)
          out
          (loop (+ k 4.0)
                (string-append out (pdf-stroke (list (list k y0) (list (+ k h) y1))
                                               #:width 0.3 #:colour 0.45)))))))

;; A structure's shape: a fill in its colour, lightened as the window shows
;; it a little see-through, or a fine line in its colour or grey.
;; A width, in inches, is drawn to the sheet's scale, r points to the inch.
(define (draw-structure st T r)
  (let ((pts (map T (car st))) (style (cadr st)))
    (if (and style (cadr style))
        (pdf-fill pts #:colour (map (lambda (c) (+ (* 0.7 c) 0.3)) (rgb-of (car style))))
        (pdf-stroke pts #:width (max 0.25 (* r (or (and style (pair? (cddr style)) (caddr style)) 0.0)))
                    #:colour (if style (rgb-of (car style)) 0.45)))))

;; "#rrggbb" as (r g b), each 0 to 1.
(define (rgb-of text)
  (let ((n (or (and (= (string-length text) 7) (string->number (substring text 1 7) 16)) 0)))
    (map (lambda (shift) (/ (bitwise-and (arithmetic-shift n (- shift)) 255) 255.0)) '(16 8 0))))

(define (draw-module sh T r)
  (let* ((m (cadr sh))
         (outlines (map (lambda (o) (map T o)) (caddr sh)))
         (tracks (map (lambda (t) (map T t)) (cadddr sh)))
         (centre (T (list-ref sh 4)))
         (long (* r (list-ref sh 5))) (short (* r (list-ref sh 6)))
         (angle (list-ref sh 7))
         (piece (pair? (car sh)))
         (name (if piece (cdar sh) (car sh)))
         (owner (let ((o (and (not piece) (value m 'owner #f))) (mss (and (not piece) (value m 'mss #f))))
                  (string-intersperse
                   (append (if o (list o) '())
                           (case mss ((cascade) '("MSS signal")) ((crossover) '("MSS detection")) (else '()))
                           (if (and (not piece) (eq? (value m 'needs-power #f) #t)) '("Needs power") '()))
                   " · ")))
         ;; As large as fits along the module, up to 6 points.
         (fit (lambda (text lines bold)
                (min 6.0
                     (/ (* 0.8 short) (* 1.2 lines))
                     (/ (* 0.9 long) (max 1.0 (text-width text 1.0 bold))))))
         (two (and (not (string=? owner "")) (min (fit name 2 #t) (fit owner 2 #f))))
         (one (fit name 1 (not piece))))
    (string-append
     (apply string-append (map (lambda (o) (pdf-fill-stroke o #:fill 1 #:colour 0.35 #:width 0.5)) outlines))
     (apply string-append (map (lambda (st) (draw-structure st T r)) (list-ref sh 8)))
     (apply string-append (map (lambda (t) (pdf-stroke t #:width 0.4 #:colour 0)) tracks))
     ;; Labels too small to read are left out.
     (apply string-append
            (map (lambda (l)
                   (let* ((size (* r (cadr l)))
                          (a (* (cadddr l) (/ 3.141592653589793 180.0)))
                          (p (T (car l)))
                          ;; Centred: down a third of its height, across the text.
                          (q (list (+ (car p) (* 0.35 size (sin a))) (- (cadr p) (* 0.35 size (cos a))))))
                     (if (< size 2.0)
                         ""
                         (pdf-text (car q) (cadr q) size (caddr l) #:align 'centre #:angle (cadddr l)
                                   #:colour (let ((c (list-ref l 4))) (if c (rgb-of c) 0.35))))))
                 (list-ref sh 9)))
     (cond ((and two (>= two 3.0))
            (let* ((a (* angle (/ 3.141592653589793 180.0)))
                   (nx (- (sin a))) (ny (cos a))  ; across the text, upwards
                   (at (lambda (k) (list (+ (car centre) (* k nx)) (+ (cadr centre) (* k ny))))))
              (string-append
               (let ((p (at (* 0.25 two)))) (pdf-text (car p) (cadr p) two name #:bold #t #:align 'centre #:angle angle))
               (let ((p (at (* -0.95 two)))) (pdf-text (car p) (cadr p) two owner #:align 'centre #:angle angle #:colour 0.3)))))
           ((>= one 2.0)
            (let* ((a (* angle (/ 3.141592653589793 180.0)))
                   (p (list (+ (car centre) (* 0.35 one (sin a))) (- (cadr centre) (* 0.35 one (cos a))))))
              (pdf-text (car p) (cadr p) one name #:bold (not piece) #:align 'centre #:angle angle
                        #:colour (if piece 0.35 0))))
           (else "")))))

;; Track ends at endplates joined to nothing, ringed, for they need a module or
;; an end of track at the show.
(define (draw-open-plates s joined T)
  (apply string-append
         (map (lambda (pl)
                (if (member (list (car pl) (cadr pl)) joined)
                    ""
                    (apply string-append
                           (map (lambda (q) (pdf-stroke (pdf-circle (T q) 1.3) #:width 0.4
                                                        #:colour '(0.75 0.2 0.1) #:closed #t))
                                (list-ref pl 4)))))
              (layout-plates s))))

;; Each aisle narrower than the layout asks for, measured across at its
;; narrowest, as the window shows it.
(define pinch-colour '(0.8 0.42 0.05))

(define (draw-pinches pinches units T)
  (apply string-append
         (map (lambda (p)
                (let* ((a (T (cadr p))) (b (T (caddr p)))
                       (len (dist a b)))
                  (if (< len 2.0)
                      ""
                      (let* ((ux (/ (- (car b) (car a)) len)) (uy (/ (- (cadr b) (cadr a)) len))
                             (h (min 3.0 (/ len 3.0)))
                             (head (lambda (q d)
                                     (pdf-fill (list q
                                                     (list (+ (car q) (* d h ux) (* -0.4 h uy))
                                                           (+ (cadr q) (* d h uy) (* 0.4 h ux)))
                                                     (list (+ (car q) (* d h ux) (* 0.4 h uy))
                                                           (+ (cadr q) (* d h uy) (* -0.4 h ux))))
                                               #:colour pinch-colour)))
                             (text (length-text (car p) units))
                             (size 5.0)
                             (tw (text-width text size #t))
                             (mx (/ (+ (car a) (car b)) 2.0)) (my (/ (+ (cadr a) (cadr b)) 2.0)))
                        (string-append
                         (pdf-stroke (list a b) #:width 0.5 #:colour pinch-colour)
                         (head a 1.0) (head b -1.0)
                         (pdf-fill (list (list (- mx (/ tw 2.0) 1.0) (- my 3.0))
                                         (list (+ mx (/ tw 2.0) 1.0) (- my 3.0))
                                         (list (+ mx (/ tw 2.0) 1.0) (+ my 3.5))
                                         (list (- mx (/ tw 2.0) 1.0) (+ my 3.5)))
                                   #:colour 1)
                         (pdf-text mx (- my 1.7) size text #:bold #t #:align 'centre
                                   #:colour pinch-colour))))))
              pinches)))

;; The name and venue along the top; along the bottom a scale bar, then who
;; drew it, the date, the scale and the module count, then a key.
(define (draw-header-footer block units r W H aisle)
  (let* ((rows (cdr block))
         (row (lambda (k) (let ((f (assoc k rows))) (if f (cadr f) ""))))
         (x0 (* 72 margin)) (x1 (* 72 (- W margin)))
         (top (* 72 (- H margin)))
         (base (* 72 margin))
         (venue (row "Venue"))
         (title-size 13.0)
         (venue-w (if (string=? venue "") 0.0 (+ 12 (text-width venue 9.0))))
         (bar (scale-bar units r x0 (+ base 4)))
         (text-x (+ x0 (car bar) 14))
         (facts (string-intersperse
                 (keep (lambda (t) (not (string=? t "")))
                       (list (let ((d (row "Drawn by"))) (if (string=? d "") "" (string-append "Drawn by " d)))
                             (row "Date") (row "Scale")
                             ;; "17 from 6 owners" reads "17 modules from 6 owners".
                             (let* ((m (row "Modules"))
                                    (n (car (string-split (string-append m " ") " "))))
                               (string-append n (if (string=? n "1") " module" " modules")
                                              (substring m (string-length n))))
                             "open track ends ringed"
                             (if aisle (string-append "aisles under " aisle " measured") "")))
                 "  ·  ")))
    (string-append
     (pdf-text x0 (- top 10) title-size
               (fit-text (car block) title-size (- x1 x0 venue-w) #t) #:bold #t)
     (if (string=? venue "") "" (pdf-text x1 (- top 10) 9.0 venue #:align 'right #:colour 0.3))
     (pdf-stroke (list (list x0 (- top (* 72 header))) (list x1 (- top (* 72 header))))
                 #:width 0.5 #:colour 0.5)
     (pdf-stroke (list (list x0 (+ base (* 72 footer))) (list x1 (+ base (* 72 footer))))
                 #:width 0.5 #:colour 0.5)
     (cdr bar)
     (pdf-text text-x (+ base 4) 8.0 (fit-text facts 8.0 (- x1 text-x)) #:colour 0.2))))

;; A bar of a round length, in four parts, its lower left at (x y). Answers its
;; width with its labels, in points, and its drawing.
(define (scale-bar units r x y)
  (let* ((unit (if (eq? units 'metres) (/ 1.0 0.0254) 12.0))   ; layout inches
         (name (if (eq? units 'metres) "m" "ft"))
         (most (* 72 1.6))                                     ; points
         (len (let loop ((l '(500 200 100 50 25 20 10 5 2 1)))
                (cond ((null? l) 1)
                      ((<= (* (car l) unit r) most) (car l))
                      (else (loop (cdr l))))))
         (w (* len unit r)) (h 3.0)
         (label (sprintf "~a ~a" len name)))
    (cons (+ w 4 (text-width label 7.0))
          (string-append
           (apply string-append
                  (map (lambda (i)
                         (let ((a (+ x (* i (/ w 4)))) (b (+ x (* (+ i 1) (/ w 4)))))
                           (pdf-fill-stroke (list (list a y) (list b y) (list b (+ y h)) (list a (+ y h)))
                                            #:fill (if (even? i) 0 1) #:colour 0 #:width 0.4)))
                       '(0 1 2 3)))
           (pdf-text (+ x w 4) y 7.0 label)))))

;; Text shortened with an ellipsis to fit a width.
(define (fit-text text size width #!optional bold)
  (if (<= (text-width text size bold) width)
      text
      (let loop ((n (- (string-length text) 1)))
        (let ((t (string-append (substring text 0 (max 0 n)) "…")))
          (if (or (<= n 0) (<= (text-width t size bold) width)) t (loop (- n 1)))))))

) ; module
