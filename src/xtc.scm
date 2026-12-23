;;; xtc.scm - import of XTrackCAD .xtc and .xti files. Pure Scheme, no UI.
;;;
;;; Every record is decoded into native items, and each item also keeps its
;;; exact source lines in an (xtc-source ...) entry. Export can then write an
;;; unedited item back unchanged, so a field need only be decoded once Railjoiner
;;; has a use for it. Anything that edits an item must remove that entry.
;;;
;;; XTrackCAD is GPL; nothing here is derived from its code. The file layouts
;;; were learned by reading its writers. See docs/xtrkcad-format.md.

(module rj-xtc
  (import-xtc
   ;; For reading XTrackCAD's parameter files (src/library.scm).
   read-xtc-lines tokens num decode-segments title-fields paths
   ;; For writing records of an older version (src/xtc-out.scm).
   raw-fields with-fields header-version modern-lines old-lines)

(import scheme
        (chicken base) (chicken condition) (chicken format) (chicken io) (chicken pathname)
        (chicken sort) (chicken string)
        rj-sexp rj-node rj-geometry rj-model rj-cornu rj-elevation)

(define (nth l i) (list-ref l i))

;;; --- text -----------------------------------------------------------------

(define (valid-utf8? s)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (cond
       ((>= i n) #t)
       ((char<? (string-ref s i) #\delete) (loop (+ i 1)))
       (else
          (let* ((c (char->integer (string-ref s i)))
                 (extra (cond ((< c #x80) 0)
                              ((and (>= c #xc2) (< c #xe0)) 1)
                              ((and (>= c #xe0) (< c #xf0)) 2)
                              ((and (>= c #xf0) (< c #xf5)) 3)
                              (else -1))))
            (and (>= extra 0)
                 (<= (+ i extra) (- n 1))
                 (let check ((k 1))
                   (or (> k extra)
                       (let ((d (char->integer (string-ref s (+ i k)))))
                         (and (>= d #x80) (< d #xc0) (check (+ k 1))))))
                 (loop (+ i extra 1)))))))))

;; Chicken strings hold bytes, so writing a char below 256 writes that byte.
(define (latin1->utf8 s)
  (let ((out (open-output-string)))
    (let loop ((i 0))
      (when (< i (string-length s))
        (let ((c (char->integer (string-ref s i))))
          (if (< c #x80)
              (write-char (integer->char c) out)
              (begin
                (write-char (integer->char (+ #xc0 (quotient c 64))) out)
                (write-char (integer->char (+ #x80 (modulo c 64))) out))))
        (loop (+ i 1))))
    (get-output-string out)))

(define (strip-cr s)
  (let ((n (string-length s)))
    (if (and (> n 0) (char=? (string-ref s (- n 1)) #\return))
        (substring s 0 (- n 1))
        s)))

;; Splits a record into fields. A quoted field keeps its spaces; a doubled
;; quote inside it stands for one quote.
(define (tokens line)
  (let ((n (string-length line)))
    (let loop ((i 0) (out '()))
      (cond
       ((>= i n) (reverse out))
       ((char-whitespace? (string-ref line i)) (loop (+ i 1) out))
       ((char=? (string-ref line i) #\")
        (let ((buf (open-output-string)))
          (let scan ((j (+ i 1)))
            (cond
             ((>= j n) (loop j (cons (get-output-string buf) out)))
             ((char=? (string-ref line j) #\")
              (if (and (< (+ j 1) n) (char=? (string-ref line (+ j 1)) #\"))
                  (begin (write-char #\" buf) (scan (+ j 2)))
                  (loop (+ j 1) (cons (get-output-string buf) out))))
             (else (write-char (string-ref line j) buf) (scan (+ j 1)))))))
       (else
        (let scan ((j i))
          (if (and (< j n) (not (char-whitespace? (string-ref line j))))
              (scan (+ j 1))
              (loop j (cons (substring line i j) out)))))))))

;; Note text is further escaped: \n, \t and \\. Quotes are doubled, as above.
(define (unescape s)
  (let ((buf (open-output-string)) (n (string-length s)))
    (let loop ((i 0))
      (when (< i n)
        (let ((c (string-ref s i)))
          (if (and (char=? c #\\) (< (+ i 1) n))
              (let ((e (string-ref s (+ i 1))))
                (write-char (case e
                              ((#\n) #\newline) ((#\t) #\tab) (else e))
                            buf)
                (loop (+ i 2)))
              (begin (write-char c buf) (loop (+ i 1)))))))
    (get-output-string buf)))

(define (num f i)
  (let ((v (and (< i (length f)) (decimal->number (nth f i)))))
    (unless v
      (rj-error "expected a number in field ~a of: ~a" i
                (string-intersperse f " ")))
    (exact->inexact v)))

(define (int f i)
  (let ((v (and (< i (length f)) (string->number (nth f i)))))
    (unless (exact-integer? v)
      (rj-error "expected an integer in field ~a of: ~a" i
                (string-intersperse f " ")))
    v))

;;; --- records --------------------------------------------------------------

(define body-closers
  '(("STRAIGHT" . "END$SEGS") ("CURVE" . "END$SEGS") ("CORNU" . "END$SEGS")
    ("TURNOUT" . "END$SEGS") ("STRUCTURE" . "END$SEGS") ("DRAW" . "END$SEGS") ("TURNTABLE" . "END$SEGS")
    ("BEZIER" . "END$SEGS") ("BZRLIN" . "END$SEGS") ("JOINT" . "END$SEGS") ("SIGNAL" . "END$SIGNAL")))

(define (first-token line)
  (let ((f (tokens line))) (if (pair? f) (car f) "")))

(define (indented? line)
  (and (> (string-length line) 0)
       (char-whitespace? (string-ref line 0))))

;; Returns (header-lines objects others places), where an object is a list of
;; lines, others are unrecognized top-level records, kept whole, and places
;; says how many objects come before each of the others.
(define (split-records lines)
  (define naked-notes (< (lines-version lines) 12))
  (let loop ((l lines) (header '()) (objects '()) (others '()))
    (if (null? l)
        (list (reverse header) (reverse objects)
              (reverse (map cdr others)) (reverse (map car others)))
        (let* ((line (car l)) (tag (first-token line))
               (closer (assoc tag body-closers)))
          (cond
           (closer
            (let body ((b (cdr l)) (acc (list line)))
              (cond
               ((null? b) (rj-error "record has no ~a: ~a" (cdr closer) line))
               ;; Files before XTrackCAD 5 close records with a bare END.
               ((or (string=? (first-token (car b)) (cdr closer))
                    (and (string=? (first-token (car b)) "END")
                         (string=? (cdr closer) "END$SEGS") (indented? (car b))))
                (loop (cdr b) header
                      (cons (reverse (cons (car b) acc)) objects) others))
               (else (body (cdr b) (cons (car b) acc))))))
           ;; Before XTrackCAD 5 a table edge was a record of one line.
           ;; Before version 12 a note's text follows on lines of its own, up
           ;; to a line that is only END.
           ((and naked-notes (string=? tag "NOTE"))
            (let body ((b (cdr l)) (acc (list line)))
              (cond ((null? b) (loop b header objects (cons (cons (length objects) (reverse acc)) others)))
                    ((equal? (tokens (car b)) '("END"))
                     (loop (cdr b) header objects
                           (cons (cons (length objects) (reverse (cons (car b) acc))) others)))
                    (else (body (cdr b) (cons (car b) acc))))))
           ;; So does a car's, when its options say it has notes; its end
           ;; lines follow.
           ((and naked-notes (string=? tag "CAR") (car-has-notes? line))
            (let body ((b (cdr l)) (acc (list line)))
              (cond ((null? b) (loop b header objects (cons (cons (length objects) (reverse acc)) others)))
                    ((equal? (tokens (car b)) '("END"))
                     (let tail ((b (cdr b)) (acc (cons (car b) acc)))
                       (if (and (pair? b) (indented? (car b)))
                           (tail (cdr b) (cons (car b) acc))
                           (loop b header objects (cons (cons (length objects) (reverse acc)) others)))))
                    (else (body (cdr b) (cons (car b) acc))))))
           ((and (member tag '("TABLEEDGE" "TEXT")) (not (and (pair? (cdr l)) (indented? (cadr l)))))
            (loop (cdr l) header (cons (list line) objects) others))
           ((or (string=? line "")
                (member tag '("VERSION" "TITLE1" "TITLE2" "MAPSCALE"
                              "ROOMSIZE" "SCALE" "LAYERS" "END$TRACKS"))
                (and (> (string-length line) 0)
                     (char=? (string-ref line 0) #\#)))
            (loop (cdr l) (cons line header) objects others))
           (else
            (let tail ((b (cdr l)) (acc (list line)))
              (if (and (pair? b) (indented? (car b)))
                  (tail (cdr b) (cons (car b) acc))
                  (loop b header objects (cons (cons (length objects) (reverse acc)) others))))))))))

;; Bit 8 of a car's options, the field after its title, says it has notes.
(define (car-has-notes? line)
  (let* ((f (tokens line))
         (o (and (> (length f) 4) (string->number (list-ref f 4)))))
    (and (integer? o) (odd? (quotient o 256)))))

;; The VERSION a file's lines give, before its header is picked out.
(define (lines-version lines)
  (let loop ((l lines) (n 0))
    (cond ((or (null? l) (> n 40)) 12)
          ((equal? (first-token (car l)) "VERSION")
           (let ((f (tokens (car l))))
             (or (and (pair? (cdr f)) (string->number (cadr f))) 12)))
          (else (loop (cdr l) (+ n 1))))))

;; A record's fields as written, quotes and all, so that some can be replaced
;; and the line put back together unchanged otherwise.
(define (raw-fields line)
  (let ((n (string-length line)))
    (let loop ((i 0) (out '()))
      (cond
       ((>= i n) (reverse out))
       ((char-whitespace? (string-ref line i)) (loop (+ i 1) out))
       (else
        (let scan ((j i) (in-quote #f))
          (cond
           ((>= j n) (loop j (cons (substring line i j) out)))
           ((char=? (string-ref line j) #\")
            (if (and in-quote (< (+ j 1) n) (char=? (string-ref line (+ j 1)) #\"))
                (scan (+ j 2) #t)
                (scan (+ j 1) (not in-quote))))
           ((and (not in-quote) (char-whitespace? (string-ref line j)))
            (loop j (cons (substring line i j) out)))
           (else (scan (+ j 1) in-quote)))))))))

;; fields with those at the given indexes replaced: changes is ((index . text) ...).
(define (with-fields fields changes)
  (let loop ((l fields) (i 0) (out '()))
    (if (null? l)
        (reverse out)
        (loop (cdr l) (+ i 1)
              (cons (let ((c (assv i changes))) (if c (cdr c) (car l))) out)))))

;;; --- older versions -------------------------------------------------------
;;;
;;; Records of older files lack fields that version 12 has. They are read, and
;;; written into any file but their own, through their version 12 form.

;; The VERSION of the file being read.
(define file-version (make-parameter 12))

(define (joined fields) (string-intersperse fields " "))
(define (fields-with f i new)           ; new put in before the ith
  (if (or (= i 0) (null? f)) (cons new f) (cons (car f) (fields-with (cdr f) (- i 1) new))))
(define (fields-without f i)
  (cond ((null? f) '()) ((= i 0) (cdr f)) (else (cons (car f) (fields-without (cdr f) (- i 1))))))

;; Where version 12 has a field that this one lacks, in the order they are put
;; in: elevations before version 9, a drawing's line type, a label's angle, and
;; before 6 a structure's options.
(define (missing-fields tag version)
  (if (>= version 9)
      '()
      (case (string->symbol tag)
        ((TURNOUT CURVE TURNTABLE) '(10))
        ((STRUCTURE) (if (< version 6) '(3 10) '(10)))
        ((DRAW) '(3 8))
        ((TABLEEDGE) '(8 11))
        ((TEXT) '(8))
        ((JOINT) '(17))
        (else '()))))

(define (modern-fields f version)
  (foldl (lambda (f i) (fields-with f i "0")) f (missing-fields (car f) version)))

;; An end line, T or E, as version 12's T4 or E4. After the angle the old ones
;; may have an option word, its label's offset and, where the end has a height
;; or a station's name, that; before version 7 the height came second.
(define (modern-end line version)
  (let* ((f (raw-fields line)) (tag (if (pair? f) (car f) "")))
    (if (not (member tag '("T" "E")))
        line
        (let* ((n (if (string=? tag "T") 5 4))
               (rest (if (> (length f) n) (list-tail f n) '()))
               (at (lambda (i other) (if (< i (length rest)) (list-ref rest i) other)))
               (option (or (string->number (at 0 "0")) 0))
               (option (if (exact-integer? option) option 0))
               (kind (modulo option 8))
               (early (< version 7))
               (height (if (memv kind '(1 5)) (at (if early 1 3) "0.0") "0.0")))
          (string-append
           "\t" tag "4 " (joined (take-n (cdr f) (- n 1))) " " (number->string option) " "
           (at (if early 2 1) "0.0") " " (at (if early 3 2) "0.0") " " height " "
           (if (= kind 1) height "0.0") " "
           (if (odd? (quotient option 8)) "1" "0") " " (number->string kind) " "
           (number->string (quotient option 256)) " 0.000000 ")))))

;; A whole record in its version 12 form.
(define (modern-lines lines version)
  (if (>= version 12)
      lines
      (let* ((f (raw-fields (car lines))) (closer (assoc (car f) body-closers)))
        (cons (if (>= version 9) (car lines) (joined (modern-fields f version)))
              (map (lambda (l)
                     (if (and closer (equal? (tokens l) '("END")))
                         (string-append "\t" (cdr closer))
                         (modern-end l version)))
                   (cdr lines))))))

;; A record in version 12's form as an older file has it. Only its header
;; differs, as XTrackCAD reads the newer lines beneath in any file.
(define (old-lines lines version)
  (if (or (>= version 9) (null? lines))
      lines
      (let ((f (raw-fields (car lines))))
        (cons (joined (foldl fields-without f (reverse (missing-fields (car f) version))))
              (cdr lines)))))

(define (take-n l n) (if (or (= n 0) (null? l)) '() (cons (car l) (take-n (cdr l) (- n 1)))))

;;; --- segments -------------------------------------------------------------

;; Decodes body lines to native geometry, skipping the cached sub-segments that
;; approximate a Bezier. Unknown tags are collected for the report.
(define (decode-segments body unknown!)
  (decode-shapes body unknown!))

;; A drawn shape with its colour and width from its line, the fields f, as
;; last (colour "#rrggbb") and (width w) entries: a colour for fills always,
;; so that black is known for black, and for lines and the rest only when not
;; black; a width in inches when it has one. Track keeps neither.
(define (drawn f shape)
  (let ((c (and (> (length f) 1) (string->number (nth f 1))))
        (w (and (> (length f) 2) (not (eq? (car shape) 'text)) (line-width (nth f 2)))))
    (append shape
            (if (and (integer? c) (>= c 0) (or (> c 0) (memq (car shape) '(filled-polygon disc))))
                (list (list 'colour (colour-text c)))
                '())
            (if (and w (> w 0.0)) (list (list 'width w)) '()))))

;; A width with no decimal point is in dots, as the oldest files have it: 96
;; to the inch, as most screens then were.
(define (line-width text)
  (let ((v (decimal->number text)))
    (and v (if (substring-index "." text) (exact->inexact v) (/ v 96.0)))))

(define (colour-text c)
  (let ((h (number->string (inexact->exact c) 16)))
    (string-append "#" (make-string (max 0 (- 6 (string-length h))) #\0) h)))

(define (line-kind tag)
  (case (string-ref tag 0) ((#\Q) 'table-edge) ((#\B) 'benchwork) ((#\M) 'dimension) (else 'line)))

(define (decode-shapes body unknown!)
  (let loop ((l body) (out '()) (skip #f))
    (if (null? l)
        (reverse out)
        (let* ((f (tokens (car l)))
               (tag (if (pair? f) (car f) "")))
          (cond
           ((string=? tag "SUBSEGS") (loop (cdr l) out #t))
           ((string=? tag "SUBSEND") (loop (cdr l) out #f))
           (skip (loop (cdr l) out skip))
           ((string=? tag "S")
            (loop (cdr l)
                  (cons (list 'track-line (num f 3) (num f 4) (num f 5) (num f 6))
                        out)
                  #f))
           ((string=? tag "C")
            (loop (cdr l)
                  (cons (list 'track-arc (num f 3) (num f 4) (num f 5)
                              (num f 6) (num f 7))
                        out)
                  #f))
           ((member tag '("W3" "H3"))
            (loop (cdr l)
                  (cons (let ((at (map (lambda (i) (num f i)) '(3 4 5 6 7 8 9 10))))
                          (if (string=? tag "W3")
                              (cons 'track-bezier at)
                              (drawn f (cons 'bezier at))))
                        out)
                  #f))
           ((member tag '("Q3" "L3" "B3" "M3"))
            (loop (cdr l)
                  (cons (drawn f (list (line-kind tag) (num f 3) (num f 4) (num f 6) (num f 7)))
                        out)
                  #f))
           ;; Older forms, without z, as parameter files still have them.
           ((member tag '("L" "Q" "B" "M"))
            (loop (cdr l)
                  (cons (drawn f (list (line-kind tag) (num f 3) (num f 4) (num f 5) (num f 6))) out)
                  #f))
           ((string=? tag "A")
            (loop (cdr l)
                  (cons (drawn f (list 'arc (num f 3) (num f 4) (num f 5) (num f 6) (num f 7))) out)
                  #f))
           ((string=? tag "G")
            (loop (cdr l)
                  (cons (drawn f (list 'disc (num f 3) (num f 4) (num f 5))) out)
                  #f))
           ((string=? tag "A3")
            (loop (cdr l)
                  (cons (drawn f (list 'arc (num f 3) (num f 4) (num f 5)
                                       (num f 7) (num f 8)))
                        out)
                  #f))
           ((string=? tag "G3")
            (loop (cdr l)
                  (cons (drawn f (list 'disc (num f 3) (num f 4) (num f 5))) out)
                  #f))
           ((member tag '("Y4" "F4" "Y3" "F3" "Y" "F"))
            (let* ((n (int f 3))
                   (pts (let take ((i 0) (r (cdr l)) (acc '()))
                          (if (= i n)
                              (reverse acc)
                              (begin
                                (when (null? r)
                                  (rj-error "polygon is missing points"))
                                (let ((g (tokens (car r))))
                                  (take (+ i 1) (cdr r)
                                        (cons (list (num g 0) (num g 1))
                                              acc)))))))
                   (rest (let drop ((i n) (r (cdr l)))
                           (if (= i 0) r (drop (- i 1) (cdr r))))))
              (loop rest
                    (cond ((not (member tag '("Y4" "Y3" "Y")))
                           (cons (drawn f (cons 'filled-polygon pts)) out))
                          ;; Type 2 is a line of several pieces, not closed.
                          ((and (string=? tag "Y4") (> (length f) 4) (string=? (nth f 4) "2")
                                (pair? pts))
                           (let pieces ((l pts) (out out))
                             (if (null? (cdr l))
                                 out
                                 (pieces (cdr l) (cons (drawn f (cons 'line (append (car l) (cadr l)))) out)))))
                          (else (cons (drawn f (cons 'polygon pts)) out)))
                    #f)))
           ((string=? tag "Z")
            (loop (cdr l)
                  (cons (drawn f (list 'text (num f 2) (num f 3) (num f 4) (num f 6)
                                       (unescape (if (> (length f) 7) (nth f 7) ""))))
                        out)
                  #f))
           ((member tag '("" "T4" "E4" "T" "E" "D" "P" "X" "U" "ASPECT"
                          "END$SEGS" "END$SIGNAL" "END"))
            (loop (cdr l) out #f))
           (else
            (unknown! tag)
            (loop (cdr l) out #f)))))))

;;; --- objects --------------------------------------------------------------

(define (end-entry line0)
  (let* ((line (if (member (first-token line0) '("T" "E")) (modern-end line0 (file-version)) line0))
         (f (tokens line))
         (tag (if (pair? f) (car f) "")))
    (and (member tag '("T4" "E4"))
         (let* ((linked (string=? tag "T4"))
                (o (if linked 2 1))
                ;; From the end: the track's own elevation (not the end's),
                ;; the gap type, the end's height type (1 when set), its
                ;; visibility, then its height. Others XTrackCAD works out.
                (set (and (>= (length f) 9)
                          (equal? (nth f (- (length f) 3)) "1")))
                (z (and set (let ((h (decimal->number (nth f (- (length f) 5)))))
                              (and h (exact->inexact h))))))
           (append
            (list 'end
                  (list 'pos (num f o) (num f (+ o 1)))
                  (list 'angle (num f (+ o 2))))
            (if linked (list (list 'to (int f 1))) '())
            (if z (list (list 'elevation z 'set)) '()))))))

(define (end-entries body)
  (let loop ((l body) (out '()))
    (if (null? l)
        (reverse out)
        (let ((e (end-entry (car l))))
          (loop (cdr l) (if e (cons e out) out))))))

(define (paths body)
  (let loop ((l body) (out '()))
    (if (null? l)
        (reverse out)
        (let ((f (tokens (car l))))
          (loop (cdr l)
                (if (and (pair? f) (string=? (car f) "P"))
                    (cons (append (list 'path (nth f 1))
                                  (map string->number (cddr f)))
                          out)
                    out))))))

;; A title is "manufacturer<tab>description<tab>part number".
(define (title-fields t) (string-split t "\t" #t))

(define (aspects body)
  (let loop ((l body) (out '()))
    (if (null? l)
        (reverse out)
        (let ((f (tokens (car l))))
          (loop (cdr l)
                (if (and (pair? f) (string=? (car f) "ASPECT"))
                    (cons (cons 'aspect (cdr f)) out)
                    out))))))

(define (source lines) (cons 'xtc-source lines))

(define (geometry-entry segs)
  (if (null? segs) '() (list (cons 'geometry segs))))


;;; --- heights ----------------------------------------------------------------
;;;
;;; XTrackCAD keeps a height only at the ends where one was set, and works the
;;; rest out from those as it loads. They are worked out here the same way, an
;;; even grade between heights set, so that every end has its `elevation`; the
;;; ends where it was set say so, `(elevation 2.5 set)`.

(define (fill-heights items)
  (let* ((track (keep (lambda (x) (and (pair? x) (list? x) (pair? (entries x 'end))
                                       (memq (car x) '(straight curve cornu bezier turnout turntable))))
                      items))
         (set? (lambda (e) (and (entry e 'elevation) (memq 'set (args e 'elevation)) #t))))
    (if (not (any-of (lambda (x) (any-of set? (entries x 'end))) track))
        items
        (let* ((by-id (map (lambda (x) (cons (value x 'id) x)) track))
               (keys '())                 ; (((id . k) . node) ...)
               (key-of (lambda (id k) (let ((f (assoc (cons id k) keys))) (and f (cdr f)))))
               (count 0))
          ;; Ends joined by `to` are one node.
          (for-each
           (lambda (x)
             (let loop ((es (entries x 'end)) (k 0))
               (unless (null? es)
                 (let* ((id (value x 'id))
                        (to (value (car es) 'to #f))
                        (other (and to (assv to by-id)))
                        (back (and other
                                   (let find ((l (entries (cdr other) 'end)) (j 0))
                                     (cond ((null? l) #f)
                                           ((and (eqv? (value (car l) 'to #f) id)
                                                 (< (dist (args (car l) 'pos) (args (car es) 'pos)) 0.01))
                                            j)
                                           (else (find (cdr l) (+ j 1)))))))
                        (shared (and back (key-of to back))))
                   (set! keys (cons (cons (cons id k)
                                          (or shared (begin (set! count (+ count 1)) count)))
                                    keys))
                   (loop (cdr es) (+ k 1))))))
           track)
          (let* ((edges '()) (angles '()) (n-edges 0)
                 (add-edge! (lambda (a b len angle-a angle-b)
                              (set! edges (cons (list a b len) edges))
                              (set! angles (cons (list n-edges angle-a angle-b) angles))
                              (set! n-edges (+ n-edges 1)))))
            (for-each
             (lambda (x)
               (let* ((id (value x 'id)) (es (entries x 'end)))
                 (if (= (length es) 2)
                     (add-edge! (key-of id 0) (key-of id 1) (track-length-of x)
                                (value (car es) 'angle #f) (value (cadr es) 'angle #f))
                     ;; A turnout's ends meet at a node in its middle.
                     (let* ((ps (map (lambda (e) (args e 'pos)) es))
                            (n (exact->inexact (length ps)))
                            (mid (list (/ (apply + (map car ps)) n) (/ (apply + (map cadr ps)) n))))
                       (let loop ((l es) (k 0))
                         (unless (null? l)
                           (add-edge! (key-of id k) (list 'mid id) (dist (args (car l) 'pos) mid)
                                      (value (car l) 'angle #f) #f)
                           (loop (cdr l) (+ k 1))))))))
             track)
            (let* ((edges (reverse edges)) (angles (reverse angles))
                   (nodes (let loop ((l edges) (out '()))
                            (if (null? l)
                                (reverse out)
                                (let* ((a (car (car l))) (b (cadr (car l)))
                                       (out (if (member a out) out (cons a out))))
                                  (loop (cdr l) (if (member b out) out (cons b out)))))))
                   (angle-at (lambda (i v)
                               (let ((e (list-ref edges i)) (g (list-ref angles i)))
                                 (if (equal? (car e) v) (cadr g) (caddr g)))))
                   (pairs
                    (mapcat
                     (lambda (v)
                       (let* ((at (let loop ((l edges) (i 0) (out '()))
                                    (cond ((null? l) (reverse out))
                                          ((or (equal? (car (car l)) v) (equal? (cadr (car l)) v))
                                           (loop (cdr l) (+ i 1) (cons i out)))
                                          (else (loop (cdr l) (+ i 1) out))))))
                         (let loop ((l at) (out '()))
                           (if (null? l)
                               out
                               (loop (cdr l)
                                     (append (mapcat (lambda (j)
                                                       (let ((a (angle-at (car l) v)) (b (angle-at j v)))
                                                         (if (or (and a b (> (angle-gap a b) 150.0))
                                                                 (and (not (and a b)) (= (length at) 2)))
                                                             (list (list v (car l) j))
                                                             '())))
                                                     (cdr l))
                                             out))))))
                     nodes))
                   (fixed (mapcat (lambda (x)
                                    (let loop ((es (entries x 'end)) (k 0) (out '()))
                                      (if (null? es)
                                          out
                                          (loop (cdr es) (+ k 1)
                                                (if (set? (car es))
                                                    (cons (list (key-of (value x 'id) k) (value (car es) 'elevation) #f) out)
                                                    out)))))
                                  track))
                   (heights (car (solve-heights nodes edges pairs fixed '()))))
              (map (lambda (x)
                     (if (memq x track)
                         (let ((k -1) (id (value x 'id)))
                           (map (lambda (e)
                                  (if (and (pair? e) (eq? (car e) 'end))
                                      (begin
                                        (set! k (+ k 1))
                                        (if (set? e)
                                            e
                                            (let* ((h (cdr (assoc (key-of id k) heights)))
                                                   (z (/ (round (* h 1e6)) 1e6)))
                                              (if (= z 0.0)
                                                  e
                                                  (set-entry e 'elevation (exact->inexact z))))))
                                      e))
                                x))
                         x))
                   items)))))))

(define (any-of pred l) (and (pair? l) (or (pred (car l)) (any-of pred (cdr l)))))

(define (angle-gap a b)
  (let ((d (- a b))) (abs (- d (* 360.0 (floor (/ (+ d 180.0) 360.0)))))))

(define (track-length-of item)
  (let ((t (keep (lambda (pl) (eq? (car pl) 't)) (item-polylines item))))
    (if (pair? t)
        (let loop ((l (cddr (car t))) (sum 0.0))
          (if (or (null? l) (null? (cdr l))) sum (loop (cdr l) (+ sum (dist (car l) (cadr l))))))
        0.0)))

;; The easement between two ends, worked out where a file gives no shape for
;; it, as Railjoiner's own exports do not. Empty where there is none.
(define (cornu-shape ends)
  (let* ((spec (lambda (e)
                 (let ((p (args e 'pos)) (c (args e 'center)))
                   (list (car p) (cadr p) (value e 'angle) (value e 'radius 0.0)
                         (if (pair? c) (car c) 0.0) (if (pair? c) (cadr c) 0.0)))))
         (sol (and (= (length ends) 2) (cornu-solve (spec (car ends)) (spec (cadr ends))))))
    (if sol
        (list (cons 'track-polyline
                    (map (lambda (p) (list (car p) (cdr p))) (cornu-polyline sol 48))))
        '())))

;; A JOINT, XTrackCAD's spiral easement, drawn as the Cornu curve between its
;; ends, with each end's curvature that of the curve joined there, if any.
;; Close to XTrackCAD's clothoid, and the record itself goes back unchanged.
(define (shape-joints items)
  (let ((by-id (lambda (id)
                 (let loop ((l items))
                   (cond ((or (not id) (null? l)) #f)
                         ((and (memq (car (car l)) '(curve straight)) (equal? (value (car l) 'id #f) id)) (car l))
                         (else (loop (cdr l))))))))
    (map (lambda (item)
           (let ((src (args item 'xtc-source)))
             (if (and (eq? (car item) 'cornu) (pair? src)
                      (string=? (first-token (car src)) "JOINT")
                      (= (length (entries item 'end)) 2))
                 (let* ((ends (map (lambda (e)
                                     (let ((n (by-id (value e 'to #f))))
                                       (if (and n (eq? (car n) 'curve))
                                           (append e (list (list 'radius (abs (value n 'radius)))
                                                           (cons 'center (args n 'center))))
                                           e)))
                                   (entries item 'end)))
                        (shape (cornu-shape ends))
                        (rest (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'end)))) (cdr item)))
                        (before (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'xtc-source)))) rest)))
                   (cons 'cornu
                         (append before ends
                                 (geometry-entry shape)
                                 (list (entry item 'xtc-source)))))
                 item)))
         items)))

(define (header-version header)
  (let ((v (header-text header "VERSION")))
    (or (and v (let ((f (tokens v))) (and (pair? f) (string->number (car f))))) 12)))

;; A record cut short or garbled is told of by its first line.
(define (decode-object lines unknown!)
  (handle-exceptions e
      (if (rj-error? e)
          (abort e)
          (rj-error "this record is damaged or cut short: ~a" (car lines)))
    (decode-record lines unknown!)))

(define (decode-record lines unknown!)
  (let* ((f (tokens (joined (modern-fields (raw-fields (car lines)) (file-version)))))
         (tag (car f))
         (body (cdr lines))
         (id (int f 1))
         (layer (int f 2))
         (segs (lambda () (decode-segments body unknown!)))
         (ends (end-entries body))
         (common (list (list 'id id) (list 'layer layer)))
         (tail (list (source lines))))
    (cond
     ((string=? tag "STRAIGHT")
      (cons 'straight (append common ends tail)))
     ((string=? tag "CURVE")
      (cons 'curve
            (append common
                    (list (list 'center (num f 8) (num f 9))
                          (list 'radius (num f 11)))
                    (let ((h (num f 12)))
                      (if (= h 0.0) '() (list (list 'helix h))))
                    ends tail)))
     ((string=? tag "CORNU")
      ;; The record's header holds each end's radius and centre.
      (let ((with-radius
             (lambda (e i)
               (append e
                       (let ((r (num f (+ 11 (* i 6)))))
                         (if (= r 0.0)
                             '()
                             (list (list 'radius r)
                                   (list 'center (num f (+ 12 (* i 6)))
                                         (num f (+ 13 (* i 6)))))))))))
        (let ((ends (map with-radius ends '(0 1))) (shapes (segs)))
          (cons 'cornu
                (append common ends
                        (geometry-entry (if (null? shapes) (cornu-shape ends) shapes))
                        tail)))))
     ((string=? tag "BEZIER")
      (cons 'bezier
            (append common
                    (list (cons 'control
                                (map (lambda (i)
                                       (list (num f i) (num f (+ i 1))))
                                     '(8 10 12 14))))
                    ends
                    (geometry-entry
                     (let ((shapes (segs)))
                       (if (null? shapes)
                           (list (cons 'track-bezier (map (lambda (i) (num f i)) '(8 9 10 11 12 13 14 15))))
                           shapes)))
                    tail)))
     ((string=? tag "TURNOUT")
      (cons 'turnout
            (append common
                    (list (cons 'title (title-fields (nth f 12)))
                          (list 'origin (num f 8) (num f 9))
                          (list 'angle (num f 11)))
                    ends
                    (paths body)
                    (geometry-entry (segs))
                    tail)))
     ;; A building or other drawing placed from XTrackCAD's library: a drawing
     ;; that names its part, placed as a turnout is.
     ((string=? tag "STRUCTURE")
      (cons 'drawing
            (append common
                    (list (cons 'title (title-fields (nth f 12)))
                          (list 'scale (nth f 6))
                          (list 'origin (num f 8) (num f 9))
                          (list 'angle (num f 11)))
                    (geometry-entry (segs))
                    tail)))
     ((string=? tag "TURNTABLE")
      (cons 'turntable
            (append common
                    (list (list 'center (num f 8) (num f 9))
                          (list 'radius (num f 11)))
                    ends tail)))
     ((string=? tag "DRAW")
      (cons 'drawing
            (append common
                    (list (list 'origin (num f 6) (num f 7))
                          (list 'angle (num f 9)))
                    (geometry-entry (segs))
                    tail)))
     ;; XTrackCAD's spiral easement. It stores only its parameters and ends;
     ;; shape-joints gives it a shape once its neighbours are known.
     ((string=? tag "JOINT")
      (cons 'cornu (append common ends tail)))
     ;; A label of one line: index, layer, colour, 0, 0, x, y, angle, then the
     ;; text and its size.
     ((string=? tag "TEXT")
      (cons 'drawing
            (append common
                    (list (list 'origin 0.0 0.0) (list 'angle 0.0))
                    (geometry-entry
                     (list (drawn (list "TEXT" (nth f 3))
                                  (list 'text (num f 6) (num f 7) (num f 8) (num f 10) (nth f 9)))))
                    tail)))
     ((string=? tag "TABLEEDGE")
      (cons 'drawing
            (append common
                    (list (list 'origin 0.0 0.0) (list 'angle 0.0))
                    (geometry-entry (list (list 'table-edge (num f 6) (num f 7) (num f 9) (num f 10))))
                    tail)))
     ((string=? tag "BZRLIN")
      (cons 'drawing
            (append common
                    (list (list 'origin 0.0 0.0) (list 'angle 0.0))
                    (geometry-entry
                     (list (cons 'bezier (map (lambda (i) (num f i))
                                              '(8 9 10 11 12 13 14 15)))))
                    tail)))
     ((string=? tag "SIGNAL")
      (cons 'signal
            (append common
                    (list (list 'pos (num f 5) (num f 6))
                          (list 'angle (num f 7))
                          (list 'heads (int f 8))
                          (list 'name (nth f 9)))
                    (aspects body)
                    tail)))
     (else (rj-error "unhandled record ~a" tag)))))

;;; --- plane geometry -------------------------------------------------------

;; The straight pieces of an item that could be part of a benchwork outline.
;; Table edges, benchwork, arcs and curves always count. Plain lines and
;; polygons count only when asked: people draw benchwork with them, but also
;; buildings, roads and scenery. See find-outline.
(define (outline-chords item polygons? lines?)
  (let ((o (args item 'origin)) (a (value item 'angle)))
    (mapcat
     (lambda (g0)
       (let* ((g (shape-body g0))
              (chords
              (case (car g)
                ((table-edge benchwork)
                 (list (list (list (nth g 1) (nth g 2))
                             (list (nth g 3) (nth g 4)))))
                ((line)
                 (if lines?
                     (list (list (list (nth g 1) (nth g 2))
                                 (list (nth g 3) (nth g 4))))
                     '()))
                ((arc)
                 (arc-chords (nth g 1) (nth g 2) (nth g 3) (nth g 4) (nth g 5)))
                ((bezier) (bezier-chords (cdr g)))
                ((polygon)
                 (if polygons?
                     (let ((pts (cdr g)))
                       (map list pts (append (cdr pts) (list (car pts)))))
                     '()))
                (else '()))))
         (map (lambda (c) (list (world o a (car c)) (world o a (cadr c))))
              chords)))
     (args item 'geometry))))

;;; --- faces: sections from outline chords ----------------------------------
;;;
;;; The chords form a planar graph. Each bounded face is a section, and an edge
;;; on two faces is a joint between them.

;; Hand-drawn outlines rarely meet exactly: gaps of 0.1 to 0.3 in are common.
(define snap 0.35)                      ; inches between "the same" point
;; Smaller faces are slivers: the tick marks some sectional track draws across
;; its ends, or lines crossing near a corner. No real section is this small.
(define min-face-area 24.0)             ; square inches
;; Outlines are often left open at the module ends, where the track crosses.
(define bridge-limit 30.0)              ; widest such opening, in inches
;; A line drawn across benchwork, ending near another line but not on it, is
;; taken to meet it: one module's misses its arcs by 0.36 in.
(define end-reach 0.5)                  ; inches

(define (node-index! nodes p)
  ;; nodes is a one-element box holding (reversed points . count).
  (let loop ((l (caar nodes)) (i (- (cdar nodes) 1)))
    (cond ((null? l)
           (set-car! nodes (cons (cons p (caar nodes)) (+ 1 (cdar nodes))))
           (- (cdar nodes) 1))
          ((and (near? (caar l) (car p)) (near? (cadar l) (cadr p)) (< (dist (car l) p) snap)) i)
          (else (loop (cdr l) (- i 1))))))

;; Whether two numbers are within snap, asked before anything slower.
(define (near? a b) (< (- snap) (- a b) snap))

;; Splits edges at any node lying on them, for lines that meet part way along.
(define (split-edges edges pts)
  (mapcat
   (lambda (e)
     (let* ((a (car e)) (b (cdr e))
            (pa (vector-ref pts a)) (pb (vector-ref pts b))
            (x0 (- (min (car pa) (car pb)) snap)) (x1 (+ (max (car pa) (car pb)) snap))
            (y0 (- (min (cadr pa) (cadr pb)) snap)) (y1 (+ (max (cadr pa) (cadr pb)) snap))
            (on (let loop ((i 0) (out '()))
                  (if (= i (vector-length pts))
                      out
                      (loop (+ i 1)
                            (if (and (let ((q (vector-ref pts i)))
                                       (and (<= x0 (car q) x1) (<= y0 (cadr q) y1)))
                                     (not (= i a)) (not (= i b))
                                     (< (segment-distance (vector-ref pts i)
                                                          pa pb)
                                        snap))
                                (cons i out)
                                out)))))
            (ordered (sort on (lambda (x y)
                                (< (dist (vector-ref pts x) pa)
                                   (dist (vector-ref pts y) pa))))))
       (let loop ((from a) (rest (append ordered (list b))) (out '()))
         (if (null? rest)
             (reverse out)
             (loop (car rest) (cdr rest)
                   (if (= from (car rest))
                       out
                       (cons (cons from (car rest)) out)))))))
   edges))

(define (undirected e)
  (if (< (car e) (cdr e)) e (cons (cdr e) (car e))))

(define (dedupe l)
  (let loop ((s (sort l (lambda (a b)
                          (or (< (car a) (car b))
                              (and (= (car a) (car b))
                                   (< (cdr a) (cdr b)))))))
             (out '()))
    (cond ((null? s) (reverse out))
          ((and (pair? out) (equal? (car s) (car out))) (loop (cdr s) out))
          (else (loop (cdr s) (cons (car s) out))))))

;; Removes dangling lines, which cannot bound a face.
(define (prune edges)
  (let* ((degree (degrees edges))
         (next (keep (lambda (e)
                       (and (> (vector-ref degree (car e)) 1)
                            (> (vector-ref degree (cdr e)) 1)))
                     edges)))
    (if (= (length next) (length edges)) edges (prune next))))

;; How many edges meet at each node.
(define (degrees edges)
  (let ((v (make-vector (+ 1 (foldl (lambda (n e) (max n (car e) (cdr e))) 0 edges)) 0)))
    (for-each (lambda (e)
                (vector-set! v (car e) (+ 1 (vector-ref v (car e))))
                (unless (= (car e) (cdr e))
                  (vector-set! v (cdr e) (+ 1 (vector-ref v (cdr e))))))
              edges)
    v))

;; A line whose loose end stops short of another line, or runs a little past
;; it, meets it where the two cross: the loose end moves there, within
;; end-reach, and the other line is split. Only the line's own direction is
;; followed, and only a line meeting the other at min-meet-angle or more, so
;; lines running alongside or glancing off are left to bridge-gaps.
;; Answers (edges . points).
(define (attach-loose-ends edges pts)
  (let* ((incident (lambda (n es) (keep (lambda (e) (or (= (car e) n) (= (cdr e) n))) es)))
         (degree (degrees edges))
         (loose (keep (lambda (n) (= 1 (vector-ref degree n)))
                      (dedupe-ints (mapcat (lambda (e) (list (car e) (cdr e))) edges)))))
    (let loop ((ls loose) (edges edges) (pts pts))
      (if (null? ls)
          (cons edges pts)
          (let* ((n (car ls)) (own (incident n edges)))
            (if (not (= 1 (length own)))
                (loop (cdr ls) edges pts)
                (let* ((own (car own))
                       (o (if (= (car own) n) (cdr own) (car own)))
                       (po (vector-ref pts o)) (pn (vector-ref pts n))
                       (best
                        (let scan ((es edges) (best #f) (bd end-reach))
                          (if (null? es)
                              best
                              (let* ((e (car es))
                                     (x (and (not (memv (car e) (list n o)))
                                             (not (memv (cdr e) (list n o)))
                                             (>= (meet-angle po pn (vector-ref pts (car e))
                                                                 (vector-ref pts (cdr e)))
                                                 min-meet-angle)
                                             (line-meets-segment po pn (vector-ref pts (car e))
                                                                 (vector-ref pts (cdr e)))))
                                     (d (and x (dist x pn))))
                                (if (and d (< d bd))
                                    (scan (cdr es) (cons e x) d)
                                    (scan (cdr es) best bd)))))))
                  (if (not best)
                      (loop (cdr ls) edges pts)
                      (let* ((e (car best)) (x (cdr best))
                             (rest (keep (lambda (f) (not (equal? f own))) edges)))
                        (cond ((< (dist x (vector-ref pts (car e))) snap)
                               (loop (cdr ls) (cons (undirected (cons o (car e))) rest) pts))
                              ((< (dist x (vector-ref pts (cdr e))) snap)
                               (loop (cdr ls) (cons (undirected (cons o (cdr e))) rest) pts))
                              (else
                               (let ((m (vector-length pts)))
                                 (loop (cdr ls)
                                       (append (list (cons (car e) m) (cons (cdr e) m) (cons o m))
                                               (keep (lambda (f) (not (equal? f e))) rest))
                                       (vector-append* pts x))))))))))))))

;; The angle between lines p q and a b, from 0 to 90 degrees.
(define (meet-angle p q a b)
  (let* ((rx (- (car q) (car p))) (ry (- (cadr q) (cadr p)))
         (sx (- (car b) (car a))) (sy (- (cadr b) (cadr a)))
         (l (* (sqrt (+ (* rx rx) (* ry ry))) (sqrt (+ (* sx sx) (* sy sy))))))
    (if (= l 0.0)
        0.0
        (* (/ 180.0 3.141592653589793)
           (asin (min 1.0 (/ (abs (- (* rx sy) (* ry sx))) l)))))))

(define min-meet-angle 30.0)            ; degrees

;; Where the line through p and q, extended either way, crosses segment a b,
;; or #f if it does not.
(define (line-meets-segment p q a b)
  (let* ((rx (- (car q) (car p))) (ry (- (cadr q) (cadr p)))
         (sx (- (car b) (car a))) (sy (- (cadr b) (cadr a)))
         (den (- (* rx sy) (* ry sx))))
    (and (> (abs den) 1e-12)
         (let ((u (/ (- (* (- (car a) (car p)) ry) (* (- (cadr a) (cadr p)) rx)) den)))
           (and (>= u 0.0) (<= u 1.0)
                (list (+ (car a) (* u sx)) (+ (cadr a) (* u sy))))))))

(define (vector-append* v x)
  (let ((out (make-vector (+ 1 (vector-length v)) x)))
    (do ((i 0 (+ i 1))) ((= i (vector-length v)) out)
      (vector-set! out i (vector-ref v i)))))

;; Closes outlines left open by joining loose ends, nearest pairs first.
(define (bridge-gaps edges pts)
  (let* ((counts (degrees edges))
         (degree (lambda (n) (vector-ref counts n)))
         (nodes (dedupe-ints (mapcat (lambda (e) (list (car e) (cdr e))) edges)))
         (loose (keep (lambda (n) (= 1 (degree n))) nodes))
         (pairs
          (let loop ((l loose) (out '()))
            (if (null? l)
                out
                (loop (cdr l)
                      (append
                       (mapcat
                        (lambda (m)
                          (let ((d (dist (vector-ref pts (car l))
                                         (vector-ref pts m))))
                            (if (< d bridge-limit)
                                (list (list d (car l) m))
                                '())))
                        (cdr l))
                       out)))))
         (ordered (sort pairs (lambda (a b) (< (car a) (car b))))))
    (let loop ((p ordered) (used '()) (out '()))
      (cond ((null? p) (append edges out))
            ((or (memv (cadr (car p)) used) (memv (caddr (car p)) used))
             (loop (cdr p) used out))
            (else
             (loop (cdr p)
                   (cons (cadr (car p)) (cons (caddr (car p)) used))
                   (cons (undirected (cons (cadr (car p)) (caddr (car p))))
                         out)))))))

(define (dedupe-ints l)
  (let loop ((s (sort l <)) (out '()))
    (cond ((null? s) (reverse out))
          ((and (pair? out) (= (car s) (car out))) (loop (cdr s) out))
          (else (loop (cdr s) (cons (car s) out))))))

(define (trace-faces edges pts)
  (let* ((n (vector-length pts))
         (adj (make-vector n '())))
    (for-each
     (lambda (e)
       (vector-set! adj (car e) (cons (cdr e) (vector-ref adj (car e))))
       (vector-set! adj (cdr e) (cons (car e) (vector-ref adj (cdr e)))))
     edges)
    (let* ((direction
            (lambda (from to)
              (let ((a (vector-ref pts from)) (b (vector-ref pts to)))
                (atan (- (cadr b) (cadr a)) (- (car b) (car a))))))
           (sorted
            (lambda (v)
              (sort (vector-ref adj v)
                    (lambda (x y) (< (direction v x) (direction v y))))))
           (table (let ((t (make-vector n '())))
                    (do ((i 0 (+ i 1))) ((= i n) t)
                      (vector-set! t i (sorted i)))))
           ;; Standing at v having come from u, the next edge of the face on
           ;; our left is the neighbour just before u in anticlockwise order.
           (next (lambda (u v)
                   (let* ((l (vector-ref table v))
                          (last (car (reverse l))))
                     (let loop ((p l) (prev last))
                       (if (= (car p) u)
                           prev
                           (loop (cdr p) (car p)))))))
           ;; The ways taken out of each node.
           (seen (make-vector n '())))
      (mapcat
       (lambda (e)
         (mapcat
          (lambda (start)
            (if (memv (cdr start) (vector-ref seen (car start)))
                '()
                (let walk ((u (car start)) (v (cdr start))
                           (face (list (car start))))
                  (vector-set! seen u (cons v (vector-ref seen u)))
                  (let ((w (next u v)))
                    (if (and (= v (car start)) (= w (cdr start)))
                        (let* ((nodes (reverse face))
                               (poly (map (lambda (i) (vector-ref pts i)) nodes)))
                          (if (> (polygon-area poly) min-face-area)
                              (list nodes)
                              '()))
                        (walk v w (cons v face)))))))
          (list e (cons (cdr e) (car e)))))
       edges))))

(define (face-edges nodes)
  (let loop ((l nodes) (out '()))
    (if (null? (cdr l))
        (reverse (cons (undirected (cons (car l) (car nodes))) out))
        (loop (cdr l) (cons (undirected (cons (car l) (cadr l))) out)))))

;; Drops points in the middle of a straight run.
(define (simplify-polygon poly)
  (let* ((n (length poly)) (v (list->vector poly)))
    (let loop ((i 0) (out '()))
      (if (= i n)
          (reverse out)
          (let ((p (vector-ref v (modulo (- (+ i n) 1) n)))
                (q (vector-ref v i))
                (r (vector-ref v (modulo (+ i 1) n))))
            (loop (+ i 1)
                  (if (< (segment-distance q p r) 0.002) out (cons q out))))))))

;; Returns a list of faces: (nodes polygon area), plus the node vector.
;;
;; People draw benchwork in different ways: table edges, plain lines, arcs, or
;; rectangles drawn as polygons, and often a mix. Lines and polygons are also
;; buildings, roads and scenery, which cut real benchwork into pieces. So each
;; way of reading the drawing is tried, and the one leaving the most track over
;; benchwork wins. The simpler reading is kept unless another covers clearly
;; more, as scenery can also cover a little more track by chance.
(define readings '((#f #f) (#f #t) (#t #f) (#t #t)))   ; (lines? polygons?)
(define clearly-more 0.05)

(define (find-outline items)
  (let ((points (track-points items)))
    (let loop ((rs readings) (best #f) (best-score -1.0))
      ;; Nothing covers more than all of it.
      (if (or (null? rs) (>= (+ best-score clearly-more) 1.0))
          best
          (let* ((f (find-faces items (cadr (car rs)) (car (car rs))))
                 (score (cover-score points (car f))))
            (if (> score (+ best-score clearly-more))
                (loop (cdr rs) f score)
                (loop (cdr rs) best best-score)))))))

;; Every drawn point of the track, which the outline should lie under.
(define (track-points items)
  (mapcat (lambda (item)
            (if (track? item)
                (mapcat (lambda (p) (if (eq? (car p) 't) (cddr p) '()))
                        (item-polylines item))
                '()))
          items))

;; The share of points inside some face. With no track to go by, any outline
;; beats none.
(define (cover-score points faces)
  (cond ((null? faces) 0.0)
        ((null? points) 1.0)
        (else
         (/ (length (keep (lambda (p)
                            (let any ((fs faces))
                              (and (pair? fs)
                                   (or (point-in-polygon? p (cadr (car fs)))
                                       (any (cdr fs))))))
                          points))
            (length points)))))

;; A face lying inside a larger one is a building or signal box drawn on the
;; benchwork, not benchwork itself: holes in benchwork are not handled.
(define (drop-nested faces)
  (keep (lambda (a)
          (not (let any ((l faces))
                 (and (pair? l)
                      (or (and (not (eq? (car l) a))
                               (> (caddr (car l)) (caddr a))
                               (point-in-polygon? (polygon-centre (cadr a))
                                                  (cadr (car l))))
                          (any (cdr l)))))))
        faces))

(define (polygon-centre poly)
  (let ((n (length poly)))
    (list (/ (apply + (map car poly)) n)
          (/ (apply + (map cadr poly)) n))))

(define (find-faces items polygons? lines?)
  (let* ((box (list (cons '() 0)))
         (raw (map (lambda (c)
                     (cons (node-index! box (car c))
                           (node-index! box (cadr c))))
                   (drop-details
                    ;; A placed structure, such as a building, is never benchwork.
                    (mapcat (lambda (item) (outline-chords item polygons? lines?))
                            (keep (lambda (item) (not (and (eq? (car item) 'drawing) (entry item 'title))))
                                  items)))))
         (pts0 (list->vector (reverse (caar box))))
         ;; Ends left loose after bridging, with nothing to pair with, may
         ;; still meet a line they stop short of or run past.
         (attached (attach-loose-ends
                    (bridge-gaps
                     (dedupe
                      (map undirected
                           (keep (lambda (e) (not (= (car e) (cdr e))))
                                 (split-edges raw pts0))))
                     pts0)
                    pts0))
         ;; Lines crossing mid-span, as a corner of one outline poking
         ;; across another's edge, meet where they cross.
         (crossed (split-crossings (dedupe (map undirected (car attached))) (cdr attached)))
         (pts (cdr crossed))
         (edges (prune (dedupe (map undirected (car crossed)))))
         (faces (trace-faces edges pts)))
    (cons (drop-holes
           (drop-nested
            (map (lambda (nodes)
                   (let ((poly (map (lambda (i) (vector-ref pts i)) nodes)))
                     (list nodes poly (polygon-area poly))))
                 faces))
           (track-points items))
          pts)))

;; A small drawing over the benchwork, such as a bridge or tunnel mouth drawn
;; across a joint, is not benchwork: lines joined end to end, under a foot
;; across in all, that cross another line. Mt Utley, in a show plan, has one
;; over the joint across its loop. Chords are (p q).
(define detail-size 12.0)                ; inches

(define (drop-details chords)
  (let* ((cv (list->vector chords))
         (n (vector-length cv))
         (root (make-vector n 0))
         (find (lambda (i) (let up ((i i)) (if (= (vector-ref root i) i) i (up (vector-ref root i))))))
         (union (lambda (i j) (let ((a (find i)) (b (find j))) (unless (= a b) (vector-set! root a b))))))
    (do ((i 0 (+ i 1))) ((= i n)) (vector-set! root i i))
    ;; Ends within snap of each other join their chords, found by a sweep in x.
    (let ((ends (sort (mapcat (lambda (i) (list (cons (car (vector-ref cv i)) i)
                                                (cons (cadr (vector-ref cv i)) i)))
                              (iota* n))
                      (lambda (a b) (< (caar a) (caar b))))))
      (let sweep ((l ends))
        (when (pair? l)
          (let inner ((m (cdr l)))
            (when (and (pair? m) (< (- (caaar m) (caaar l)) snap))
              (when (< (dist (caar m) (caar l)) snap) (union (cdar m) (cdar l)))
              (inner (cdr m))))
          (sweep (cdr l)))))
    (let* ((groups (let loop ((i 0) (acc '()))
                     (if (= i n)
                         acc
                         (let* ((r (find i)) (g (assv r acc)))
                           (if g
                               (begin (set-cdr! g (cons i (cdr g))) (loop (+ i 1) acc))
                               (loop (+ i 1) (cons (list r i) acc)))))))
           (box (lambda (is) (let ((ps (mapcat (lambda (i) (vector-ref cv i)) is)))
                               (list (smallest (map car ps)) (smallest (map cadr ps))
                                     (largest (map car ps)) (largest (map cadr ps))))))
           (detail?
            (lambda (is)
              (let ((b (box is)))
                (and (< (dist (list (car b) (cadr b)) (list (caddr b) (cadddr b))) detail-size)
                     (let any ((l is))
                       (and (pair? l)
                            (or (let ((c (vector-ref cv (car l))))
                                  (let other ((j 0))
                                    (and (< j n)
                                         (or (and (let ((d (vector-ref cv j)))
                                                    ;; Not one plainly clear of them all.
                                                    (and (or (<= (car b) (caar d)) (<= (car b) (caadr d)))
                                                         (or (<= (caar d) (caddr b)) (<= (caadr d) (caddr b)))
                                                         (or (<= (cadr b) (cadar d)) (<= (cadr b) (cadadr d)))
                                                         (or (<= (cadar d) (cadddr b)) (<= (cadadr d) (cadddr b)))))
                                                  (not (memv j is))
                                                  (segments-cross? (car c) (cadr c)
                                                                   (car (vector-ref cv j))
                                                                   (cadr (vector-ref cv j))))
                                             (other (+ j 1))))))
                                (any (cdr l)))))))))
           (dropped (mapcat cdr (keep (lambda (g) (detail? (cdr g))) groups)))
           (gone (let ((v (make-vector n 0))) (for-each (lambda (i) (vector-set! v i 1)) dropped) v)))
      (if (null? dropped)
          chords
          (let loop ((i 0) (out '()))
            (if (= i n)
                (reverse out)
                (loop (+ i 1) (if (= (vector-ref gone i) 1) out (cons (vector-ref cv i) out)))))))))


;; Splits lines where they cross each other between their ends, a node at
;; each crossing (or a node already within snap of it). Answers
;; (edges . points). The sliver a crossing leaves between the two lines is
;; under min-face-area, and so no face.

(define (split-crossings edges pts)
  (let* ((ev (list->vector edges))
         (n (vector-length ev))
         (cuts (make-vector n '()))
         (extra '())
         (count (vector-length pts))
         (box (lambda (e) (let ((a (vector-ref pts (car e))) (b (vector-ref pts (cdr e))))
                            (list (min (car a) (car b)) (max (car a) (car b))
                                  (min (cadr a) (cadr b)) (max (cadr a) (cadr b))))))
         (boxes (list->vector (map box edges)))
         (node-at
          (lambda (p)
            (let scan ((i 0))
              (cond ((= i (vector-length pts))
                     (let find ((l extra))
                       (cond ((null? l)
                              (set! extra (cons (cons count p) extra))
                              (set! count (+ count 1))
                              (- count 1))
                             ((< (dist (cdar l) p) snap) (caar l))
                             (else (find (cdr l))))))
                    ((< (dist (vector-ref pts i) p) snap) i)
                    (else (scan (+ i 1))))))))
    (do ((i 0 (+ i 1))) ((= i n))
      (let ((ei (vector-ref ev i)) (bi (vector-ref boxes i)))
        (do ((j (+ i 1) (+ j 1))) ((= j n))
          (let ((ej (vector-ref ev j)) (bj (vector-ref boxes j)))
            (when (and (<= (car bi) (cadr bj)) (<= (car bj) (cadr bi))
                       (<= (caddr bi) (cadddr bj)) (<= (caddr bj) (cadddr bi))
                       (not (= (car ei) (car ej))) (not (= (car ei) (cdr ej)))
                       (not (= (cdr ei) (car ej))) (not (= (cdr ei) (cdr ej))))
              (let ((p (vector-ref pts (car ei))) (q (vector-ref pts (cdr ei)))
                    (a (vector-ref pts (car ej))) (b (vector-ref pts (cdr ej))))
                (when (segments-cross? p q a b)
                  (let* ((x (crossing-point p q a b)) (k (node-at x)))
                    (vector-set! cuts i (cons k (vector-ref cuts i)))
                    (vector-set! cuts j (cons k (vector-ref cuts j)))))))))))
    (let ((all (if (null? extra)
                   pts
                   (list->vector (append (vector->list pts)
                                         (map cdr (reverse extra)))))))
      (cons (mapcat
             (lambda (i)
               (let* ((e (vector-ref ev i)) (pa (vector-ref all (car e)))
                      (ks (sort (keep (lambda (k) (not (or (= k (car e)) (= k (cdr e)))))
                                      (dedupe-ints (vector-ref cuts i)))
                                (lambda (x y) (< (dist (vector-ref all x) pa)
                                                 (dist (vector-ref all y) pa))))))
                 (let loop ((from (car e)) (rest (append ks (list (cdr e)))) (out '()))
                   (if (null? rest)
                       (reverse out)
                       (loop (car rest) (cdr rest)
                             (if (= from (car rest)) out (cons (cons from (car rest)) out)))))))
             (iota* n))
            all))))

;; Where the lines through p-q and a-b meet.
(define (crossing-point p q a b)
  (let* ((rx (- (car q) (car p))) (ry (- (cadr q) (cadr p)))
         (sx (- (car b) (car a))) (sy (- (cadr b) (cadr a)))
         (den (- (* rx sy) (* ry sx)))
         (t (/ (- (* (- (car a) (car p)) sy) (* (- (cadr a) (cadr p)) sx)) den)))
    (list (+ (car p) (* t rx)) (+ (cadr p) (* t ry)))))

;; Whether segments p-q and a-b cross, each between its ends.
(define (segments-cross? p q a b)
  (let* ((rx (- (car q) (car p))) (ry (- (cadr q) (cadr p)))
         (sx (- (car b) (car a))) (sy (- (cadr b) (cadr a)))
         (den (- (* rx sy) (* ry sx))))
    (and (> (abs den) 1e-12)
         (let ((t (/ (- (* (- (car a) (car p)) sy) (* (- (cadr a) (cadr p)) sx)) den))
               (u (/ (- (* (- (car a) (car p)) ry) (* (- (cadr a) (cadr p)) rx)) den)))
           (and (< 1e-6 t (- 1.0 1e-6)) (< 1e-6 u (- 1.0 1e-6)))))))

;; A face with no track on it, every side of which is shared with another
;; face, is a hole in the benchwork, such as the middle of a loop, and not a
;; section. No section can lie wholly inside a module with nothing on it.
;; Track running along a side, within a snap of it, is not on the face.
(define (drop-holes faces points)
  (let ((shared (shared-edges faces)))
    (keep (lambda (f)
            (not (and (every* (lambda (e) (member e shared)) (face-edges (car f)))
                      (not (let any ((ps points))
                             (and (pair? ps)
                                  (or (well-inside? (car ps) (cadr f))
                                      (any (cdr ps)))))))))
          faces)))

(define (well-inside? p poly)
  (and (point-in-polygon? p poly)
       (let loop ((l poly) (prev (car (reverse poly))))
         (or (null? l)
             (and (>= (segment-distance p prev (car l)) snap)
                  (loop (cdr l) (car l)))))))

(define (every* ok? l) (or (null? l) (and (ok? (car l)) (every* ok? (cdr l)))))

;;; --- modules from items ---------------------------------------------------

(define track-tags '(straight curve cornu turnout bezier turntable))

(define (track? item) (memq (car item) track-tags))

(define (shared-edges faces)
  (let ((all (mapcat (lambda (f) (face-edges (car f))) faces)))
    (let loop ((l (dedupe all)) (out '()))
      (cond ((null? l) out)
            ((> (length (keep (lambda (e) (equal? e (car l))) all)) 1)
             (loop (cdr l) (cons (car l) out)))
            (else (loop (cdr l) out))))))

;; How far an open end may be from an outline, and how far apart two tracks
;; through one endplate may be, in inches. Hand-drawn track often stops an inch
;; or so short of the edge.
(define edge-tolerance 1.5)
(define plate-reach 10.0)
;; Track through an endplate crosses the edge near square. One running along
;; the edge, or across it at a shallow angle, is a spur or scenery that ends
;; there, not a connection.
(define min-crossing-angle 45.0)        ; degrees
;; Where sections overlap, as some loops' sections are drawn, an end near
;; another section's edge is inside the module, not at an endplate.
(define overlap-reach 1.0)              ; inches

(define (section-name i count)
  (if (= count 1) "main" (sprintf "section-~a" (+ i 1))))

;; Open ends close to a free edge of a section and crossing it near square, as
;; (item-id pos angle section).
(define (candidate-ends items faces names pts shared tolerance)
  (mapcat
   (lambda (item)
     (if (not (track? item))
         '()
         (mapcat
          (lambda (e)
            (if (entry e 'to)
                '()
                (let* ((pos (args e 'pos))
                       (angle (value e 'angle))
                       (hit
                        (let scan ((fs faces) (ns names))
                          (cond
                           ((null? fs) #f)
                           ((let loop ((es (face-edges (car (car fs)))))
                              (cond
                               ((null? es) #f)
                               ((let ((a (vector-ref pts (caar es)))
                                      (b (vector-ref pts (cdar es))))
                                  (and (not (member (car es) shared))
                                       (< (segment-distance pos a b) tolerance)
                                       (>= (crossing-angle angle a b)
                                           min-crossing-angle)))
                                #t)
                               (else (loop (cdr es)))))
                            (car fs))
                           (else (scan (cdr fs) (cdr ns)))))))
                  (if (and hit (not (near-other-face? pos hit faces pts)))
                      (list (list (value item 'id) pos angle
                                  (list-ref names (index-of hit faces))))
                      '()))))
          (entries item 'end))))
   items))

;; The angle between a track leaving at angle (degrees, clockwise from +y)
;; and the line through a and b, from 0 (along it) to 90 (square across).
(define (crossing-angle angle a b)
  (let* ((r (* angle (/ 3.141592653589793 180.0)))
         (ex (- (car b) (car a))) (ey (- (cadr b) (cadr a)))
         (len (sqrt (+ (* ex ex) (* ey ey)))))
    (if (zero? len)
        0.0
        (* (/ 180.0 3.141592653589793)
           (asin (min 1.0 (/ (abs (- (* (sin r) ey) (* (cos r) ex))) len)))))))

(define (near-other-face? pos face faces pts)
  (let scan ((fs faces))
    (cond ((null? fs) #f)
          ((and (not (eq? (car fs) face))
                (let loop ((es (face-edges (car (car fs)))))
                  (and (pair? es)
                       (or (< (segment-distance pos
                                                (vector-ref pts (caar es))
                                                (vector-ref pts (cdar es)))
                              overlap-reach)
                           (loop (cdr es))))))
           #t)
          (else (scan (cdr fs))))))

(define (index-of x l)
  (let loop ((l l) (i 0))
    (if (eq? (car l) x) i (loop (cdr l) (+ i 1)))))

;; With no outline drawn, an open end is taken as a connection only where it
;; reaches the edge of the track in the direction it points: no other track
;; goes further that way. Spurs and yard tracks end short of that.
(define (all-open-ends items name)
  (let ((points (track-points items)))
    (mapcat
     (lambda (item)
       (if (track? item)
           (mapcat
            (lambda (e)
              (if (and (not (entry e 'to))
                       (outermost? (args e 'pos) (value e 'angle) points))
                  (list (list (value item 'id) (args e 'pos)
                              (value e 'angle) name))
                  '()))
            (entries item 'end))
           '()))
     items)))

(define (outermost? pos angle points)
  (let* ((r (* angle (/ 3.141592653589793 180.0)))
         (dx (sin r)) (dy (cos r))
         (reach (lambda (p) (+ (* dx (car p)) (* dy (cadr p)))))
         (mine (reach pos)))
    (let loop ((ps points))
      (or (null? ps)
          (and (<= (reach (car ps)) (+ mine edge-tolerance))
               (loop (cdr ps)))))))

;; Nearby ends on one edge are parallel tracks through the same endplate.
(define (group-ends ends reach)
  (let loop ((l ends) (groups '()))
    (if (null? l)
        (reverse (map reverse groups))
        (let* ((e (car l))
               (same?
                (lambda (g)
                  (and (equal? (cadddr (car g)) (cadddr e))
                       (< (dist (cadr (car g)) (cadr e)) reach)
                       (< (abs (angle-difference (caddr (car g)) (caddr e)))
                          15.0)))))
          (let find ((g groups) (before '()))
            (cond
             ((null? g) (loop (cdr l) (cons (list e) groups)))
             ((same? (car g))
              (loop (cdr l)
                    (append (reverse before)
                            (list (cons e (car g)))
                            (cdr g))))
             (else (find (cdr g) (cons (car g) before)))))))))

(define (angle-difference a b)
  (let ((d (- a b)))
    (- d (* 360.0 (floor (/ (+ d 180.0) 360.0))))))

(define (plate-name i)
  (if (< i 26)
      (string (integer->char (+ 65 i)))
      (sprintf "E~a" (+ i 1))))

(define (make-endplates groups)
  (let loop ((g groups) (i 0) (out '()))
    (if (null? g)
        (reverse out)
        (let* ((ends (car g)) (n (length ends))
               (mean (lambda (f) (/ (apply + (map f ends)) n))))
          (loop (cdr g) (+ i 1)
                (cons (append
                       (list 'endplate
                             (list 'name (plate-name i))
                             (list 'section (cadddr (car ends)))
                             (list 'pos (mean (lambda (e) (car (cadr e))))
                                   (mean (lambda (e) (cadr (cadr e)))))
                             (list 'angle (caddr (car ends))))
                       (map (lambda (e) (list 'track (car e))) ends)
                       (list (list 'proposed #t)))
                      out))))))

;; Builds a module from decoded items: faces become sections, shared edges
;; become joints and open ends on free edges become proposed endplates.
(define (build-module name items extras)
  (let* ((found (find-outline items))
         ;; Largest first, so smaller faces inside them win the search below.
         (faces (sort (car found) (lambda (a b) (> (caddr a) (caddr b)))))
         (pts (cdr found))
         (count (max 1 (length faces)))
         (names (let loop ((i 0) (out '()))
                  (if (= i count)
                      (reverse out)
                      (loop (+ i 1) (cons (section-name i count) out)))))
         (owner-of
          (lambda (item)
            (let ((p (item-anchor item)))
              (let scan ((fs (reverse faces)) (ns (reverse names)))
                (cond ((null? fs) (car names))
                      ((point-in-polygon? p (cadr (car fs))) (car ns))
                      (else (scan (cdr fs) (cdr ns))))))))
         (assigned (map (lambda (item) (cons (owner-of item) item)) items))
         (sections
          (map (lambda (name i)
                 (let ((own (map cdr (keep (lambda (a)
                                             (string=? (car a) name))
                                           assigned))))
                   (append
                    (list 'section (list 'name name))
                    (if (pair? faces)
                        (list (cons 'outline
                                    (simplify-polygon
                                     (cadr (list-ref faces i)))))
                        '())
                    own)))
               names (iota* count)))
         (shared (if (pair? faces) (shared-edges faces) '()))
         (joints
          (let loop ((a faces) (na names) (out '()))
            (if (null? a)
                (reverse out)
                (loop (cdr a) (cdr na)
                      (let inner ((b (cdr a)) (nb (cdr na)) (acc out))
                        (if (null? b)
                            acc
                            (let ((common
                                   (keep (lambda (e)
                                           (member e (face-edges (car (car b)))))
                                         (face-edges (car (car a))))))
                              (inner (cdr b) (cdr nb)
                                     (if (null? common)
                                         acc
                                         (cons
                                          (list 'joint
                                                (list 'sections (car na)
                                                      (car nb)))
                                          acc))))))))))
         (plates (make-endplates
                  (group-ends
                   (if (pair? faces)
                       (candidate-ends items faces names pts shared
                                       edge-tolerance)
                       (all-open-ends items (car names)))
                   plate-reach))))
    (let ((base (make-module name sections: sections)))
      (append base joints plates extras))))

(define (iota* n)
  (let loop ((i (- n 1)) (out '()))
    (if (< i 0) out (loop (- i 1) (cons i out)))))

;;; --- layouts: module layers become a layout -------------------------------

(define (layer-records header)
  (mapcat
   (lambda (line)
     (let ((f (tokens line)))
       (if (and (pair? f) (string=? (car f) "LAYERS")
                (> (length f) 10)
                (string->number (nth f 1)))
           (list (list (int f 1)        ; index
                       (= 1 (int f 6))  ; module flag
                       (nth f 10)))     ; name
           '())))
   header))

(define (module-layer-name name)
  (let* ((prefix "Module - ")
         (n (string-length prefix))
         (s (if (and (> (string-length name) n)
                     (string=? (substring name 0 n) prefix))
                (substring name n)
                name)))
    (pathname-strip-extension s)))

;; Ends linking to another module lose their `to`, which would dangle. The link
;; is returned so that it can become a layout connection.
(define (localize-links items)
  (let* ((ids (map (lambda (i) (value i 'id)) (keep track? items)))
         (links '())
         (fix-end
          (lambda (id)
            (lambda (e)
              (let ((to (value e 'to #f)))
                (if (and to (not (memv to ids)))
                    (begin (set! links (cons (list id to (args e 'pos)) links))
                           (remove-entries e 'to))
                    e)))))
         (fixed (map (lambda (item)
                       (if (track? item)
                           (replace-entries item 'end
                                            (fix-end (value item 'id)))
                           item))
                     items)))
    (cons fixed links)))

(define (build-layout title stem items layers extras)
  (let* ((flagged (keep cadr layers))
         (keys (append (map car flagged) (list #f)))
         (in-group
          (lambda (key)
            (keep (lambda (i)
                    (if key
                        (= (value i 'layer) key)
                        (not (assv (value i 'layer) flagged))))
                  items)))
         (groups (keep (lambda (k) (pair? (in-group k))) keys))
         (built
          (map (lambda (key)
                 (let* ((name (if key
                                  (module-layer-name
                                   (caddr (assv key flagged)))
                                  (string-append title " (other)")))
                        (r (localize-links (in-group key))))
                   (list (build-module name (car r) '()) (cdr r))))
               groups))
         (with-places
          (let loop ((b built) (i 1) (s (make-layout title)) (seen '()))
            (if (null? b)
                s
                (let* ((m (caar b))
                       (name (module-name m))
                       (times (+ 1 (length (keep (lambda (x) (equal? x name))
                                                 seen))))
                       (inst (if (= times 1)
                                 name
                                 (sprintf "~a #~a" name times))))
                  (loop (cdr b) (+ i 1)
                        (layout-add-module s m inst 0.0 0.0 0.0)
                        (cons name seen))))))
         (places (layout-places with-places))
         ;; One track often has both ends open, so the end's position is what
         ;; identifies the endplate, not the track alone.
         (plate-of
          (lambda (m track pos)
            (let ((f (keep (lambda (e)
                             (and (member (list 'track track) (cdr e))
                                  (< (dist (args e 'pos) pos) plate-reach)))
                           (module-endplates m))))
              (and (pair? f) (value (car f) 'name)))))
         (instance-of
          (lambda (m)
            (let ((f (keep (lambda (p) (equal? (value p 'module) (module-id m)))
                           places)))
              (value (car f) 'instance))))
         (owner
          (lambda (track)
            (let ((f (keep (lambda (b)
                             (let ((ids (map (lambda (t) (value t 'id))
                                             (mapcat (lambda (s) (cdr s))
                                                     (map (lambda (s)
                                                            (cons #f
                                                                  (keep
                                                                   (lambda (x)
                                                                     (and (pair? x)
                                                                          (track? x)))
                                                                   (cdr s))))
                                                          (module-sections
                                                           (car b)))))))
                               (memv track ids)))
                           built)))
              (and (pair? f) (caar f)))))
         (joins
          (mapcat
           (lambda (b)
             (mapcat
              (lambda (link)
                (let* ((m (car b)) (o (owner (cadr link))))
                  (if o
                      (let ((pa (plate-of m (car link) (caddr link)))
                            (pb (plate-of o (cadr link) (caddr link))))
                        (if (and pa pb)
                            (list (list (instance-of m) pa
                                        (instance-of o) pb))
                            '()))
                      '())))
              (cadr b)))
           built))
         (unique
          ;; Each link is seen from both sides, and double track gives repeats.
          (let loop ((j joins) (used '()) (out '()))
            (if (null? j)
                (reverse out)
                (let* ((c (car j))
                       (a (list (car c) (cadr c)))
                       (b (list (caddr c) (cadddr c))))
                  (if (or (member a used) (member b used))
                      (loop (cdr j) used out)
                      (loop (cdr j) (cons a (cons b used)) (cons c out)))))))
         (connected
          (foldl (lambda (s c)
                   (layout-connect s (car c) (cadr c) (caddr c) (cadddr c)))
                 with-places unique)))
    (append connected extras)))

;;; --- entry point ----------------------------------------------------------

(define (header-text header tag)
  (let ((n (+ 1 (string-length tag))))
    (let loop ((l header))
      (cond ((null? l) #f)
            ((and (>= (string-length (car l)) n)
                  (string=? (substring (car l) 0 n)
                            (string-append tag " ")))
             (substring (car l) n))
            (else (loop (cdr l)))))))

(define (object-scale objects)
  (let loop ((l objects))
    (if (null? l)
        #f
        (let ((f (tokens (caar l))))
          (if (member (car f) '("STRAIGHT" "CURVE" "CORNU" "TURNOUT"))
              (nth f 6)
              (loop (cdr l)))))))

(define (count-where pred l) (length (keep pred l)))

;; A file's lines, without line endings, as UTF-8 whatever it was written in.
;; Also answers whether it used CRLF and whether it had to be recoded.
(define (read-xtc-lines path)
  (let* ((bytes (read-whole-file path))
         (recoded (not (valid-utf8? bytes)))
         (text (if recoded (latin1->utf8 bytes) bytes))
         (raw (string-split text "\n" #t))
         (crlf (and (pair? raw)
                    (> (string-length (car raw)) 0)
                    (char=? (string-ref (car raw)
                                        (- (string-length (car raw)) 1))
                            #\return))))
    (values (map strip-cr
                 (if (and (pair? raw)
                          (string=? (car (reverse raw)) ""))
                     (reverse (cdr (reverse raw)))
                     raw))
            crlf recoded)))

;; Reads an .xtc or .xti file. Returns two values: a module or layout document,
;; and a report as an alist of facts about the import.
(define (import-xtc path)
  (let*-values (((lines crlf recoded) (read-xtc-lines path)))
   (import-lines path lines crlf recoded)))

(define (import-lines path lines crlf recoded)
  (let* ((split (split-records lines))
         (header (car split))
         (objects (cadr split))
         (drawn-in (when (and (null? objects) (not (header-text header "VERSION")))
                  (rj-error "~a is not a file XTrackCAD made: it has no VERSION and nothing drawn" path)))
         (others (caddr split))
         (places (cadddr split))
         (unknown '())
         (unknown! (lambda (t)
                     (unless (member t unknown)
                       (set! unknown (cons t unknown)))))
         (items (fill-heights (shape-joints
                 (parameterize ((file-version (header-version header)))
                   (map (lambda (o) (decode-object o unknown!)) objects)))))
         (file-name (pathname-strip-directory path))
         (title (let ((t (header-text header "TITLE1")))
                  (if (and t (not (string=? t "")))
                      t
                      (pathname-strip-extension file-name))))
         (subtitle (header-text header "TITLE2"))
         (ours (and (pair? header) (eqv? (substring-index "#Railjoiner: module " (car header)) 0)))
         (layers (layer-records header))
         (extras
          (append
           (list (list 'imported-from file-name))
           ;; A module Railjoiner wrote has its owner there.
           (if (and subtitle (not (string=? subtitle "")))
               (list (list (if ours 'owner 'subtitle) subtitle))
               '())
           (let ((s (or (object-scale objects) (header-text header "SCALE"))))
             (if s (list (list 'scale s)) '()))
           (list (cons 'xtc-header header)
                 (list 'xtc-line-ending (if crlf 'crlf 'lf))
                 (list 'xtc-encoding (if recoded 'latin-1 'utf-8))
                 ;; The order of the records, so that export can keep it.
                 ;; Each record not understood is an `other` there.
                 (cons 'xtc-order
                       (let loop ((os objects) (n 0) (ps places) (out '()))
                         (cond ((and (pair? ps) (= (car ps) n))
                                (loop os n (cdr ps) (cons 'other out)))
                               ((null? os) (reverse out))
                               (else (loop (cdr os) (+ n 1) ps
                                           (cons (int (tokens (car (car os))) 1) out)))))))
           (map (lambda (o) (cons 'xtc-other o)) others)))
         (layout? (pair? (keep cadr layers)))
         (doc (if layout?
                  (build-layout title file-name items layers extras)
                  (build-module title items extras)))
         (mods (if layout? (layout-modules doc) (list doc))))
    (values
     doc
     (list (cons 'kind (if layout? 'layout 'module))
           (cons 'objects (length objects))
           (cons 'modules (length mods))
           (cons 'sections
                 (apply + (map (lambda (m) (length (module-sections m))) mods)))
           (cons 'endplates
                 (apply + (map (lambda (m) (length (module-endplates m)))
                               mods)))
           (cons 'joints
                 (apply + (map (lambda (m) (length (entries m 'joint))) mods)))
           (cons 'connections (if layout? (length (layout-connections doc)) 0))
           (cons 'unknown-records (map (lambda (o) (first-token (car o))) others))
           (cons 'unknown-segments unknown)
           (cons 'recoded recoded)))))

) ; module
