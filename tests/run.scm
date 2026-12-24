;;; run.scm - core tests. Run with `make test`. Exits non-zero on any failure.

(import scheme
        (chicken base) (chicken bitwise) (chicken condition) (chicken file) (chicken file posix) (chicken format)
        (chicken io) (chicken pathname) (chicken platform) (chicken process-context) (chicken random)
        (chicken sort)
        (chicken string)
        rj-sexp rj-node rj-geometry rj-cornu rj-sketch rj-elevation rj-model rj-xtc rj-json
        rj-standards rj-edit rj-layout rj-venue rj-pdf rj-print rj-checks rj-xtc-out rj-library rj-session rj-settings rj-dxf rj-part
        rj-markdown rj-help)

(define failures 0)
(define passes 0)

(define (pass!) (set! passes (+ passes 1)))
(define (fail! name detail)
  (set! failures (+ failures 1))
  (printf "FAIL ~a: ~a\n" name detail))

;; Lines drawn as construction or track; a module's edges are lines too.
(define (drawn-lines m) (keep (lambda (l) (not (edge-line? l))) (sketch-lines m)))
(define (last-of l) (car (reverse (if (vector? l) (vector->list l) l))))
(define (take-ends arc) (list (caddr arc) (cadddr arc)))

(define (check name got want)
  (if (equal? got want)
      (pass!)
      (fail! name (sprintf "got ~s, wanted ~s" got want))))

;; Numbers as XTrackCAD writes them.
(check "xtc numbers" (map xtc-number '(1.5 -2.25 0 -0.0000001 1234.5678915 0.000001))
       '("1.500000" "-2.250000" "0.000000" "0.000000" "1234.567892" "0.000001"))

;; Runs thunk, which must signal a Railjoiner error containing the text.
(define (check-error name text thunk)
  (let ((msg (handle-exceptions e
               (if (rj-error? e) (rj-error-message e) (sprintf "OTHER: ~s" e))
               (thunk)
               #f)))
    (cond ((not msg) (fail! name "no error"))
          ((substring-index text msg) (pass!))
          (else (fail! name (sprintf "message ~s lacks ~s" msg text))))))

(define temp-dir (create-temporary-directory))
;; Paths built as Railjoiner builds them, so they compare alike on Windows,
;; where the separator is \. A name may hold folders, written with /.
(define (path-under dir name)
  (let ((parts (reverse (string-split name "/"))))
    (make-pathname (cons dir (reverse (cdr parts))) (car parts))))
(define (temp name) (path-under temp-dir name))
;; The recent-files list goes here, not into the real settings.
(set-environment-variable! "RAILJOINER_CONFIG" (temp "config"))
(define (file-text p)
  (call-with-input-file p (lambda (i) (read-string #f i)) #:binary))
(define (put-text p s)
  (call-with-output-file p (lambda (o) (display s o)) #:binary))

(define (same-after-text d)
  (read-sexp-string (write-sexp-string d)))

;;; --- reader and writer ----------------------------------------------------

(for-each
 (lambda (x)
   (check (sprintf "number ~a" x) (same-after-text (list 'n x)) (list 'n x))
   (let ((back (cadr (same-after-text (list 'n x)))))
     (unless (eqv? back x) (fail! "number exact" x))))
 (list 0 -1 48 123456789012 0.1 (/ 1.0 3.0) 1e-7 1e21 -0.0 5.0 2.5e-300
       12.625 261.818182 (sqrt 2.0) 0.1234567890123456))

(check "shortest float" (write-sexp-string '(a 0.1)) "(a 0.1)\n")

(check "strings"
       (same-after-text '(s "a\"b\\c\nd\te\rf" "60\xc2\xb0" "" "; not a comment"))
       '(s "a\"b\\c\nd\te\rf" "60\xc2\xb0" "" "; not a comment"))

(check "comments and CRLF"
       (read-sexp-string "; top\r\n(a ; middle\r\n  (b 1))\r\n; end\r\n")
       '(a (b 1)))
(check "byte order mark" (read-sexp-string "\xef\xbb\xbf(a)") '(a))
(check "booleans and empty" (same-after-text '(a #t #f ())) '(a #t #f ()))
(let ((d (list (string->symbol "a:") 'b.c 'x-y)))
  (check "keyword-like symbol" (same-after-text d) d))

(check-error "unclosed" "line 2: list is not closed"
             (lambda () (read-sexp-string "\n(a (b)")))
(check-error "extra paren" "line 1: unexpected )"
             (lambda () (read-sexp-string ")")))
(check-error "trailing text" "line 2: unexpected text"
             (lambda () (read-sexp-string "(a)\n(b)")))
(check-error "empty" "empty" (lambda () (read-sexp-string "  ; nothing\n")))
(check-error "unclosed string" "line 1: string is not closed"
             (lambda () (read-sexp-string "(a \"b\n)")))
(check-error "bad escape" "unknown string escape"
             (lambda () (read-sexp-string "(a \"\\q\")")))
(for-each
 (lambda (bad)
   (check-error (sprintf "rejects ~a" bad) "line 1"
                (lambda () (read-sexp-string (string-append "(a " bad ")")))))
 '("1/2" "1e400" "1.2.3" "+inf.0" "+nan.0" "'b" "#(1)" "#.(x)" "#!eof" "|x|"
   "`b" ",b" "#xFF" "#<<EOF" "[b]" "."))
(check-error "too deep" "nested too deeply"
             (lambda ()
               (read-sexp-string (string-append (make-string 500 #\() ))))

;; Control characters, as imported files may hold, are written as R7RS does.
(check "write control char" (write-sexp-string '(a "x\x01y\x08")) "(a \"x\\x1;y\\x8;\")\n")
(check "read control char" (read-sexp-string "(a \"x\\x1;y\\x8;\")") '(a "x\x01y\x08"))
(check "read a \\x escape in full" (read-sexp-string "(\"\\x3bb;\")") (list (string (integer->char #x3bb))))
(check-error "an unfinished \\x escape" "x escape" (lambda () (read-sexp-string "(\"\\x41\")")))
(check-error "write dotted" "dotted" (lambda () (write-sexp-string '(a . b))))
(check-error "write vector" "cannot write"
             (lambda () (write-sexp-string (list 'a (vector 1)))))
(check-error "write infinity" "non-finite"
             (lambda () (write-sexp-string (list 'a (/ 1.0 0.0)))))

;; string->number misreads some of these, which once broke round trips.
;; Chicken's reader misreads the literal too, so the value is built exactly.
(define tiny (exact->inexact (/ 11 1000000)))
(check "known misread" (cadr (same-after-text (list 'n tiny))) tiny)
(for-each
 (lambda (c)
   (check (sprintf "decimal ~a" (car c)) (decimal->number (car c)) (cdr c)))
 '(("0" . 0) ("-7" . -7) ("+3" . 3) ("1.5" . 1.5) ("-.5" . -0.5) ("5." . 5.0)
   ("1e3" . 1000.0) ("2.5E-2" . 0.025) ("1e+2" . 100.0)
   ("0.000000" . 0.0)))
(check "decimal tiny" (decimal->number "0.000011") tiny)
(for-each
 (lambda (bad) (check (sprintf "not a decimal ~s" bad) (decimal->number bad) #f))
 '("" "." "-" "e5" "1e" "1e+" "1.2.3" "1/2" "abc" "1x" "1e400" "1e9999"))
(check "negative zero" (eqv? (decimal->number "-0.0") -0.0) #t)

(let loop ((i 0) (bad 0))
  (if (= i 100000)
      (check "random floats round trip exactly" bad 0)
      (let* ((x (* (- (pseudo-random-real) 0.5)
                   (expt 10.0 (- (pseudo-random-integer 24) 12))))
             (back (cadr (same-after-text (list 'n x)))))
        (loop (+ i 1) (if (eqv? back x) bad (+ bad 1))))))

;; Random trees must survive, and a second write must be byte-identical.
(define (random-atom)
  (case (pseudo-random-integer 6)
    ((0) (pseudo-random-integer 100000))
    ((1) (* (- (pseudo-random-real) 0.5) 1000.0))
    ((2) "text with \"quotes\" and \\ and\nlines")
    ((3) 'some-symbol)
    ((4) (= 0 (pseudo-random-integer 2)))
    (else '())))

(define (random-tree depth)
  (let loop ((i (pseudo-random-integer 7)) (out (list 'node)))
    (if (= i 0)
        (reverse out)
        (loop (- i 1)
              (cons (if (and (> depth 0) (= 0 (pseudo-random-integer 2)))
                        (random-tree (- depth 1))
                        (random-atom))
                    out)))))

(let loop ((i 0) (bad 0))
  (if (= i 500)
      (check "random trees" bad 0)
      (let* ((t (random-tree 5))
             (text (write-sexp-string t))
             (back (read-sexp-string text)))
        (loop (+ i 1)
              (if (and (equal? back t)
                       (string=? (write-sexp-string back) text))
                  bad
                  (+ bad 1))))))

(let ((d (list 'module (list 'name "x") (list 'long (make-string 90 #\y)))))
  (check "over-long values survive" (same-after-text d) d))

;;; --- nodes ----------------------------------------------------------------

(let ((n '(x (a 1) "atom" (b 2) (a 3))))
  (check "value first" (value n 'a) 1)
  (check "value default" (value n 'z 9) 9)
  (check "entries" (entries n 'a) '((a 1) (a 3)))
  (check "set replaces first" (set-entry n 'a 7) '(x (a 7) "atom" (b 2) (a 3)))
  (check "set appends" (set-entry n 'c 8)
         '(x (a 1) "atom" (b 2) (a 3) (c 8)))
  (check "remove" (remove-entries n 'a) '(x "atom" (b 2)))
  (check "input unchanged" n '(x (a 1) "atom" (b 2) (a 3))))

;;; --- modules --------------------------------------------------------------

(define (straight id x0 x1 . to)
  `(straight (id ,id)
             (end (pos ,x0 0.0) (angle 270.0))
             (end (pos ,x1 0.0) (angle 90.0) ,@to)))

(define junction
  (add-track
   (add-joint
    (add-endplate
     (add-endplate
      (add-section
       (set-mss (make-module "Junction" id: "m1" owner: "Dab")
                'crossover)
       (make-section "east"))
      "A" "main" 0.0 12.0 270.0)
     "B" "east" 96.0 12.0 90.0)
    "main" "east")
   "main" (straight 1 0.0 48.0)))

(check "valid module" (document-errors junction) '())
(check "new ids differ" (string=? (new-id) (new-id)) #f)
(check "id length" (string-length (new-id)) 32)
(check "bump" (module-revision (bump-revision junction)) 2)
(check "mss cleared" (value (set-mss junction #f) 'mss #f) #f)

(define (errors-mention name doc text)
  (let ((e (document-errors doc)))
    (if (and (pair? e) (substring-index text (string-intersperse e "|")))
        (pass!)
        (fail! name (sprintf "errors ~s lack ~s" e text)))))

(errors-mention "bad mss" (set-mss junction 'both) "mss must be one of")
(errors-mention "no sections" (remove-entries junction 'section)
                "at least 1 section")
(errors-mention "two names" (add-entry junction '(name "Other"))
                "at most 1 name")
(errors-mention "duplicate section" (add-section junction (make-section "east"))
                "duplicate section name")
(errors-mention "duplicate endplate"
                (add-endplate junction "A" "main" 0.0 0.0 0.0)
                "duplicate endplate name")
(errors-mention "bad endplate section"
                (add-endplate junction "C" "west" 0.0 0.0 0.0)
                "no section named \"west\"")
(errors-mention "bad joint" (add-joint junction "main" "west")
                "joint: no section named")
(errors-mention "duplicate track"
                (add-track junction "east" (straight 1 0.0 1.0))
                "duplicate track id")
(errors-mention "dangling track"
                (add-track junction "east" (straight 2 0.0 1.0 '(to 99)))
                "missing track 99")
(errors-mention "straight needs two ends"
                (add-track junction "main"
                           '(straight (id 5) (end (pos 0.0 0.0) (angle 0.0))))
                "exactly 2 end")
(errors-mention "bad point"
                (add-entry junction
                           '(endplate (name "D") (section "main")
                                      (pos 1.0) (angle 0.0)))
                "pos must be two numbers")

;;; --- saving and loading ---------------------------------------------------

(let ((p (temp "junction.rjm")))
  (save-document p junction)
  (check "round trip" (load-document p) junction)
  (let ((first (file-text p)))
    (save-document p (load-document p))
    (check "stable bytes" (file-text p) first))
  (check "temp removed" (file-exists? (string-append p ".tmp")) #f))

;; The rule that protects newer files from older programs.
(let* ((future
        (add-track
         (add-entry
          (add-entry
           (replace-entries
            junction 'endplate
            (lambda (e) (add-entry e '(tracks 2 (center-offset 0.75)))))
           '(mss-routes "through" "spur"))
          '(unknown-block (deep (deeper "value" 1.5))))
         "main" '(trestle (id 77) (span 12.5))))
       (p (temp "future.rjm")))
  (save-document p future)
  (check "unknown entries kept" (load-document p) future)
  (check "extended known entry kept"
         (value (set-entry (load-document p) 'mss 'crossover 'routes) 'mss)
         'crossover)
  (let ((m (bump-revision (load-document p))))
    (save-document p m)
    (check "unknown survives edit" (value (load-document p) 'mss-routes)
           "through")
    (check "unknown survives edit, in endplate"
           (args (car (module-endplates (load-document p))) 'tracks)
           '(2 (center-offset 0.75)))))

(let ((p (temp "keep.rjm")))
  (save-document p junction)
  (let ((before (file-text p)))
    (check-error "invalid save refused" "mss must be"
                 (lambda () (save-document p (set-mss junction 'both))))
    (check "file untouched" (file-text p) before)
    (let ((q (temp "control.rjm")) (d (set-entry junction 'name "x\x08")))
      (save-document q d)
      (check "a control character saves and loads" (load-document q) d))))

(let ((p (temp "crlf.rjm")))
  (put-text p (string-intersperse
               (string-split (write-sexp-string junction) "\n" #t) "\r\n"))
  (check "CRLF file loads" (load-document p) junction))

(define (load-text name text)
  (lambda ()
    (let ((p (temp name)))
      (put-text p text)
      (load-document p))))

(check-error "newer format" "format 2"
             (load-text "n.rjm" "(module (format-version 2) (anything))"))
(check-error "no version" "no format-version" (load-text "v.rjm" "(module)"))
(check-error "not ours" "not a Railjoiner" (load-text "o.rjm" "(recipe (a 1))"))
(check-error "atom document" "not a Railjoiner" (load-text "a.rjm" "42"))
(check-error "load reports fields" "name"
             (load-text "f.rjm" "(module (format-version 1) (id \"x\"))"))

;;; --- shows ----------------------------------------------------------------

(define yard
  (add-endplate
   (add-endplate (make-module "Yard" id: "m2") "A" "main" 0.0 0.0 270.0)
   "B" "main" 72.0 0.0 90.0))

(define show1
  (layout-connect
   (layout-connect
    (layout-add-module
     (layout-add-module
      (layout-add-module (make-layout "Altoona") junction "j1" 0.0 0.0 0.0)
      yard "y1" 96.0 0.0 0.0)
     yard "y2" 168.0 0.0 0.0)
    "j1" "B" "y1" "A")
   "y1" "B" "y2" "A"))

(check "valid show" (document-errors show1) '())
(check "same module embedded once" (length (layout-modules show1)) 2)
(check "three placements" (length (layout-places show1)) 3)

(let ((p (temp "layout.rjl")))
  (save-document p show1)
  (check "show round trip" (load-document p) show1))

(errors-mention "duplicate instance"
                (layout-add-module show1 yard "y1" 0.0 0.0 0.0)
                "duplicate instance")
(errors-mention "bad connection instance"
                (layout-connect show1 "nope" "A" "y1" "B") "no instance")
(errors-mention "bad connection endplate"
                (layout-connect show1 "j1" "Z" "y2" "B") "no endplate")
(errors-mention "endplate used twice"
                (layout-connect show1 "j1" "B" "y2" "B") "more than once")
(errors-mention "module not embedded"
                (remove-entries show1 'module) "is not embedded")
(errors-mention "invalid embedded module"
                (add-entry show1 (set-mss (make-module "Bad" id: "m3") 'both))
                "mss must be")
(errors-mention "newer embedded module"
                (add-entry show1
                           (set-entry (make-module "New" id: "m4")
                                      'format-version 9))
                "newer Railjoiner")

(check "up to date" (layout-updates show1 (list junction yard)) '())

(let* ((yard2 (bump-revision yard))
       (updates (layout-updates show1 (list junction yard yard2))))
  (check "reports each placement" updates
         '(("y1" "Yard" 1 2) ("y2" "Yard" 1 2)))
  (let-values (((s dropped) (layout-update-module show1 yard2)))
    (check "update keeps connections" dropped '())
    (check "update valid" (document-errors s) '())
    (check "old copy gone" (length (layout-modules s)) 2)
    (check "now current" (layout-updates s (list yard2)) '())))

;; A new revision that loses an endplate must not leave a broken connection.
(let ((smaller (bump-revision (remove-entries yard 'endplate))))
  (let-values (((s dropped) (layout-update-module
                             show1
                             (add-endplate smaller "A" "main" 0.0 0.0 270.0))))
    (check "dropped connection" (length dropped) 1)
    (check "dropped show valid" (document-errors s) '())))

;;; --- format fixtures ------------------------------------------------------
;;; These files pin the on-disk format. If this fails, the format has changed.

(define fixture-dir (or (get-environment-variable "RJ_FIXTURES") "tests/data"))

(for-each
 (lambda (name)
   (let* ((in (string-append fixture-dir "/" name))
          (out (temp name)))
     (save-document out (load-document in))
     (check (string-append "fixture " name) (file-text out) (file-text in))))
 '("sample.rjm" "sample.rjl" "sample.rjv"))

;;; --- XTrackCAD import ------------------------------------------------------

(define (fixture name) (path-under fixture-dir name))
(define (import-doc path)
  (let-values (((d r) (import-xtc path))) d))
(define (import-report path)
  (let-values (((d r) (import-xtc path))) r))
(define (report-value path key) (cdr (assq key (import-report path))))
(define (all-items m)
  (apply append (map cdr (module-sections m))))
(define (find-item m tag id)
  (let ((f (keep (lambda (x) (and (pair? x) (eq? (car x) tag)
                                  (equal? (value x 'id) id)))
                 (all-items m))))
    (and (pair? f) (car f))))
(define (plate-tracks e) (map cadr (entries e 'track)))

(let* ((path (fixture "module.xtc"))
       (m (import-doc path)))
  (check "import valid" (document-errors m) '())
  (check "title" (module-name m) "Test junction")
  (check "subtitle" (value m 'subtitle) "two sections")
  (check "scale" (value m 'scale) "N")
  (check "two sections from the outline" (length (module-sections m)) 2)
  (check "shared edge is a joint" (length (entries m 'joint)) 1)
  (check "open ends become endplates" (length (module-endplates m)) 2)
  (check "connected ends do not"
         (sort (map plate-tracks (module-endplates m))
               (lambda (a b) (< (car a) (car b))))
         '((1) (5)))
  (check "endplates are only proposed"
         (map (lambda (e) (value e 'proposed)) (module-endplates m))
         '(#t #t))
  (let ((t (find-item m 'turnout 2)))
    (check "title fields" (args t 'title) '("Maker" "#6 Left" "T-6"))
    (check "origin" (args t 'origin) '(10.0 12.0))
    (check "turnout paths" (length (entries t 'path)) 2)
    (check "path steps" (args t 'path) '("Normal" 1 2))
    (check "turnout geometry"
           (args t 'geometry)
           '((track-line 0.0 0.0 2.0 0.0)
             (track-arc -18.0 0.0 18.0 170.0 10.0))))
  (let ((c (find-item m 'cornu 5)))
    (check "cornu radius" (value (car (entries c 'end)) 'radius) 28.0)
    (check "straight cornu end" (entry (cadr (entries c 'end)) 'radius) #f)
    (check "cached sub-segments skipped" (length (args c 'geometry)) 1))
  ;; A height set in XTrackCAD is kept as set; the other end's is worked
  ;; out, and with nothing else set the track runs level from it.
  (check "elevation set"
         (args (car (entries (find-item m 'straight 1) 'end)) 'elevation)
         '(1.5 set))
  (check "elevation worked out"
         (args (cadr (entries (find-item m 'straight 1) 'end)) 'elevation) '(1.5))
  (let ((s (find-item m 'signal 7)))
    (check "signal name" (value s 'name) "Home 1")
    (check "signal aspects" (args s 'aspect) '("Clear" "go")))
  (check "text unescaped"
         (args (find-item m 'drawing 6) 'geometry)
         '((text 1.0 2.0 0.0 12.0 "line one\nsays \"hi\"")))
  (check "unknown record kept"
         (args m 'xtc-other)
         '("MYSTERY 1 2 3" "\tDETAIL a b"))
  (check "reported" (report-value path 'unknown-records) '("MYSTERY"))
  (check "unknown segment reported" (report-value path 'unknown-segments)
         '("V9"))
  (check "line ending" (value m 'xtc-line-ending) 'lf)
  (check "source kept exactly"
         (caddr (entry (find-item m 'straight 1) 'xtc-source))
         "\tE4 0.000000 12.000000 270.000000 1 0.000000 0.000000 1.500000 1.500000 0 1 0 1.500000 ")
  (check "source keeps every line"
         (args (find-item m 'straight 3) 'xtc-source)
         '("STRAIGHT 3 0 0 0 0 N 2 0.000000 0.000000"
           "\tT4 2 12.000000 12.000000 270.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000 "
           "\tE4 40.000000 12.000000 90.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000 "
           "\tEND$SEGS"))
  (let ((p (temp "imported.rjm")))
    (save-document p m)
    (check "imported round trip" (load-document p) m)))

;; The same file written on Windows, with one Latin-1 byte, must still import.
(let* ((text (file-text (fixture "module.xtc")))
       (p (temp "windows.xtc"))
       (lines (string-split text "\n" #t)))
  (put-text p (string-intersperse lines "\r\n"))
  (let ((m (import-doc p)))
    (check "CRLF import" (value m 'xtc-line-ending) 'crlf)
    (check "CRLF same sections" (length (module-sections m)) 2)
    (check "CRLF source has no CR"
           (substring-index "\r"
                            (cadr (entry (find-item m 'straight 1) 'xtc-source)))
           #f))
  (put-text p "VERSION 12 5.2.0\nTITLE1 caf\xe9\nEND$TRACKS\n")
  (let-values (((m r) (import-xtc p)))
    (check "Latin-1 recoded" (module-name m) "caf\xc3\xa9")
    (check "recoding reported" (cdr (assq 'recoded r)) #t)))

;; Exported back to XTrackCAD, an unedited module is the file it came from;
;; edited, only what changed is written afresh.
(let* ((path (fixture "module.xtc"))
       (lines (lambda (p) (call-with-input-file p read-lines)))
       (m (import-doc path))
       (out (temp "back.xtc"))
       (starts (lambda (prefix l) (keep (lambda (x) (and (>= (string-length x) (string-length prefix))
                                                        (string=? prefix (substring x 0 (string-length prefix)))))
                                        l))))
  (export-module-xtc m out)
  (check "unedited module exports unchanged" (lines out) (lines path))
  (let* ((cut (module->xtc (delete-many m '((track 3))))))
    (check "a deleted track is not written" (starts "STRAIGHT 3 " cut) '())
    (check "the end that met it is open"
           (and (member "\tE4 12.000000 12.000000 90.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000 " cut) #t) #t)
    (check "the turnout keeps its own lines but that one"
           (let* ((from (lambda (l) (let loop ((l l)) (if (string=? (car l) "TURNOUT  2 0 0 0 0 N 2 10.000000 12.000000 0 0.000000 \"Maker\t#6 Left\tT-6\"") l (loop (cdr l))))))
                  (a (from cut)) (b (from (lines path))))
             (let loop ((a a) (b b) (n 0))
               (cond ((string=? (car b) "\tEND$SEGS") (and (string=? (car a) "\tEND$SEGS") n))
                     ((string=? (car a) (car b)) (loop (cdr a) (cdr b) n))
                     (else (loop (cdr a) (cdr b) (+ n 1))))))
           1)
    (check "the rest as it was" (and (member "MYSTERY 1 2 3" cut) (member "\tDETAIL a b" cut) #t) #t))
  (let* ((on (add-flex m (list (cons "id" 3) (cons "end" 1)) (list (cons "x" 60.0) (cons "y" 16.0))))
         (l (module->xtc on)))
    (check "an imported track joined by flex keeps its lines" (and (entry (find-track on 3) 'xtc-source) #t) #t)
    (check "and links to it"
           (and (member "\tT4 9 40.000000 12.000000 90.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000 " l) #t) #t))
  (check "renamed, retitled"
         (and (member "TITLE1 Junction" (module->xtc (set-module-text m 'name "Junction"))) #t) #t))
(let* ((m (new-module "Drawn" 48.0 24.0))
       (t (add-line m '(-4.0 12.0 0.0) '(30.0 12.0 0.0) #t))
       (l (module->xtc t))
       (xti (module->xtc t #t))
       (starts (lambda (prefix l) (keep (lambda (x) (and (>= (string-length x) (string-length prefix))
                                                        (string=? prefix (substring x 0 (string-length prefix)))))
                                        l))))
  (check "a new module's header" (list (car l) (cadr l) (caddr l) (cadddr l)) '("#Railjoiner: module Drawn" "" "VERSION 12 5.2.0" "TITLE1 Drawn"))
  (check "its track" (length (starts "STRAIGHT " l)) 1)
  (check "its outline as table edges" (> (length (starts "\tQ3 " l)) 3) #t)
  (check "moved clear of negative coordinates"
         (and (member "\tE4 0.000000 12.000000 270.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000 " l) #t) #t)
  (check "an .xti has no title, scale or layers"
         (append (starts "TITLE" xti) (starts "SCALE" xti) (starts "LAYERS" xti)) '())
  (check "an .xti ends as a file does" (last-of xti) "END$TRACKS"))

;; An .xti has no header and may have no outline at all.
(let* ((p (temp "no-outline.xti")))
  (put-text p (string-append
               "VERSION 12 5.2.0\n"
               "STRAIGHT 1 0 0 0 0 N 2 0.0 0.0\n"
               "\tE4 0.0 0.0 270.0 0 0.0 0.0 0.0 0.0 0 0 0 0.0\n"
               "\tE4 9.0 0.0 90.0 0 0.0 0.0 0.0 0.0 0 0 0 0.0\n"
               "\tEND$SEGS\nEND$TRACKS\n"))
  (let ((m (import-doc p)))
    (check "name from file" (module-name m) "no-outline")
    (check "one section" (length (module-sections m)) 1)
    (check "no outline" (entry (car (module-sections m)) 'outline) #f)
    (check "few open ends proposed" (length (module-endplates m)) 2)))

(let* ((path (fixture "layout.xtc"))
       (s (import-doc path)))
  (check "layout valid" (document-errors s) '())
  (check "module layers make a show" (node-tag s) 'layout)
  (check "layout name" (value s 'name) "Test layout")
  (check "one module per layer" (length (layout-modules s)) 2)
  (check "names from layers"
         (map module-name (layout-modules s)) '("four-a" "four-b"))
  (check "connection recovered" (append (args (car (layout-connections s)) 'from)
                 (args (car (layout-connections s)) 'to))
         (list "four-a" "B" "four-b" "A"))
  (check "only one connection" (length (layout-connections s)) 1))

;; A loop's benchwork: a ring cut into four by lines across it, around a hole.
;; The line on the right runs 0.4 in past the ring's outer edge, as hand-drawn
;; lines do, and still cuts the ring; the hole is no section.
(let* ((p (temp "ring.xtc"))
       (q3 (lambda (x0 y0 x1 y1)
             (sprintf "\tQ3 0 0.125000 ~a ~a 0 ~a ~a 0\n" x0 y0 x1 y1))))
  (put-text p (string-append
               "DRAW 1 0 0 0 0 0.000000 0.000000 0 0.000000\n"
               (q3 0 0 60 0) (q3 60 0 60 60) (q3 60 60 0 60) (q3 0 60 0 0)
               (q3 20 20 40 20) (q3 40 20 40 40) (q3 40 40 20 40) (q3 20 40 20 20)
               (q3 30 40 30 60) (q3 30 0 30 20) (q3 0 30 20 30) (q3 40 30 60.4 30)
               "\tEND$SEGS\n"))
  (let ((m (import-doc p)))
    (check "a ring in four" (length (module-sections m)) 4)
    (check "two pieces there"
           (not (equal? (keep (lambda (sec) (point-in-polygon? '(50.0 15.0) (args sec 'outline))) (module-sections m))
                        (keep (lambda (sec) (point-in-polygon? '(50.0 45.0) (args sec 'outline))) (module-sections m))))
           #t)
    (check "and no hole"
           (keep (lambda (sec) (point-in-polygon? '(30.0 30.0) (args sec 'outline)))
                 (module-sections m))
           '())))

;; A small drawing across a joint, such as a bridge over the track where the
;; benchwork is cut, is no benchwork: lines under a foot across, crossing the
;; joint. Mt Utley's loop has one, with a corner within a snap of the joint.
(let* ((p (temp "detail.xtc"))
       (q3 (lambda (x0 y0 x1 y1)
             (sprintf "\tQ3 0 0.125000 ~a ~a 0 ~a ~a 0\n" x0 y0 x1 y1))))
  (put-text p (string-append
               "DRAW 1 0 0 0 0 0.000000 0.000000 0 0.000000\n"
               (q3 0 0 60 0) (q3 60 0 60 30) (q3 60 30 0 30) (q3 0 30 0 0)
               (q3 30 0 30 30)
               (q3 25 14 35 14) (q3 25 16 35 16)
               (q3 26 14 28 16) (q3 28 16 29.8 14) (q3 29.8 14 32 16) (q3 32 16 34 14)
               "\tEND$SEGS\n"))
  (let ((m (import-doc p)))
    (check "a detail across a joint leaves both sections" (length (module-sections m)) 2)))

;; A corner of one outline poking across another's edge, its line passing
;; within a snap of the other's corner, as Oil Loop's do once exported: the
;; lines meet where they cross, the sliver between them is no section, and
;; both sections are found.
(let* ((p (temp "poke.xtc"))
       (q3 (lambda (x0 y0 x1 y1)
             (sprintf "\tQ3 0 0.125000 ~a ~a 0 ~a ~a 0\n" x0 y0 x1 y1))))
  (put-text p (string-append
               "DRAW 1 0 0 0 0 0.000000 0.000000 0 0.000000\n"
               (q3 0 0 30 0) (q3 30 0 30 30) (q3 30 30 0 30) (q3 0 30 0 0)
               "\tEND$SEGS\n"
               "DRAW 2 0 0 0 0 0.000000 0.000000 0 0.000000\n"
               (q3 40 39.5 29.5 29.5) (q3 29.5 29.5 25 35) (q3 25 35 25 45) (q3 25 45 40 45)
               (q3 40 45 40 39.5)
               "\tEND$SEGS\n"))
  (let* ((m (import-doc p))
         (in (lambda (pt) (length (keep (lambda (sec) (point-in-polygon? pt (args sec 'outline)))
                                        (module-sections m))))))
    (check "a poking corner leaves both sections" (length (module-sections m)) 2)
    (check "each where it was" (list (in '(10.0 10.0)) (in '(32.0 42.0))) '(1 1))))

(check-error "unterminated record" "has no END$SEGS"
             (lambda ()
               (let ((p (temp "cut.xtc")))
                 (put-text p "DRAW 1 0 0 0 0 0.0 0.0 0 0.0\n\tQ3 0 0.1 0 0 0 1 1 0\n")
                 (import-xtc p))))
(check-error "bad number" "expected a number"
             (lambda ()
               (let ((p (temp "num.xtc")))
                 (put-text p (string-append
                              "CURVE 1 0 0 0 0 N 2 x 1.0 0 2.0 0 0.0 0.0\n"
                              "\tEND$SEGS\n"))
                 (import-xtc p))))

;;; --- JSON -------------------------------------------------------------------

(check "json read"
       (json-read "[\"a\\n\", 1, 2.5, true, false, null, {\"k\": [1]}, []]")
       (list "a\n" 1 2.5 #t #f 'null (list (cons "k" (list 1))) '()))
(check "json unicode" (json-read "\"\\u00b0\"") "\xc2\xb0")
(check "json pair" (json-read "\"\\ud83d\\ude00\"") "\xf0\x9f\x98\x80")
(check "json write"
       (json-write (list (cons "a" (vector 1 2.5 "x\"y")) (cons "b" #f)))
       "{\"a\":[1,2.5,\"x\\\"y\"],\"b\":false}")
(check "json empty array" (json-write (vector)) "[]")
(check "json empty object" (json-write '()) "{}")
(check "json short decimals" (json-write (vector 1.23456789 5.0)) "[1.2346,5]")
(check-error "json garbage" "bad JSON" (lambda () (json-read "[1,")))
(check-error "json trailing" "bad JSON" (lambda () (json-read "1 2")))

;;; --- Free-moN checks ------------------------------------------------------

;; A 48 by 24 in module with one track end to end, which meets the standard.
(define (flat-track id x0 x1 y . to)
  `(straight (id ,id)
             (end (pos ,x0 ,y) (angle 270.0) ,@(if (pair? to) (list `(to ,(car to))) '()))
             (end (pos ,x1 ,y) (angle 90.0)
                  ,@(if (and (pair? to) (pair? (cdr to)))
                        (list `(to ,(cadr to)))
                        '()))))

(define (good-module . tweak)
  (add-endplate
   (add-endplate
    (make-module
     "Good" id: "g1"
     sections: (list (make-section
                      "main"
                      '(outline (0.0 0.0) (48.0 0.0) (48.0 24.0) (0.0 24.0))
                      (flat-track 1 0.0 48.0 12.0))))
    "A" "main" 0.0 12.0 270.0)
   "B" "main" 48.0 12.0 90.0))

(define (with-track m)
  (replace-entries m 'endplate (lambda (e) (add-entry e '(track 1)))))

(define (issue-texts m level)
  (map caddr (keep (lambda (i) (eq? (car i) level)) (module-issues m))))

(define (has-issue? m level text)
  (pair? (keep (lambda (t) (substring-index text t)) (issue-texts m level))))

(check "good module passes" (issue-texts (with-track (good-module)) 'issue) '())
(check "no recommendations either"
       (issue-texts (with-track (good-module)) 'suggestion) '())
(check "no track at endplate"
       (has-issue? (good-module) 'issue "No track crosses") #t)

(define (with-outline m pts)
  (replace-entries m 'section
                   (lambda (s) (set-entry s 'outline (car pts) (cadr pts)
                                          (caddr pts) (cadddr pts)))))

(check "narrow endplate"
       (has-issue? (with-outline (with-track (good-module))
                                 '((0.0 6.0) (48.0 6.0) (48.0 16.0) (0.0 16.0)))
                   'issue "at least 12 in")
       #t)
(check "exactly 12 in is allowed"
       (has-issue? (with-outline (with-track (good-module))
                                 '((0.0 6.0) (48.0 6.0) (48.0 18.0) (0.0 18.0)))
                   'issue "at least 12 in")
       #f)
(check "too near fascia"
       (has-issue? (with-outline (with-track (good-module))
                                 '((0.0 9.0) (48.0 9.0) (48.0 30.0) (0.0 30.0)))
                   'issue "4 in from the fascia")
       #t)
;; The standard no longer asks for single track at the endplate's centre.
(let ((off (with-outline (with-track (good-module))
                         '((0.0 6.0) (48.0 6.0) (48.0 30.0) (0.0 30.0)))))
  (check "off center is nothing to mention"
         (append (issue-texts off 'issue) (issue-texts off 'suggestion)) '()))

(let* ((square (with-track (good-module)))
       (skew (lambda (m)
               (replace-entries
                m 'section
                (lambda (s)
                  (set-entry s 'outline '(0.0 0.0) '(48.0 0.0) '(48.0 24.0)
                             '(6.0 24.0)))))))
  (check "skewed endplate"
         (has-issue? (skew square) 'issue "square to the endplate") #t))

(define (curved-near-end length)
  ;; Straight of this length, then a curve, so the run from A is short.
  (add-endplate
   (make-module
    "Short" id: "s1"
    sections:
    (list (make-section
           "main"
           '(outline (0.0 0.0) (48.0 0.0) (48.0 24.0) (0.0 24.0))
           (flat-track 1 0.0 length 12.0 #f)
           `(straight (id 2)
                      (end (pos ,length 12.0) (angle 270.0))
                      (end (pos 40.0 20.0) (angle 80.0))))))
   "A" "main" 0.0 12.0 270.0))

(define (plate-track m) (replace-entries m 'endplate
                                         (lambda (e) (add-entry e '(track 1)))))
(define (linked m)
  (replace-entries
   m 'section
   (lambda (s)
     (replace-entries
      s 'straight
      (lambda (t)
        (if (= (value t 'id) 1)
            (let ((n 0))
              (replace-entries
               t 'end
               (lambda (e)
                 (set! n (+ n 1))
                 (if (= n 2) (add-entry (remove-entries e 'to) '(to 2)) e))))
            t))))))

(check "short straight run"
       (has-issue? (plate-track (linked (curved-near-end 3.0)))
                   'issue "4 in of straight")
       #t)
(check "long enough straight run"
       (has-issue? (plate-track (linked (curved-near-end 4.5)))
                   'issue "4 in of straight")
       #f)

;; A turnout's through route counts as straight; its diverging route does not.
(define (through-turnout entry-end)
  (plate-track
   (add-endplate
    (make-module
     "Turnout" id: "t1"
     sections:
     (list (make-section
            "main"
            '(outline (0.0 0.0) (48.0 0.0) (48.0 24.0) (0.0 24.0))
            `(straight (id 1)
                       (end (pos 0.0 12.0) (angle 270.0))
                       (end (pos 2.0 12.0) (angle 90.0) (to 2)))
            `(turnout (id 2) (title "M" "#6" "T") (origin 2.0 12.0) (angle 0.0)
                      (end (pos 2.0 12.0) (angle 270.0) (to 1))
                      (end (pos 8.0 12.5) (angle 80.0))
                      ,@(if entry-end
                            `((end (pos 8.0 12.0) (angle 90.0)))
                            '())))))
    "A" "main" 0.0 12.0 270.0)))

(check "turnout through route is straight"
       (has-issue? (through-turnout #t) 'issue "4 in of straight") #f)
(check "diverging route alone is not"
       (has-issue? (through-turnout #f) 'issue "4 in of straight") #t)

(define (double-module gap)
  (let ((m (make-module
            "Double" id: "d1"
            sections:
            (list (make-section
                   "main"
                   '(outline (0.0 0.0) (48.0 0.0) (48.0 24.0) (0.0 24.0))
                   (flat-track 1 0.0 48.0 12.0)
                   (flat-track 2 0.0 48.0 (+ 12.0 gap)))))))
    (add-entry m `(endplate (name "A") (section "main")
                            (pos 0.0 ,(+ 12.0 (/ gap 2.0))) (angle 270.0)
                            (track 1) (track 2)))))

(check "double track spacing"
       (has-issue? (double-module 1.125) 'issue "1.125 in double") #f)
(check "wrong double track spacing"
       (has-issue? (double-module 1.5) 'issue "1.125 in double") #t)

(check "tight curve is a note"
       (has-issue? (add-track (good-module) "main"
                              '(curve (id 9) (center 10.0 10.0) (radius 18.0)
                                      (end (pos 0.0 0.0) (angle 0.0))
                                      (end (pos 1.0 0.0) (angle 0.0))))
                   'note "under 22 in")
       #t)
(check "proposed is noted"
       (has-issue? (add-entry (remove-entries (with-track (good-module)) 'endplate)
                              '(endplate (name "A") (section "main")
                                         (pos 0.0 12.0) (angle 270.0)
                                         (track 1) (proposed #t)))
                   'note "please confirm")
       #t)
(check "other standards are not judged"
       (issue-texts (set-entry (good-module) 'standard 'free-mo) 'issue) '())

;;; --- editing --------------------------------------------------------------

(define (cornu-module)
  (add-entry
   (make-module
    "Curve" id: "c1"
    sections:
    (list (make-section
           "main"
           '(outline (0.0 0.0) (96.0 0.0) (96.0 48.0) (0.0 48.0))
           '(cornu (id 1)
                   (end (pos 0.0 24.0) (angle 270.0))
                   (end (pos 72.0 30.0) (angle 75.0) (radius 40.0)
                        (center 33.4 40.4))
                   (xtc-source "CORNU 1")))))
   '(endplate (name "B") (section "main") (pos 72.0 30.0) (angle 75.0)
              (track 1))))

(let* ((m (cornu-module))
       (moved (move-cornu-end m 1 1 74.0 33.0))
       (t (find-track moved 1))
       (e (cadr (entries t 'end))))
  (check "end moved" (args e 'pos) '(74.0 33.0))
  (check "centre moved with it" (args e 'center) '(35.4 43.4))
  (check "edit drops source lines" (entry t 'xtc-source) #f)
  (check "geometry replaced" (car (value t 'geometry)) 'track-polyline)
  (check "endplate follows" (args (car (module-endplates moved)) 'pos)
         '(74.0 33.0))
  (check "other end kept" (args (car (entries t 'end)) 'pos) '(0.0 24.0))
  (let* ((pts (cdr (value t 'geometry)))
         (first (car pts)) (last (car (reverse pts))))
    (check "curve starts at end 0"
           (< (dist first '(0.0 24.0)) 0.01) #t)
    (check "curve reaches the moved end"
           (< (dist last '(74.0 33.0)) 0.01) #t))
  (check "edited module valid" (document-errors moved) '())
  (check "original unchanged" (args (cadr (entries (find-track m 1) 'end)) 'pos)
         '(72.0 30.0)))

(check-error "connected ends stay" "is connected"
             (lambda ()
               (let ((m (add-track
                         (add-track (make-module "x" id: "x") "main"
                                    '(cornu (id 1)
                                            (end (pos 0.0 0.0) (angle 270.0) (to 2))
                                            (end (pos 9.0 0.0) (angle 90.0))))
                         "main" (flat-track 2 -5.0 0.0 0.0))))
                 (move-cornu-end m 1 0 1.0 1.0))))
(check-error "only cornu moves" "not a Cornu"
             (lambda () (move-cornu-end (with-track (good-module)) 1 0 1.0 1.0)))
(check-error "missing track" "no track"
             (lambda () (find-track (cornu-module) 42)))

(let* ((m (with-track (good-module)))
       (open (open-ends m)))
  (check "open ends" (length open) 2)
  (check-error "duplicate endplate name" "already"
               (lambda () (rename-endplate m "A" "B")))
  (check-error "empty endplate name" "needs a name"
               (lambda () (rename-endplate m "A" "")))
  (check "rename to itself" (document-errors (rename-endplate m "A" "A")) '())
  (check "delete" (length (module-endplates (delete-endplate m "A"))) 1)
  (check "add takes next free name"
         (value (car (reverse (module-endplates
                               (add-endplate-at (delete-endplate m "A") 1 0))))
                'name)
         "A"))

;;; --- sketch solver ----------------------------------------------------------

(define (near? a b) (< (abs (- a b)) 1e-5))
(define (pt points id) (assv id points))
(define (px points id) (cadr (pt points id)))
(define (py points id) (caddr (pt points id)))
(define (solved points cs . heavy)
  (let ((r (sketch-solve points cs (if (pair? heavy) (car heavy) '()))))
    (unless (< (cdr r) 1e-6) (fail! "solver" (sprintf "residual ~a" (cdr r))))
    (car r)))
(define (dof points cs) (cdr (assq 'dof (sketch-analyze points cs))))

(let ((pts '((1 0.0 0.0) (2 10.0 1.0))))
  (let ((r (solved pts '((constraint 1 horizontal 1 2)))))
    (check "horizontal meets" (near? (py r 1) (py r 2)) #t)
    (check "horizontal keeps x" (px r 2) 10.0))
  (let ((r (solved pts '((constraint 1 vertical 1 2)))))
    (check "vertical meets" (near? (px r 1) (px r 2)) #t))
  (let ((r (solved pts '((constraint 1 length 1 2 20.0)))))
    (check "length" (near? (dist (cdr (pt r 1)) (cdr (pt r 2))) 20.0) #t))
  (let ((r (solved pts '((constraint 1 coincident 1 2)))))
    (check "coincident" (near? (px r 1) (px r 2)) #t))
  (let ((r (solved pts '((constraint 1 fixed 1 5.0 6.0)))))
    (check "fixed" (and (near? (px r 1) 5.0) (near? (py r 1) 6.0)) #t)
    (check "fixed leaves the other point" (px r 2) 10.0)))

(let* ((pts '((1 0.0 0.0) (2 10.0 0.0) (3 9.0 7.0) (4 0.0 5.0)))
       (edges (lambda (kind v)
                (append (list 'constraint 1 kind 1 2 3 4) v))))
  (let ((r (solved pts (list (edges 'parallel '())))))
    (check "parallel"
           (near? (measure 'angle '(1 2 3 4)
                           (lambda (id) (cons (px r id) (py r id))))
                  (measure 'angle '(1 2 3 4)
                           (lambda (id) (cons (px r id) (py r id)))))
           #t)
    (check "parallel residual" (< (sketch-residual r (list (edges 'parallel '()))) 1e-6) #t))
  (let ((r (solved pts (list (edges 'perpendicular '())))))
    (check "perpendicular"
           (< (sketch-residual r (list (edges 'perpendicular '()))) 1e-6) #t))
  (let ((r (solved pts (list (edges 'equal '())))))
    (check "equal"
           (near? (dist (cdr (pt r 1)) (cdr (pt r 2)))
                  (dist (cdr (pt r 3)) (cdr (pt r 4))))
           #t))
  (let ((r (solved pts (list (edges 'angle '(30.0))))))
    (check "angle"
           (near? (abs (measure 'angle '(1 2 3 4)
                                (lambda (id) (cons (px r id) (py r id)))))
                  30.0)
           #t)))

(let* ((pts '((1 0.0 0.0) (2 10.0 0.0) (3 3.0 2.0)))
       (r (solved pts '((constraint 1 on-line 3 1 2)))))
  (check "on line" (< (sketch-residual r '((constraint 1 on-line 3 1 2))) 1e-6) #t)
  (let ((m (solved pts '((constraint 1 midpoint 3 1 2)))))
    (check "midpoint"
           (and (near? (px m 3) (/ (+ (px m 1) (px m 2)) 2.0))
                (near? (py m 3) (/ (+ (py m 1) (py m 2)) 2.0)))
           #t))
  (let ((d (solved pts '((constraint 1 distance 3 1 2 4.0)))))
    (check "distance from line"
           (near? (measure 'distance '(3 1 2)
                           (lambda (id) (cons (px d id) (py d id))))
                  4.0)
           #t)))

;; A rectangle: fully constrained, and a dimension drives it.
(define rect-points '((1 0.0 0.0) (2 48.0 0.0) (3 48.0 24.0) (4 0.0 24.0)))
(define rect-constraints
  '((constraint 1 fixed 1 0.0 0.0)
    (constraint 2 horizontal 1 2)
    (constraint 3 vertical 2 3)
    (constraint 4 horizontal 3 4)
    (constraint 5 vertical 4 1)
    (constraint 6 length 1 2 48.0)
    (constraint 7 length 2 3 24.0)))

(check "free points" (dof rect-points '()) 8)
(check "rectangle is fully constrained" (dof rect-points rect-constraints) 0)
(check "all points determined"
       (cdr (assq 'determined (sketch-analyze rect-points rect-constraints)))
       '(1 2 3 4))
(check "no redundancy"
       (cdr (assq 'dependent (sketch-analyze rect-points rect-constraints))) '())

(let* ((looser (keep (lambda (c) (not (= (cadr c) 7))) rect-constraints))
       (a (sketch-analyze rect-points looser)))
  (check "one freedom left" (cdr (assq 'dof a)) 1)
  (check "only the fixed side is determined" (cdr (assq 'determined a)) '(1 2)))

(let* ((wider (map (lambda (c) (if (= (cadr c) 6)
                                   '(constraint 6 length 1 2 72.0)
                                   c))
                   rect-constraints))
       (r (solved rect-points wider)))
  (check "dimension drives far corner" (near? (px r 2) 72.0) #t)
  (check "and the corner above it" (near? (px r 3) 72.0) #t)
  (check "and keeps it square" (near? (py r 3) 24.0) #t))

(let* ((extra (append rect-constraints '((constraint 8 horizontal 2 1))))
       (dep (cdr (assq 'dependent (sketch-analyze rect-points extra)))))
  (check "redundant constraint found" (length dep) 1)
  (check "redundant names the culprits"
         (and (memv 8 (car dep)) (memv 2 (car dep)) #t) #t))

(let ((r (sketch-solve rect-points
                       (append rect-constraints
                               '((constraint 8 length 1 2 60.0))))))
  (check "conflict is reported" (> (cdr r) 1e-3) #t))

;; Unconstrained points must not jump.
(let* ((pts '((1 0.0 0.0) (2 10.0 1.0) (3 50.0 50.0)))
       (r (solved pts '((constraint 1 horizontal 1 2)))))
  (check "free point stays" (cdr (pt r 3)) '(50.0 50.0)))

;; A heavy point keeps its place and the rest gives way.
(let* ((pts '((1 0.0 0.0) (2 10.0 3.0)))
       (r (solved pts '((constraint 1 horizontal 1 2)) '(2))))
  (check "heavy point holds" (near? (py r 2) 3.0) #t))

(check "unknown kinds pass through"
       (sketch-residual rect-points
                        '((constraint 9 from-the-future 1 2 3))) 0.0)

;;; --- sketch in a module -----------------------------------------------------

(define (sketch-entries m) (entries (entry m 'sketch) 'constraint))
(define (delete-constraint* m) m)
(define (constraint-of m id)
  (car (keep (lambda (c) (= (cadr c) id)) (sketch-entries m))))
(define (dof-of m) (cdr (assq 'dof (cadddr (sketch-summary m)))))

(let ((m (new-module "Drive" 48.0 24.0)))
  (check "new module fully constrained" (dof-of m) 0)
  (check "new module valid in sketch form" (document-errors m) '())
  (let ((wide (set-dimension m 6 72.0)))
    (check "width drives the outline"
           (args (car (module-sections wide)) 'outline)
           '((0.0 0.0) (72.0 0.0) (72.0 24.0) (0.0 24.0)))
    (check "constraint stores the size" (cadddr (cddr (constraint-of wide 6))) 72.0))
  (check-error "bad length" "must be positive"
               (lambda () (set-dimension m 6 -3.0)))
  (check-error "no such constraint" "no constraint"
               (lambda () (set-dimension m 42 3.0)))
  (check-error "not a dimension" "no dimension"
               (lambda () (set-dimension m 2 3.0)))
  (check-error "redundant refused" "already follows from"
               (lambda () (add-constraint m 'horizontal '(2 1))))
  (check-error "conflict refused" "cannot be met with: length"
               (lambda () (add-constraint m 'length '(1 2) 60.0)))
  (check-error "unknown kind" "unknown constraint"
               (lambda () (add-constraint m 'gizmo '(1 2))))
  (check-error "wrong point count" "needs 4 points"
               (lambda () (add-constraint m 'parallel '(1 2))))
  (check-error "missing point" "no point"
               (lambda () (add-constraint m 'horizontal '(1 99))))
  (let ((free (delete-constraint m 7)))
    (check "deleting frees it" (dof-of free) 1)
    (let ((back (add-constraint free 'length '(2 3))))
      (check "dimension takes current size"
             (constraint-value (car (reverse (sketch-entries back)))) 24.0)
      (check "and closes the freedom" (dof-of back) 0))
    (let ((set (add-constraint free 'length '(2 3) 30.0)))
      (check "dimension with a value"
             (cadr (caddr (args (car (module-sections set)) 'outline))) 30.0))))

;; A corner under constraints moves only as they allow.
(let* ((m (delete-constraint (new-module "Drag" 48.0 24.0) 7))
       (moved (move-sketch-point m 3 60.0 30.0))
       (o (args (car (module-sections moved)) 'outline)))
  (check "width dimension holds" (near? (car (cadr o)) 48.0) #t)
  (check "depth followed the mouse" (near? (cadr (caddr o)) 30.0) #t)
  (check "stays square" (near? (car (caddr o)) 48.0) #t)
  (check "corner above follows" (near? (cadr (cadddr o)) 30.0) #t))

(let ((m (new-module "Locked" 48.0 24.0)))
  (check "fully constrained stays put"
         (args (car (module-sections (move-sketch-point m 3 60.0 30.0))) 'outline)
         (args (car (module-sections m)) 'outline)))

;; Endplates follow their section's new name.
(let ((m (rename-section (load-document (fixture "sample.rjm")) "east" "Lakeside")))
  (check "endplate follows a renamed section"
         (map (lambda (e) (value e 'section)) (module-endplates m)) '("main" "Lakeside"))
  (check "renamed valid" (document-errors m) '()))

;; A driven dimension measures and holds nothing. One the sketch already sets
;; comes in driven rather than being refused.
(let* ((m (new-module "Measure" 48.0 24.0))
       (r (add-dimension m 'length '(1 3)))
       (d (car (reverse (sketch-entries (car r)))))
       (id (cadr d)))
  (check "settled dimension comes in driven" (cdr r) #t)
  (check "driven is marked" (driven? d) #t)
  (check "it measures" (near? (constraint-value d) (sqrt (+ (* 48.0 48.0) (* 24.0 24.0)))) #t)
  (check "it holds nothing" (dof-of (car r)) 0)
  (check "a free one drives" (cdr (add-dimension (delete-constraint m 7) 'length '(2 3))) #f)
  (let ((wide (set-dimension (car r) 6 72.0)))
    (check "driven follows the sketch"
           (near? (constraint-value (constraint-of wide id)) (sqrt (+ (* 72.0 72.0) (* 24.0 24.0))))
           #t)
    (check "and stays driven" (driven? (constraint-of wide id)) #t))
  (check-error "driven is not set" "only measures"
               (lambda () (set-dimension (car r) id 50.0)))
  (check-error "driving again must add something" "already follows from"
               (lambda () (set-driven (car r) id #f)))
  (let ((loose (set-driven m 7 #t)))
    (check "made driven frees it" (dof-of loose) 1)
    (check "made driven keeps its value" (constraint-value (constraint-of loose 7)) 24.0)
    (let ((back (set-driven (move-sketch-point loose 3 48.0 30.0) 7 #f)))
      (check "driving again at its size" (near? (constraint-value (constraint-of back 7)) 30.0) #t)
      (check "keeps its id and place" (map cadr (sketch-entries back)) (map cadr (sketch-entries m)))
      (check "and holds again" (dof-of back) 0)))
  (let ((p (temp "driven.rjm")))
    (save-document p (car r))
    (check "driven saved and loaded" (driven? (constraint-of (load-document p) id)) #t)))

;; Imported modules gain a sketch on first use, sharing corners.
(let* ((m (import-doc (fixture "module.xtc")))
       (s (ensure-sketch m)))
  (check "imported sketch valid" (document-errors s) '())
  (check "sections share points"
         (let ((a (args (car (module-sections s)) 'corners))
               (b (args (cadr (module-sections s)) 'corners)))
           (> (length (keep (lambda (x) (memv x b)) a)) 1))
         #t)
  (check "outlines keep their shape"
         (map (lambda (x) (args x 'outline)) (module-sections s))
         (map (lambda (x) (args x 'outline)) (module-sections m)))
  (let* ((h (add-constraint s 'horizontal '(1 2)))
         (p (make-pathname temp-dir "sketch.rjm")))
    (save-document p h)
    (check "sketch round trip" (load-document p) h)))

;; Imported track brought into the sketch on command.
(let* ((m (import-doc (fixture "module.xtc")))
       (a (adopt-track m))
       (sk (entry a 'sketch))
       (items (apply append (map (lambda (s) (keep (lambda (x) (and (pair? x) (memq (car x) '(straight curve cornu bezier turnout))))
                                        (cdr s)))
                      (module-sections a)))))
  (check "imported track before" (length (imported-track m)) 4)
  (check "no imported track after" (imported-track a) '())
  (check "adopted valid" (document-errors a) '())
  (check "turnout shape becomes lines and an arc"
         (list (length (keep (lambda (l) (memq 'track (cdddr l))) (map cdr (entries sk 'line))))
               (length (entries sk 'arc)) (length (entries sk 'cornu)))
         '(3 1 1))
  (check "pieces in line held so" (map (lambda (c) (list-ref c 2)) (entries sk (quote constraint))) '(parallel tangent parallel on-line height))
  ;; XTrackCAD's height set at the straight's far end, now set in the sketch.
  (check "a height set comes in set"
         (map (lambda (c) (list-ref c 4)) (keep (lambda (c) (eq? (list-ref c 2) 'height)) (entries sk 'constraint)))
         '(1.5))
  (check "a Cornu curve keeps its free ends" (and (entry (cdr (car (entries sk 'cornu))) 'free-b) #t) #t)
  (check "items mirror the sketch" (map (lambda (x) (and (entry x 'sketch) (not (entry x 'xtc-source)))) items)
         (map (lambda (x) #t) items))
  (check "endplates on points" (map (lambda (p) (args p 'point)) (module-endplates a)) '((7) (13)))
  (check "nothing left to bring in"
         (handle-exceptions e (rj-error? e) (adopt-track a) #f) #t))

(let ((m (add-entry (new-module "Later" 48.0 24.0) '(note "keep"))))
  (let* ((with-unknown
          (replace-entries
           m 'sketch
           (lambda (s) (add-entry (add-entry s '(constraint 50 gizmo 1 2 3))
                                  '(future-entity "x")))))
         (edited (set-dimension with-unknown 6 60.0)))
    (check "unknown constraint survives"
           (and (member '(constraint 50 gizmo 1 2 3) (entry edited 'sketch)) #t) #t)
    (check "unknown sketch entry survives"
           (args (entry edited 'sketch) 'future-entity) '("x"))))

;;; --- building a module from nothing -----------------------------------------

(define (point x y) (list (cons "x" x) (cons "y" y)))
(define (open-end id end) (list (cons "id" id) (cons "end" end)))
(define (track-ends m id) (entries (find-track m id) 'end))

(define (cornu-length-of m id)
  (let loop ((p (cdr (value (find-track m id) 'geometry))) (d 0.0))
    (if (or (null? p) (null? (cdr p)))
        d
        (loop (cdr p) (+ d (dist (car p) (cadr p)))))))


(let* ((blank (new-module "Fresh" 48.0 24.0))
       (one (add-endplate-on-edge blank "main" 3))    ; west edge
       (two (add-endplate-on-edge one "main" 1)))     ; east edge
  (check "new module valid" (document-errors blank) '())
  (check "new module has an outline"
         (length (args (car (module-sections blank)) 'outline)) 4)
  (let ((a (car (module-endplates two)))
        (b (cadr (module-endplates two))))
    (check "west endplate centred" (args a 'pos) '(0.0 12.0))
    (check "west faces out" (value a 'angle) 270.0)
    (check "east endplate centred" (args b 'pos) '(48.0 12.0))
    (check "east faces out" (value b 'angle) 90.0)
    (check "names follow" (map (lambda (e) (value e 'name)) (list a b))
           '("A" "B")))
  (check "lead is 4 in long"
         (args (cadr (track-ends two 1)) 'pos) '(4.0 12.0))
  (check "edge endplates meet the standard" (issue-texts two 'issue) '())
  (check "and its recommendations" (issue-texts two 'suggestion) '())
  ;; Join the two leads with flex track.
  (let* ((joined (add-flex two (open-end 1 1) (open-end 2 1)))
         (id (+ 1 2))
         (t (find-track joined id)))
    (check "flex joins" (document-errors joined) '())
    (check "flex connected at start" (value (car (entries t 'end)) 'to) 1)
    (check "flex connected at end" (value (cadr (entries t 'end)) 'to) 2)
    (check "neighbour connected" (value (cadr (track-ends joined 1)) 'to) id)
    (check "no open ends between" (length (open-ends joined)) 2)
    (check "joined module meets the standard" (issue-texts joined 'issue) '())
    (check "straight flex runs straight"
           (< (abs (- (cornu-length-of joined id) 40.0)) 0.01) #t)
    (let* ((gone (delete-track joined id)))
      (check "delete reopens neighbours" (length (open-ends gone)) 4)
      (check "delete valid" (document-errors gone) '()))
    (let ((no-lead (delete-track two 1)))
      (check "deleting a lead empties its endplate"
             (entries (car (module-endplates no-lead)) 'track) '())
      (check "which is then reported"
             (has-issue? no-lead 'issue "No track crosses") #t)))
  (check-error "connected end cannot be joined" "is connected"
               (lambda ()
                 (add-flex (add-flex two (open-end 1 1) (open-end 2 1))
                           (open-end 1 1) (point 9.0 9.0))))
  (check-error "end to itself" "to itself"
               (lambda () (add-flex two (open-end 1 1) (open-end 1 1))))
  ;; A free end bends naturally rather than making an S.
  (let* ((m (add-flex two (open-end 1 1) (point 30.0 20.0)))
         (t (find-track m 3))
         (start (car (entries t 'end))))
    (check "flex starts tangent to the lead" (value start 'angle) 270.0)
    (check "free end is open" (entry (cadr (entries t 'end)) 'to) #f)
    (check "flex to free point valid" (document-errors m) '())
    (let* ((shaped (set-cornu-end m 3 1 45.0 36.0))
           (e (cadr (track-ends shaped 3))))
      (check "angle set" (value e 'angle) 45.0)
      (check "radius set" (value e 'radius) 36.0)
      (check "shaped valid" (document-errors shaped) '())
      (check "straight again removes radius"
             (entry (cadr (track-ends (set-cornu-end shaped 3 1 45.0 0.0) 3))
                    'radius)
             #f))))

(check-error "bad angle end" "connected"
             (lambda ()
               (let ((m (add-flex (add-endplate-on-edge
                                   (new-module "x" 48.0 24.0) "main" 3)
                                  (open-end 1 1) (point 30.0 12.0))))
                 (set-cornu-end m 2 0 0.0 0.0))))

;; Outlines, and cutting a module into sections.
(let* ((m (add-endplate-on-edge
           (add-endplate-on-edge (new-module "Long" 96.0 24.0) "main" 3)
           "main" 1))
       (cut (insert-outline-vertex
             (insert-outline-vertex m "main" 0 48.0 0.0)
             "main" 3 48.0 24.0))
       (cut-free (delete-constraint cut 6))
       (corners (args (car (module-sections cut)) 'outline)))
  (check "corners added" (length corners) 6)
  (check "corner in place" (list-ref corners 4) '(48.0 24.0))
  (check-error "next-door corners" "not next to"
               (lambda () (split-section cut "main" 1 2)))
  (let* ((two (split-section cut "main" 1 4))
         (names (map (lambda (s) (value s 'name)) (module-sections two))))
    (check "split valid" (document-errors two) '())
    (check "two sections" names '("main" "section-1"))
    (check "joint added" (args (car (entries two 'joint)) 'sections)
           '("main" "section-1"))
    ;; main keeps the half with its first corner, the west.
    (check "track goes with its section"
           (value (car (keep (lambda (x) (and (pair? x) (eq? (car x) 'straight)))
                             (cdr (cadr (module-sections two)))))
                  'id)
           2)
    (check "endplate goes with its section"
           (map (lambda (e) (value e 'section)) (module-endplates two))
           '("main" "section-1"))
    (let ((moved (move-outline-vertex (delete-constraint* two) "main" 1 50.0 0.0)))
      (check "shared corner moves in both"
             (and (member '(50.0 0.0) (args (car (module-sections moved)) 'outline))
                  (member '(50.0 0.0) (args (cadr (module-sections moved)) 'outline))
                  #t)
             #t)
      (check "joint line follows"
             (and (member '(50.0 0.0) (args (car (entries moved 'joint)) 'line)) #t)
             #t))
    (check-error "shared corner stays" "shared"
                 (lambda () (delete-outline-vertex two "main" 1)))
    (check "dimensions survive a new corner"
           (constraint-value (constraint-of two 6)) 96.0)
    (check "width still drives it"
           (apply max (map car (apply append (map (lambda (s) (args s 'outline))
                                                  (module-sections (set-dimension two 6 120.0))))))
           120.0)
    (let* ((back (merge-sections two "main" "section-1"))
           (o (args (car (module-sections back)) 'outline)))
      (check "merge valid" (document-errors back) '())
      (check "one section again" (length (module-sections back)) 1)
      (check "joint gone" (entries back 'joint) '())
      (check "merge restores the rectangle" (length o) 4)
      (check "merge keeps area" (abs (polygon-area o)) (* 96.0 24.0))
      (check "merge keeps track" (length (open-ends back)) 4)
      (check "endplates come back"
             (map (lambda (e) (value e 'section)) (module-endplates back))
             '("main" "main")))))

(define (loose-module . sections)
  (make-module "loose" id: "l1" sections: sections))

(check-error "merge needs a shared edge" "do not share"
             (lambda ()
               (merge-sections
                (loose-module
                 (make-section "main" '(outline (0.0 0.0) (10.0 0.0) (10.0 10.0)))
                 (make-section "far" '(outline (50.0 50.0) (60.0 50.0)
                                               (60.0 60.0))))
                "main" "far")))

;; A wedge whose edge is only part of a long edge of its neighbour.
(let* ((m (loose-module
           (make-section "main" '(outline (0.0 0.0) (48.0 0.0) (48.0 24.0)
                                          (0.0 24.0)))
           (make-section "wedge" '(outline (48.0 6.0) (54.0 12.0) (48.0 18.0)))))
       (back (merge-sections m "main" "wedge")))
  (check "partial edges merge" (document-errors back) '())
  (check "wedge area added"
         (abs (polygon-area (args (car (module-sections back)) 'outline)))
         (+ (* 48.0 24.0) 36.0)))

;;; --- layouts --------------------------------------------------------------

;; Two modules: "A" with a single track through each end, and "B" with double
;; track at its left end and single at its right.
(define (end-plates m spec)
  (let loop ((m m) (l spec))
    (if (null? l) m (loop (add-endplate-on-edge m "main" (car l)) (cdr l)))))
(define mod-a (end-plates (new-module "A" 48.0 24.0) '(1 3)))
(define mod-b (end-plates (new-module "B" 48.0 24.0) '(3 3 1)))
(define (near-all? got want)
  (and (= (length got) (length want))
       (let loop ((g got) (w want))
         (or (null? g) (and (< (abs (- (car g) (car w))) 1e-6) (loop (cdr g) (cdr w)))))))
(define (pos-of s i) (args (car (keep (lambda (p) (equal? (value p 'instance) i)) (layout-places s))) 'pos))
(define (turn-of s i) (value (car (keep (lambda (p) (equal? (value p 'instance) i)) (layout-places s))) 'angle))
(define (wrap a) (- a (* 360.0 (floor (/ (+ a 180.0) 360.0)))))

(define (links s) (map (lambda (c) (list (args c 'from) (args c 'to))) (layout-connections s)))

;; One imported piece carrying both tracks of double track is listed twice on
;; the endplate; each listing finds its own end.
(let* ((piece '(turnout (id 7)
                        (end (pos 0.0 0.0) (angle 270.0))
                        (end (pos 0.0 1.125) (angle 270.0))
                        (end (pos 48.0 0.0) (angle 90.0))
                        (end (pos 48.0 1.125) (angle 90.0))))
       (plate '(endplate (name "A") (pos 0.0 0.5) (angle 270.0) (track 7) (track 7)))
       (ends (plate-ends plate (lambda (id) (and (= id 7) piece)))))
  (check "a piece listed twice gives both its ends"
         (map (lambda (e) (args e 'pos)) ends) '((0.0 0.0) (0.0 1.125)))
  (check "a missing track gives no end"
         (plate-ends '(endplate (pos 0.0 0.0) (track 9)) (lambda (id) #f)) '(#f)))

(let* ((r1 (add-placed (make-layout "Test") mod-a))
       (r2 (add-placed (car r1) mod-b))
       (s (car r2))
       (plates (layout-plates s)))
  (check "placed as named" (list (cdr r1) (cdr r2)) '("A" "B"))
  (check "second placed clear to the right" (pos-of s "B") '(60.0 0.0))
  (check "endplate tracks counted" (map (lambda (p) (length (list-ref p 4))) plates) '(1 1 2 1))
  (check "an endplate in layout terms"
         (let ((p (car (keep (lambda (p) (equal? (car p) "B") ) plates))))
           (list (caddr p) (cadddr p)))
         '((60.0 12.0) 270.0))
  (check "apart, nothing connects" (layout-connections s) '())
  (check "same module again gets its own name" (cdr (add-placed s mod-a)) "A 2")
  ;; Dropped near, a little low and turned, B lines its nearer track up with A's.
  (let* ((rough (rotate-places (move-places s '("B") -11.5 -0.4) '("B") 8.0 '(48.5 12.0)))
         (r (snap-places rough '("B") 2.0))
         (snapped (car r)))
    (check "snapped" (and (cdr r) #t) #t)
    (check "turned square again" (< (abs (- (wrap (turn-of snapped "B")) 0.0)) 1e-9) #t)
    (check "the nearer track meets"
           (near-all? (pos-of snapped "B") (list 48.0 (- 12.0 (+ 12.0 0.5625)))) #t)
    (check "connection found" (links snapped) '((("A" "A") ("B" "A"))))
    (check "connected group" (connected-instances snapped "B") '("B" "A"))
    (check "out of reach, nothing snaps" (cdr (snap-places rough '("B") 0.1)) #f)
    (let ((away (move-places snapped '("B") 0.0 5.0)))
      (check "pulled away, disconnected" (layout-connections away) '()))
    (let ((gone (remove-places snapped '("B"))))
      (check "removed with its copy" (map module-name (layout-modules gone)) '("A"))
      (check "and its connection" (layout-connections gone) '()))
    (let ((p (temp "snapped.rjl")))
      (save-document p snapped)
      (check "snapped layout saves and loads" (load-document p) snapped))
    ;; Exported to XTrackCAD: a module layer each, track placed and linked
    ;; across the joint, and it reads back as the same two modules, joined.
    (let* ((lines (layout->xtc snapped))
           (starts (lambda (p) (keep (lambda (l) (and (>= (string-length l) (string-length p))
                                                      (string=? p (substring l 0 (string-length p)))))
                                     lines)))
           (tracks (starts "STRAIGHT "))
           (fields (lambda (l) (string-split l " ")))
           (linked (map (lambda (l) (string->number (cadr (fields l)))) (starts "\tT4 ")))
           (indexes (map (lambda (l) (string->number (cadr (fields l)))) tracks))
           (p (temp "snapped.xtc")))
      (check "xtc header" (list-ref lines 2) "VERSION 12 5.2.0")
      (check "xtc ends" (last-of lines) "END$TRACKS")
      (check "a module layer each" (starts "LAYERS ")
             '("LAYERS 0 1 0 1 255 1 0 0 0 \"A\"" "LAYERS 1 1 0 1 128 1 0 0 0 \"B\"" "LAYERS CURRENT 0"))
      (check "every track written"
             (length tracks)
             (apply + (map (lambda (m) (length (module-tracks m))) (map (lambda (pl) (placed-module snapped pl))
                                                                        (layout-places snapped)))))
      (check "links name written tracks" (null? (keep (lambda (i) (not (memv i indexes))) linked)) #t)
      (check "linked across the joint" (> (length linked) 0) #t)
      (check "outlines as table edges" (> (length (starts "\tQ3 ")) 0) #t)
      (check "names written" (length (starts "\tZ ")) 2)
      (export-layout-xtc snapped p)
      (receive (doc report) (import-xtc p)
        (check "exported layout reads back" (length (layout-places doc)) 2)
        (check "still joined" (length (layout-connections doc)) 1))))
  ;; Turned end for end and brought up by its single track, B meets A track to track.
  (let* ((flipped (rotate-places (move-places s '("B") -10.0 0.3) '("B") 175.0))
         (snapped (car (snap-places flipped '("B") 30.0))))
    (check "end for end" (< (abs (- (turn-of snapped "B") 180.0)) 1e-9) #t)
    (check "single to single" (links snapped) '((("A" "A") ("B" "B"))))))

;;; --- layout checks ----------------------------------------------------------

(define (check-texts s) (map caddr (layout-checks s)))
(define (string-prefix? p t)
  (and (>= (string-length t) (string-length p)) (string=? p (substring t 0 (string-length p)))))
(define (has-check? s text)
  (pair? (keep (lambda (t) (string-prefix? text t)) (check-texts s))))
(define (placed-at s m x y) (car (add-placed s m (list x y))))

(check "feet and inches" (length-text 34.5 'feet) "2' 10.5\"")
(check "whole feet" (length-text 36.0 'feet) "3'")
(check "under a foot" (length-text 7.25 'feet) "7.3\"")
(check "metres" (length-text 36.0 'metres) "0.91 m")

(let* ((apart (placed-at (placed-at (make-layout "T") mod-a 0.0 0.0) mod-b 60.0 0.0))
       (joined (car (snap-places (move-places apart '("B") -11.5 -0.4) '("B") 2.0))))
  (check "open endplates noted, one each"
         (length (keep (lambda (t) (string-prefix? "Endplate" t)) (check-texts apart))) 4)
    (check "joined, two left open"
         (length (keep (lambda (i) (string-prefix? "Endplate" (caddr i))) (layout-checks joined))) 2)
  (check "nothing overlaps" (has-check? joined "Overlaps") #f)
  (check "double track meets single" (has-check? joined "2 tracks meet 1; one ends at the joint") #t)
  (check "the stub marked" (assq 'points (cadddr (car (keep (lambda (i) (string-prefix? "2 tracks" (caddr i)))
                                                            (layout-checks joined)))))
         '(points (48.0 10.875)))
  (let ((near (move-places joined '("B") 0.5 0.0)))
    (check "nearly meeting is pointed out" (has-check? near "Endplate B nearly meets") #f)
    (check "nearly meeting, either way round"
           (pair? (keep (lambda (t) (substring-index "nearly meets" t)) (check-texts near))) #t)
    (check "and said how far" (pair? (keep (lambda (t) (substring-index "0.5 in apart" t)) (check-texts near))) #t))
  (let ((over (move-places joined '("B") -10.0 3.0)))
    (check "overlap found" (has-check? over "Overlaps") #t)
    (check "once" (length (keep (lambda (t) (string-prefix? "Overlaps" t)) (check-texts over))) 1))
  (check "figures" (map car (layout-figures joined)) '("Modules" "Owners" "Joins" "Track" "Mainline"))
  (check "joins counted" (cadr (assoc "Joins" (layout-figures joined))) "1")
  (check "inventory by owner" (layout-inventory joined) '(("" ("A" "A") ("B" "B")))))

;; Lined up by hand rather than snapped.
(let* ((s (placed-at (placed-at (make-layout "T") mod-a 0.0 0.0) mod-b 48.0 0.5625)))
  (check "lined up by hand, joined" (length (layout-connections (sync-connections s))) 1)
  (check "no track out of line" (has-check? s "A track is") #f))

;; Aisles: two modules side by side, and a module in a room.
(let* ((pair (lambda (gap) (placed-at (placed-at (make-layout "T") mod-a 0.0 0.0)
                                      mod-a 0.0 (+ 24.0 gap)))))
  (check "a narrow aisle between two modules"
         (map (lambda (p) (car p)) (layout-pinches (pair 24.0))) '(24.0))
  (check "where it is, halfway along" (let ((p (car (layout-pinches (pair 24.0)))))
                                       (list (cadr p) (caddr p)))
         '((24.0 24.0) (24.0 48.0)))
  (check "told as a check" (has-check? (pair 24.0) "2' wide, under the 3' asked for") #t)
  (check "a wide one is not" (layout-pinches (pair 40.0)) '())
  (check "a gap too narrow to walk is not an aisle" (layout-pinches (pair 6.0)) '())
  (check "the aisle asked for can be set" (map car (layout-pinches (set-entry (pair 40.0) 'aisle 48.0))) '(40.0)))
(let* ((room (layout-set-venue (make-layout "T") (new-venue "Hall" 120.0 120.0)))
       (by-wall (placed-at room mod-a 20.0 48.0)))
  (check "a narrow way past a wall" (map car (layout-pinches by-wall)) '(20.0))
  (check "in a corner, the aisle on each side"
         (map car (layout-pinches (placed-at room mod-a 20.0 20.0))) '(20.0 20.0))
  (check "in the room, no other check"
         (keep (lambda (t) (not (string-prefix? "Endplate" t))) (check-texts by-wall))
         '("1' 8\" wide, under the 3' asked for"))
  (check "through a wall" (has-check? (placed-at room mod-a -10.0 48.0) "Runs through a wall") #t)
  (check "outside the room" (has-check? (placed-at room mod-a 500.0 48.0) "Is outside the room") #t))
;; A room whose left side is only the boundary of the space allotted: no wall,
;; so no aisle is measured to it, and running past it is only noted.
(let* ((hall (new-venue "Hall" 120.0 120.0))
       (open-left (set-boundary hall '((line 4)) #t))
       (room (layout-set-venue (make-layout "T") open-left)))
  (check "marked a boundary" (cdddr (assv 4 (map cdr (entries (entry open-left 'sketch) 'line))))
         '(edge boundary))
  (check "and drawn so" (map car (venue-strokes open-left)) '(edge edge edge boundary))
  (check "still one room" (length (venue-areas open-left)) 1)
  (check "a wall again" (set-boundary open-left '((line 4)) #f) hall)
  (check "made construction, no longer a boundary"
         (cdddr (assv 4 (map cdr (entries (entry (set-kinds open-left '((line 4)) 'construction) 'sketch)
                                        'line))))
         '())
  (check "no aisle to the boundary" (layout-pinches (placed-at room mod-a 20.0 48.0)) '())
  (check "past the boundary, noted"
         (map (lambda (i) (list (car i) (caddr i)))
              (keep (lambda (i) (and (equal? (cadr i) "A") (not (string-prefix? "Endplate" (caddr i)))))
                    (layout-checks (placed-at room mod-a -10.0 48.0))))
         '((note "Runs past the edge of the space")))
  (check "a wall still a wall" (has-check? (placed-at room mod-a 80.0 48.0) "Runs through a wall") #t)
  (check "printed" (begin (print-layout (placed-at room mod-a 20.0 48.0) (temp "boundary.pdf"))
                          (and (substring-index "[6 3] 0 d" (file-text (temp "boundary.pdf"))) #t))
         #t))
;; Bleachers 14 in from a wall: no aisle of the layout's, so not measured;
;; a module 20 in from them is.
(let* ((hall (add-rectangle (new-venue "Hall" 120.0 120.0) 14.0 40.0 40.0 80.0 'edge))
       (room (layout-set-venue (make-layout "T") hall))
       (ps (layout-pinches (placed-at room mod-a 60.0 40.0))))
  (check "bleachers are an obstruction" (length (venue-areas hall)) 2)
  (check "no aisle between bleachers and the wall"
         (keep (lambda (p) (and (< (car (cadr p)) 15.0) (< (car (caddr p)) 15.0))) ps) '())
  (check "a module beside the bleachers is measured" (and (member 20.0 (map car ps)) #t) #t))
;; An L: the inside of a corner narrows to nothing and is no pinch.
(let* ((s (placed-at (make-layout "T") mod-a 0.0 0.0))
       (s (placed-at s (new-module "C" 24.0 48.0) 48.0 0.0)))
  (check "the inside of a corner is no pinch" (layout-pinches s) '()))

;; Mainline: painted from each endplate in turn to another or to track
;; painted already; double track counts once, a loop its way in and once round.
(define (seg id a b)
  `(straight (id ,id) (end (pos ,@a) (angle 0.0)) (end (pos ,@b) (angle 0.0))))
(define (track-module plates . segs)
  (let loop ((m (make-module "T" sections: (list (make-section "main")))) (l segs))
    (if (pair? l)
        (loop (add-track m "main" (car l)) (cdr l))
        (foldl (lambda (m p) (add-entry m p)) m plates))))
(define (plate name x y angle . tracks)
  `(endplate (name ,name) (section "main") (pos ,x ,y) (angle ,angle)
             ,@(map (lambda (t) (list 'track t)) tracks)))
(define (about? a b) (< (abs (- a b)) 1e-6))

;; A has only a short track at each end, not joined: each is a dead end.
(check "two short tracks" (about? (module-mainline mod-a) 8.0) #t)
(check "double track counts once"
       (about? (module-mainline
                (track-module (list (plate "A" 0.0 0.0 270.0 1 2) (plate "B" 48.0 0.0 90.0 1 2))
                              (seg 1 '(0.0 0.0) '(48.0 0.0)) (seg 2 '(0.0 1.125) '(48.0 1.125))))
               48.0) #t)
(check "a junction: through, then the branch to the through track"
       (about? (module-mainline
                (track-module (list (plate "A" 0.0 0.0 270.0 1) (plate "B" 40.0 0.0 90.0 2)
                                    (plate "C" 20.0 -20.0 180.0 3))
                              (seg 1 '(0.0 0.0) '(20.0 0.0)) (seg 2 '(20.0 0.0) '(40.0 0.0))
                              (seg 3 '(20.0 0.0) '(20.0 -20.0)) (seg 4 '(20.0 0.0) '(30.0 5.0))))
               60.0) #t)
(check "a loop: the way in, and once round"
       (about? (module-mainline
                (track-module (list (plate "A" 0.0 0.0 270.0 1))
                              (seg 1 '(0.0 0.0) '(10.0 0.0)) (seg 2 '(10.0 0.0) '(20.0 0.0))
                              (seg 3 '(20.0 0.0) '(20.0 10.0)) (seg 4 '(20.0 10.0) '(10.0 10.0))
                              (seg 5 '(10.0 10.0) '(10.0 0.0)) (seg 6 '(20.0 0.0) '(30.0 0.0))))
               50.0) #t)
(check "a dead end: to its farthest end"
       (about? (module-mainline
                (track-module (list (plate "A" 0.0 0.0 270.0 1))
                              (seg 1 '(0.0 0.0) '(10.0 0.0)) (seg 2 '(10.0 0.0) '(30.0 0.0))
                              (seg 3 '(10.0 0.0) '(15.0 3.0))))
               30.0) #t)

;; MSS: signal modules side by side, and runs apart.
(let* ((sig (set-mss mod-a 'cascade))
       (s (placed-at (placed-at (make-layout "T") sig 0.0 0.0) sig 48.0 0.0))
       (s (placed-at s sig 200.0 0.0)))
  (check "two signals together" (has-check? s "A signal module next to another") #t)
  (check "two runs" (has-check? s "The MSS modules are in 2 separate runs") #t)
  (check "MSS counted" (cadr (assoc "MSS" (layout-figures s))) "0 detection, 3 signal"))

;; Modules needing their own power: noted, each where it is, and counted.
(let* ((powered (set-needs-power mod-a #t))
       (s (placed-at (placed-at (make-layout "T") powered 0.0 0.0) mod-b 100.0 0.0)))
  (check "written only when needed" (value (set-needs-power powered #f) 'needs-power #f) #f)
  (check "valid" (document-errors powered) '())
  (check "power noted"
         (keep (lambda (c) (equal? (caddr c) "Needs its own power")) (layout-checks s))
         '((note "A" "Needs its own power" ((instances "A")))))
  (check "power counted" (cadr (assoc "Power" (layout-figures s))) "1")
  (check "none, not counted"
         (assoc "Power" (layout-figures (placed-at (make-layout "T") mod-b 0.0 0.0))) #f)
  (check "on the sheet" (begin (print-layout s (temp "power.pdf"))
                               (and (substring-index "Needs power" (file-text (temp "power.pdf"))) #t))
         #t))
(errors-mention "needs-power is true or false"
                (add-entry (make-module "P" id: "p1") '(needs-power yes)) "#t or #f")

;;; --- session --------------------------------------------------------------

(define (rpc s . parts)
  (json-read (session-dispatch s (json-write (list->vector parts)))))
(define (reply-ok? r) (cdr (assoc "ok" r)))
(define (reply-error r) (cdr (assoc "error" r)))
(define (view-of r) (cdr (assoc "view" r)))
(define (view-value r key) (cdr (assoc key (view-of r))))

;; A module open in the editor exports as .xtc or .xti.
(let ((s (make-session)))
  (rpc s "open" (fixture "module.xtc"))
  (check "module to .xti" (reply-ok? (rpc s "export-xtc" (temp "mod.xti"))) #t)
  (check "an .xti is an .xti"
         (call-with-input-file (temp "mod.xti") (lambda (p) (read-line p) (read-line p) (read-line p) (read-line p)))
         "STRAIGHT 1 0 0 0 0 N 2 0.000000 0.000000")
  (check "module to .xtc, unchanged"
         (begin (rpc s "export-xtc" (temp "mod")) (call-with-input-file (temp "mod.xtc") read-lines))
         (call-with-input-file (fixture "module.xtc") read-lines))
  (check "nothing else" (reply-ok? (rpc s "export-xtc" (temp "mod.dxf"))) #f))

;; A module as DXF, a file for each section, in the module's coordinates.
(define (dxf-pairs lines)
  ;; (code . value) pairs, as a reader takes them.
  (let loop ((l lines) (out '()))
    (if (or (null? l) (null? (cdr l)))
        (reverse out)
        (loop (cddr l) (cons (cons (string->number (car l)) (cadr l)) out)))))
(define (dxf-entities lines layer)
  ;; The entity names on a layer, in order.
  (let loop ((p (dxf-pairs lines)) (name #f) (out '()))
    (cond ((null? p) (reverse out))
          ((= (caar p) 0) (loop (cdr p) (cdar p) out))
          ((and (= (caar p) 8) (equal? (cdar p) layer) name (not (member name '("VERTEX" "SEQEND"))))
           (loop (cdr p) #f (cons name out)))
          (else (loop (cdr p) name out)))))
;; The first entity by that name, its lines up to the next 0 code.
(define (dxf-from lines name)
  (let loop ((l lines))
    (cond ((or (null? l) (null? (cdr l))) '())
          ((and (equal? (car l) "0") (equal? (cadr l) name))
           (cons (car l) (cons (cadr l)
                               (let take ((r (cddr l)))
                                 (if (or (null? r) (null? (cdr r)) (equal? (car r) "0"))
                                     '()
                                     (cons (car r) (cons (cadr r) (take (cddr r)))))))))
          (else (loop (cddr l))))))
(define (dxf-values lines code)
  (map cdr (keep (lambda (p) (= (car p) code)) (dxf-pairs lines))))
(let* ((m0 (load-document (fixture "separable.rjm")))
       ;; The far end curved, a construction line corner to corner, an
       ;; easement and an endplate.
       (m (map (lambda (x)
                 (cond ((and (pair? x) (eq? (car x) 'sketch))
                        (append (keep (lambda (e) (not (and (pair? e) (eq? (car e) 'line) (eqv? (cadr e) 2)))) x)
                                '((point 9 90.0 12.0) (arc 1 9 2 3 edge) (line 10 1 3))))
                       ((and (pair? x) (eq? (car x) 'section) (equal? (value x 'name) "section-1"))
                        (append x '((cornu (id 3) (end (pos 70.0 12.0) (angle 270.0)) (end (pos 88.0 20.0) (angle 60.0))
                                           (geometry (track-polyline (70.0 12.0) (75.0 12.5) (80.0 14.0)
                                                                     (84.0 16.5) (86.0 18.0) (88.0 20.0)))))))
                       (else x)))
               (append m0 '((endplate (name "B") (section "section-1") (pos 96.0 12.0) (angle 90.0))))))
       (paths (dxf-paths m (temp "halves.dxf")))
       (plain (section-dxf m "section-1"))
       (smooth (section-dxf m "section-1" #t)))
  (check "dxf: a file for each section, named after it"
         (map (lambda (p) (cons (car p) (pathname-strip-directory (cdr p)))) paths)
         '(("main" . "halves-main.dxf") ("section-1" . "halves-section-1.dxf")))
  (check "dxf: one section's module goes to the path itself"
         (map cdr (dxf-paths (cons 'module (keep (lambda (x) (not (and (pair? x) (eq? (car x) 'section)
                                                                         (equal? (value x 'name) "section-1"))))
                                                 (cdr m)))
                             "x.dxf"))
         '("x.dxf"))
  (check "dxf: pairs, ending the file" (list (even? (length plain)) (last-of plain)) '(#t "EOF"))
  (check "dxf: plain is R12, in inches" (list (and (member "AC1009" plain) #t) (and (member "$INSUNITS" plain) #t)) '(#t #t))
  (check "dxf: the outline, true lines and the arc"
         (sort (dxf-entities plain "OUTLINE") string<?) '("ARC" "LINE" "LINE" "LINE"))
  (check "dxf: the arc about its centre, anticlockwise from corner 2 to 3"
         (let* ((p (dxf-pairs plain))
                (from (let loop ((p p)) (if (and (= (caar p) 0) (equal? (cdar p) "ARC")) p (loop (cdr p))))))
           (map (lambda (c) (string->number (cdr (assv c (cdr from))))) '(10 20 50 51)))
         (list 90.0 12.0
               (string->number (number->string (/ (round (* 1e6 (* (/ 180.0 pi) (atan -12.0 6.0)))) 1e6)))
               (string->number (number->string (/ (round (* 1e6 (* (/ 180.0 pi) (atan 12.0 6.0)))) 1e6)))))
  (check "dxf: track as a line and the easement as a polyline"
         (dxf-entities plain "TRACK") '("LINE" "POLYLINE"))
  (check "dxf: the endplate ringed and named"
         (list (dxf-entities plain "ENDPLATES") (and (member "Endplate B" plain) #t))
         '(("CIRCLE" "TEXT") #t))
  (check "dxf: the joint, named for the other section"
         (list (dxf-entities plain "JOINTS") (and (member "Separable joint to main" plain) #t))
         '(("LINE" "TEXT") #t))
  (check "dxf: construction crossing the section"
         (list (dxf-entities plain "CONSTRUCTION") (dxf-entities (section-dxf m "main") "CONSTRUCTION"))
         '(("LINE") ("LINE")))
  (check "dxf: with splines, R2000 and the easement a cubic spline"
         (list (and (member "AC1015" smooth) #t) (dxf-entities smooth "TRACK"))
         '(#t ("LINE" "SPLINE")))
  (check "dxf: a spline's knots fit its control points"
         (let ((nk (string->number (car (dxf-values (dxf-from smooth "SPLINE") 72))))
               (nc (string->number (car (dxf-values (dxf-from smooth "SPLINE") 73)))))
           (list (= nk (+ nc 4)) (= (modulo (- nc 1) 3) 0)
                 (length (keep (lambda (p) (= (car p) 40)) (dxf-pairs (dxf-from smooth "SPLINE"))))))
         (list #t #t (+ (string->number (car (dxf-values (dxf-from smooth "SPLINE") 73))) 4)))
  (check "dxf: the spline starts and ends on the easement's ends"
         (let ((xs (dxf-values (dxf-from smooth "SPLINE") 10)) (ys (dxf-values (dxf-from smooth "SPLINE") 20)))
           (list (string->number (car xs)) (string->number (car ys))
                 (string->number (last-of xs)) (string->number (last-of ys))))
         '(70.0 12.0 88.0 20.0)))

;; Through the session: written, asked about before replacing, and only for
;; a module.
(let ((s (make-session)))
  (rpc s "open" (fixture "separable.rjm"))
  (let ((r (rpc s "export-dxf" (temp "dx"))))
    (check "dxf export: two files" (map pathname-strip-directory (cdr (assoc "files" r)))
           '("dx-main.dxf" "dx-section-1.dxf"))
    (check "dxf export: they are there" (and (file-exists? (temp "dx-section-1.dxf")) #t) #t)
    (check "dxf export: splines unless told not"
           (and (member "AC1015" (call-with-input-file (temp "dx-main.dxf") read-lines)) #t) #t))
  (check "dxf export: asks before replacing"
         (substring (reply-error (rpc s "export-dxf" (temp "dx.dxf"))) 0 8) "exists: ")
  (check "dxf export: replaces when told" (reply-ok? (rpc s "export-dxf" (temp "dx.dxf") #t #f)) #t)
  (check "dxf export: R12 when told"
         (let ((l (call-with-input-file (temp "dx-main.dxf") read-lines)))
           (list (and (member "AC1009" l) #t) (and (member "SPLINE" l) #t)))
         '(#t #f))
  (check "dxf export: only to .dxf" (reply-ok? (rpc s "export-dxf" (temp "dx.txt"))) #f))

;; A picture: the window draws it and sends it as base64, the session writes
;; the bytes as they are, for any kind of document.
(let ((s (make-session))
      (png "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==")
      (bytes (lambda (f) (call-with-input-file f (lambda (p) (map char->integer (string->list (read-string #f p)))) #:binary))))
  (rpc s "open" (fixture "separable.rjm"))
  (check "png export: written" (reply-ok? (rpc s "export-png" (temp "pic") #f png)) #t)
  (check "png export: the bytes as sent"
         (let ((b (bytes (temp "pic.png")))) (list (length b) (apply + b)))
         '(70 3918))
  (check "png export: asks before replacing"
         (substring (reply-error (rpc s "export-png" (temp "pic.png") #f png)) 0 8) "exists: ")
  (check "png export: replaces when told" (reply-ok? (rpc s "export-png" (temp "pic.png") #t png)) #t)
  (check "png export: only to .png" (reply-ok? (rpc s "export-png" (temp "pic.jpg") #f png)) #f)
  (check "png export: only a PNG" (reply-ok? (rpc s "export-png" (temp "pic2.png") #f "aGVsbG8gd29ybGQ=")) #f))


;; M moves lines and points together, the sketch solved round them: a free
;; line goes where it is taken, an edge held by its dimensions stays.
(let* ((m (add-line (new-module "Box" 96.0 24.0) '(10.0 50.0 0.5) '(20.0 50.0 0.5) 'construction))
       (pts (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
       (at (lambda (m i) (cdr (assv i (pts m))))))
  (check "points moved together" (map (lambda (i) (at (move-points m '(5 6) 3.0 -2.0) i)) '(5 6))
         '((13.0 48.0) (23.0 48.0)))
  (check "the rest stays" (map (lambda (i) (at (move-points m '(5 6) 3.0 -2.0) i)) '(1 3)) '((0.0 0.0) (96.0 24.0)))
  (check "a held edge stays" (at (move-points m '(2 3) 10.0 0.0) 3) '(96.0 24.0))
  (check "only points there are" (handle-exceptions e #t (move-points m '(99) 1.0 1.0) #f) #t)
  (let ((s (make-session)))
    (save-document (temp "box.rjm") m)
    (rpc s "open" (temp "box.rjm"))
    (check "session: preview" (reply-ok? (rpc s "preview-points" (vector 5 6) 1.0 1.0)) #t)
    (check "session: moved" (reply-ok? (rpc s "move-points" (vector 5 6) 1.0 1.0)) #t)
    ;; Labels go with them in the same step, and moved alone can turn too.
    (rpc s "add-label" "Shed" 30.0 60.0 1.0)
    (let ((at (lambda (r) (let ((l (car (view-value r "labels")))) (list (cdr (assoc "x" l)) (cdr (assoc "y" l))
                                                                        (cdr (assoc "angle" l)))))))
      (check "session: labels with points" (at (rpc s "move-points" (vector 5 6) 2.0 3.0 (vector) (vector 0)))
             '(32 63 0))
      (check "session: one step" (at (rpc s "undo")) '(30 60 0))
      (check "session: moved and turned" (at (rpc s "move-labels" (vector 0) -1.0 0.0 15.0)) '(29 60 15)))))

;; A loop of edges inside a section is a hole in it; one holding track is a
;; piece set into the hole, joined to the section all round.
(let* ((sq (lambda (m x0 y0 x1 y1)
             (let* ((m (add-line m (list x0 y0 0.01) (list x1 y0 0.01) 'edge))
                    (m (add-line m (list x1 y0 0.01) (list x1 y1 0.01) 'edge))
                    (m (add-line m (list x1 y1 0.01) (list x0 y1 0.01) 'edge)))
               (add-line m (list x0 y1 0.01) (list x0 y0 0.01) 'edge))))
       (holes (lambda (m) (map (lambda (s) (cons (value s 'name) (length (entries s 'hole))))
                               (entries m 'section))))
       (items (lambda (m) (map (lambda (s) (cons (value s 'name)
                                                 (length (keep (lambda (x) (and (pair? x) (memq (car x) '(straight curve))))
                                                               (cdr s)))))
                               (entries m 'section))))
       (m1 (sq (new-module "Holes" 48.0 24.0) 10.0 8.0 20.0 16.0))
       (m2 (add-line m1 '(12.0 12.0 0.01) '(18.0 12.0 0.01) 'track))
       (m3 (add-line m1 '(2.0 4.0 0.01) '(40.0 4.0 0.01) 'track)))
  (check "an empty loop is a hole" (holes m1) '(("main" . 1)))
  (check "its corners" (map (lambda (h) (args h 'corners)) (entries (car (entries m1 'section)) 'hole)) '((5 8 7 6)))
  (check "a hole is valid" (document-errors m1) '())
  (check "a loop holding track is a piece" (holes m2) '(("main" . 1) ("section-1" . 0)))
  (check "its track is its own" (items m2) '(("main" . 0) ("section-1" . 1)))
  (check "joined all round" (map (lambda (j) (args j 'corners)) (entries m2 'joint)) '((5 6 7 8 5)))
  (check "track outside the hole stays in the section" (items m3) '(("main" . 1)))
  (check "the hole is cut in DXF"
         (length (dxf-entities (section-dxf m1 "main") "OUTLINE"))
         8)
  (check "kept through a save" (let ((f (temp "hole.rjm")))
                                 (save-document f m1)
                                 (holes (load-document f)))
         '(("main" . 1)))
  (check "a side taken away, the hole closes"
         (let ((last (car (reverse (map cdr (entries (entry m1 'sketch) 'line))))))
           (holes (delete-line m1 (car last))))
         '(("main" . 0))))

;; Tangent to a circle: a line anywhere along it, or another circle or arc,
;; outside or within, held by distances since nothing is shared.
(let* ((pts (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
       (at (lambda (m i) (cdr (assv i (pts m)))))
       (d (lambda (a b) (sqrt (+ (expt (- (car b) (car a)) 2) (expt (- (cadr b) (cadr a)) 2)))))
       (near? (lambda (a b) (< (abs (- a b)) 1e-6)))
       (c1 (add-circle (new-module "T" 96.0 24.0) '(30.0 50.0 0.0) '(33.0 50.0 0.0) 'construction))
       (ln (add-line c1 '(10.0 60.0 0.0) '(50.0 62.0 0.0) 'construction))
       (t (add-constraint ln 'tangent-line '(5 6 7 8)))
       (c2 (add-circle c1 '(40.0 51.0 0.0) '(44.0 51.0 0.0) 'construction)))
  (check "a line tangent to a circle"
         (let* ((o (at t 5)) (a (at t 7)) (b (at t 8))
                (off (/ (abs (- (* (- (car b) (car a)) (- (cadr o) (cadr a))) (* (- (cadr b) (cadr a)) (- (car o) (car a)))))
                        (d a b))))
           (near? off (d o (at t 6))))
         #t)
  (check "tangent-line valid" (document-errors t) '())
  (check "two circles touching outside"
         (let ((m (add-constraint c2 'tangent-circles '(5 6 7 8))))
           (near? (d (at m 5) (at m 7)) (+ (d (at m 5) (at m 6)) (d (at m 7) (at m 8)))))
         #t)
  (check "one within the other"
         (let ((m (add-constraint c2 'tangent-inside '(5 6 7 8))))
           (near? (d (at m 5) (at m 7)) (abs (- (d (at m 5) (at m 6)) (d (at m 7) (at m 8))))))
         #t)
  (check "kept through a save" (let ((f (temp "tangent.rjm")))
                                 (save-document f t)
                                 (and (member '(8 tangent-line 5 6 7 8)
                                              (map cdr (entries (entry (load-document f) 'sketch) 'constraint)))
                                      #t))
         #t))

;; R turns lines being moved about where they were taken. Where something
;; holds them from turning, they move unturned, keeping their shape, and
;; the preview says what holds them.
(let* ((box (new-module "Box" 96.0 24.0))
       (pts (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
       (at (lambda (m i) (map (lambda (v) (/ (round (* v 1000.0)) 1000.0)) (cdr (assv i (pts m))))))
       (slant (add-line box '(10.0 50.0 0.5) '(20.0 55.0 0.5) 'construction))
       (level (add-line box '(10.0 50.0 0.5) '(20.0 50.0 0.5) 'construction))
       (turned (move-points slant '(5 6) 0.0 0.0 '() 90.0 '(15.0 52.5))))
  (check "turned clockwise about the pivot" (list (at turned 5) (at turned 6)) '((12.5 57.5) (17.5 47.5)))
  (check "how far it turned" (points-turned slant turned '(5 6)) 90.0)
  (check "held level, it does not turn"
         (points-turned level (move-points level '(5 6) 0.0 0.0 '() 30.0 '(15.0 50.0)) '(5 6)) 0.0)
  (check "what holds it" (turn-holders level '(5 6)) '((horizontal . 1)))
  (check "what holds an outline" (turn-holders box '(1 2 3 4)) '((horizontal . 2) (vertical . 2) (fixed . 1)))
  (let ((s (make-session)))
    (save-document (temp "turn.rjm") level)
    (rpc s "open" (temp "turn.rjm"))
    (let ((r (rpc s "preview-points" (vector 5 6) 1.0 0.0 (vector) 30.0 (vector 15.0 50.0))))
      (check "session: held, says so" (cdr (assoc "held" r)) "Held from turning by a horizontal constraint")
      (check "session: held, unturned" (cdr (assoc "turned" r)) 0))
    (let* ((r (rpc s "move-points" (vector 5 6) 1.0 0.0 (vector) (vector) 30.0 (vector 15.0 50.0)))
           (p (lambda (i) (let ((q (car (keep (lambda (q) (= (cdr (assoc "id" q)) i))
                                               (cdr (assoc "points" (cdr (assoc "sketch" (view-of r)))))))))
                            (list (cdr (assoc "x" q)) (cdr (assoc "y" q)))))))
      (check "session: held, moved keeping its length" (list (p 5) (p 6)) '((11 50) (21 50)))))
  (let ((s (make-session)))
    (save-document (temp "turn2.rjm") slant)
    (rpc s "open" (temp "turn2.rjm"))
    (rpc s "add-label" "Shed" 15.0 60.0 1.0)
    (let* ((r (rpc s "move-points" (vector 5 6) 0.0 0.0 (vector) (vector 0) 90.0 (vector 15.0 52.5)))
           (l (car (view-value r "labels"))))
      (check "session: a label goes round with them, and turns"
             (map (lambda (k) (cdr (assoc k l))) '("x" "y" "angle")) '(22.5 52.5 -90)))))

;; A layout in the session: made new, filled from files and a folder, moved
;; together, saved and opened again.
(let* ((s (make-session))
       (dir (temp "mods"))
       (pa (string-append dir "/a.rjm")) (pb (string-append dir "/b.rjm")))
  (create-directory dir #t)
  (save-document pa mod-a) (save-document pb mod-b)
  (let ((r (rpc s "new-layout" "Club")))
    (check "new layout" (view-value r "kind") "layout")
    (check "starts empty" (view-value r "places") '()))
  (let* ((r (rpc s "layout-add" (vector pa pb)))
         (places (view-value r "places")))
    (check "modules added" (length places) 2)
    (check "each embedded once" (length (view-value r "modules")) 2))
  (let ((r (rpc s "layout-move" (vector "B") -11.5 -0.4 2.0)))
    (check "moved and snapped" (length (view-value r "connections")) 1))
  (let ((r (rpc s "layout-rotate" (vector "A" "B") 15)))
    (check "turned together, still joined" (length (view-value r "connections")) 1))
  (check "undo" (length (view-value (rpc s "undo") "connections")) 1)
  (let ((r (rpc s "layout-add" (vector dir))))
    (check "a folder adds its modules" (length (view-value r "places")) 4))
  (check "a module needs a layout" (reply-ok? (rpc s "rename-endplate" "A" "Z")) #f)
  (let ((r (rpc s "layout-remove" (vector "A 2" "B 2"))))
    (check "removed" (length (view-value r "places")) 2))
  (let ((p (temp "club.rjl")))
    (check "save as layout" (reply-ok? (rpc s "save-as" p #t)) #t)
    (check "not as a module" (reply-ok? (rpc s "save-as" (temp "club.rjm") #t)) #f)
    (let ((r (rpc (make-session) "open" p)))
      (check "opens as a layout" (view-value r "kind") "layout")
      (check "with its connection" (length (view-value r "connections")) 1))))

;; A separable module in the session: a piece left out is listed, and
;; brought back answers its instance.
(let ((s (make-session)))
  (rpc s "new-layout" "Pieces")
  (let* ((r (rpc s "layout-add" (vector (fixture "separable.rjm"))))
         (insts (map (lambda (p) (cdr (assoc "instance" p))) (view-value r "places"))))
    (check "session: placed as pieces" (length insts) 2)
    (check "session: none left out" (view-value r "leftOut") '())
    (let* ((r (rpc s "layout-remove" (vector (cadr insts))))
           (out (view-value r "leftOut")))
      (check "session: one left out" (length out) 1)
      (let* ((o (car out))
             (r (rpc s "layout-restore-piece" (cdr (assoc "group" o)) (list->vector (cdr (assoc "sections" o))))))
        (check "session: brought back" (cdr (assoc "instance" r)) (cadr insts))
        (check "session: joined" (length (view-value r "connections")) 1)
        (check "session: none left out again" (view-value r "leftOut") '())
        (check "session: undone" (length (view-value (rpc s "undo") "leftOut")) 1)))))

;; The aisle width a layout asks for.
(let* ((s (make-session)))
  (rpc s "new-layout" "Aisles")
  (rpc s "set-drawn-by" "Me")
  (let ((r (rpc s "set-aisle" 48)))
    (check "aisle set" (= (view-value r "aisle") 48.0) #t)
    (check "after drawn-by" (map car (cddr (session-doc s))) '(name drawn-by aisle)))
  (check "back to the default, the entry goes"
         (entry (session-doc (begin (rpc s "set-aisle" 36) s)) 'aisle) #f)
  (check "an aisle needs width" (reply-ok? (rpc s "set-aisle" 0)) #f))

;; A venue's edges made the boundary of the space, and walls again.
(let ((s (make-session)))
  (rpc s "new-venue" "Hall" 360 240)
  (let* ((r (rpc s "set-boundary" (vector (list (cons "tag" "line") (cons "id" 2))) #t))
         (lines (cdr (assoc "lines" (view-value r "sketch")))))
    (check "a boundary in the view"
           (map (lambda (l) (cdr (assoc "boundary" l))) lines) '(#f #t #f #f)))
  (check "undone" (map (lambda (l) (cdr (assoc "boundary" l)))
                       (cdr (assoc "lines" (view-value (rpc s "undo") "sketch"))))
         '(#f #f #f #f)))

;; A venue: a room drawn free, a pillar inside it, labels, its own file, and a
;; layout that keeps a copy.
(let* ((s (make-session))
       (at (lambda (x y) (list (cons "x" x) (cons "y" y) (cons "tol" 0.5))))
       (areas (lambda (r) (view-value r "areas")))
       (field (lambda (o k) (cdr (assoc k o)))))
  (let ((r (rpc s "new-venue" "Fire hall" 720 480)))
    (check "new venue" (view-value r "kind") "venue")
    (check "shown in feet" (view-value r "units") "feet")
    (check "one room" (map (lambda (a) (field a "obstruction")) (areas r)) '(#f))
    (check "its sizes measured, not held"
           (map (lambda (c) (field c "driven"))
                (keep (lambda (c) (equal? (field c "kind") "length"))
                      (field (view-value r "sketch") "constraints")))
           '(#t #t)))
  (check "a venue needs a size" (reply-ok? (rpc (make-session) "new-venue" "X" 0 10)) #f)
  (for-each (lambda (a b) (rpc s "add-line" (apply at a) (apply at b) "edge"))
            '((300 200) (324 200) (324 224) (300 224))
            '((324 200) (324 224) (300 224) (300 200)))
  (let ((r (rpc s "view")))
    (check "a loop inside the room is an obstruction"
           (map (lambda (a) (field a "obstruction")) (areas r)) '(#f #t))
    (check "no checks" (view-value r "issues") '()))
  (let ((r (rpc s "rename-section" "Area 1" "Pillar")))
    (check "areas are named" (map (lambda (a) (field a "name")) (areas r)) '("Room" "Pillar")))
  (rpc s "add-label" "Main entrance" 360 -12)
  (let ((r (rpc s "add-label" "Thermostat" 10 470 6)))
    (check "labels" (map (lambda (l) (field l "text")) (view-value r "labels"))
           '("Main entrance" "Thermostat")))
  (let ((r (rpc s "move-label" 0 360 -18)))
    (check "label moved" (= (field (car (view-value r "labels")) "y") -18) #t))
  (check "a label needs text" (reply-ok? (rpc s "set-label-text" 1 "")) #f)
  (check "no such label" (reply-ok? (rpc s "move-label" 5 0 0)) #f)
  (let ((r (rpc s "delete-label" 1)))
    (check "label deleted" (length (view-value r "labels")) 1))
  (check "feet or metres only" (reply-ok? (rpc s "set-venue-units" "furlongs")) #f)
  (check "metres" (view-value (rpc s "set-venue-units" "metres") "units") "metres")
  (check "not a module command" (reply-ok? (rpc s "set-venue-name" "")) #f)
  (let ((p (temp "hall.rjv")))
    (check "save as a venue" (reply-ok? (rpc s "save-as" p #t)) #t)
    (check "not as a layout" (reply-ok? (rpc s "save-as" (temp "hall.rjl") #t)) #f)
    (let* ((s2 (make-session)) (r (rpc s2 "open" p)))
      (check "opens as a venue" (view-value r "kind") "venue")
      (check "with its areas and label"
             (list (length (areas r)) (length (view-value r "labels"))) '(2 1))
      (rpc s2 "set-venue-name" "Fire hall, upstairs")
      (rpc s2 "save" #f)
      (check "saving a change raises the revision" (value (load-document p) 'revision) 2))
    (let ((l (make-session)))
      (rpc l "new-layout" "Show")
      (check "a module is not a venue"
             (reply-ok? (rpc l "layout-venue" (temp "mods/a.rjm"))) #f)
      (let* ((r (rpc l "layout-venue" p)) (v (view-value r "venue")))
        (check "layout has the venue" (field v "name") "Fire hall, upstairs")
        (check "its walls" (length (keep (lambda (k) (equal? (field k "kind") "edge"))
                                         (field v "strokes")))
               8))
      (let ((lp (temp "show.rjl")))
        (rpc l "save-as" lp #t)
        (check "a layout keeps its venue's copy"
               (value (layout-venue (load-document lp)) 'name) "Fire hall, upstairs"))
      (check "venue taken away" (view-value (rpc l "layout-venue" "") "venue") 'null))))

;;; --- printing ---------------------------------------------------------------

(check "pdf numbers"
       (map pdf-num '(1.0 -0.004 2.5 0.05 -12.346 1e-7 123456.0))
       '("1" "0" "2.5" "0.05" "-12.35" "0" "123456"))
(check "text width" (text-width "AB" 10) 13.34)
(check "text escaped and in WinAnsi"
       (let ((t (pdf-text 0 0 10 "a(b)\\ é—")))
         (and (substring-index "(a\\(b\\)\\\\ \\351\\227) Tj" t) #t))
       #t)

;; Every object the cross-reference table lists starts where it says.
(define (pdf-sound? path)
  (let* ((t (call-with-input-file path (lambda (p) (read-string #f p)) #:binary))
         (sx (substring-index "startxref\n" t))
         (xref (string->number (car (string-split (substring t (+ sx 10)) "\n"))))
         (lines (string-split (substring t xref) "\n"))
         (count (string->number (cadr (string-split (cadr lines) " "))))
         (offsets (map (lambda (l) (string->number (car (string-split l " "))))
                       (list-tail (take* lines (+ 3 (- count 1))) 3))))
    (and (string-prefix? "%PDF-1.4\n" t)
         (string-suffix? "%%EOF\n" t)
         (string-prefix? "xref" (substring t xref))
         (let loop ((os offsets) (i 1))
           (or (null? os)
               (and (string-prefix? (sprintf "~a 0 obj" i) (substring t (car os)))
                    (loop (cdr os) (+ i 1))))))))
(define (fld r key) (cdr (assoc key r)))
(define (take* l n) (if (or (= n 0) (null? l)) '() (cons (car l) (take* (cdr l) (- n 1)))))
(define (string-prefix? a b) (and (<= (string-length a) (string-length b))
                                  (string=? a (substring b 0 (string-length a)))))
(define (string-suffix? a b) (and (<= (string-length a) (string-length b))
                                  (string=? a (substring b (- (string-length b) (string-length a))))))

(let ((s (make-session)))
  (rpc s "new-layout" "Show")
  (check "nothing to print" (reply-error (rpc s "print-pdf" (temp "empty.pdf"))) "there is nothing to print yet")
  (rpc s "layout-add" (vector (temp "mods/a.rjm") (temp "mods/b.rjm")))
  (let* ((r (rpc s "layout-venue" (temp "hall.rjv")))
         (b (view-value r "block")))
    (check "data block" (cons (fld b "title") (fld b "rows"))
           (list "Show" '("Venue" "Fire hall, upstairs") '("Drawn by" "")
                 (list "Date" (cadr (list-ref (fld b "rows") 2)))
                 '("Modules" "2")))
    (check "dated as a date" (string-length (cadr (list-ref (fld b "rows") 2))) 10)
    (check "letter paper to start" (view-value r "paper") "letter"))
  (check "drawn by" (view-value (rpc s "set-drawn-by" "Pat") "drawnBy") "Pat")
  (check "paper" (view-value (rpc s "set-paper" "a4") "paper") "a4")
  (check "no such paper" (reply-ok? (rpc s "set-paper" "foolscap")) #f)
  (let ((lp (temp "printed.rjl")))
    (rpc s "save-as" lp #t)
    (check "kept after the name"
           (take* (map car (cdr (load-document lp))) 4) '(format-version name drawn-by paper)))
  (rpc s "set-paper" "letter")
  (check "letter is the default, so not stored" (entry (session-doc s) 'paper) #f)
  (let ((r (rpc s "print-pdf" (temp "show"))))
    (check "printed" (reply-ok? r) #t)
    (check "named .pdf" (cdr (assoc "path" r)) (temp "show.pdf"))
    (check "filling the sheet, in metric, as the venue is in metres" (cdr (assoc "scale" r)) "1:71")
    (check "a sound PDF" (pdf-sound? (temp "show.pdf")) #t))
  (check "asks before replacing" (reply-error (rpc s "print-pdf" (temp "show.pdf")))
         (string-append "exists: " (temp "show.pdf")))
  (check "replaces when told" (reply-ok? (rpc s "print-pdf" (temp "show.pdf") #t)) #t)
  (check "only to a PDF" (reply-ok? (rpc s "print-pdf" (temp "show.txt"))) #f)
  ;; Exported for XTrackCAD, with the venue on a layer of its own.
  (let ((r (rpc s "export-xtc" (temp "show"))))
    (check "exported" (reply-ok? r) #t)
    (check "named .xtc" (cdr (assoc "path" r)) (temp "show.xtc"))
    (check "modules counted" (cdr (assoc "modules" r)) 2)
    (check "venue layer"
           (and (member "LAYERS 0 1 0 1 0 0 0 0 0 \"Venue - Fire hall, upstairs\""
                        (call-with-input-file (temp "show.xtc") read-lines))
                #t)
           #t))
  (check "asks before replacing an export" (reply-error (rpc s "export-xtc" (temp "show.xtc")))
         (string-append "exists: " (temp "show.xtc")))
  (check "only to .xtc" (reply-ok? (rpc s "export-xtc" (temp "show.txt"))) #f)
  (check "a layout goes only to .xtc" (reply-ok? (rpc s "export-xtc" (temp "show.xti"))) #f)
  (let ((l (load-document (temp "printed.rjl"))))
    (check "a sheet straight from the layout"
           (print-layout l (temp "direct.pdf") #:paper 'a3 #:date "2026-01-02")
           '("1:48" #t))
    (check "and sound" (pdf-sound? (temp "direct.pdf")) #t)
    (check "the block's date and scale"
           (cdr (data-block l "2026-01-02" "1:50"))
           '(("Venue" "Fire hall, upstairs") ("Drawn by" "Pat") ("Date" "2026-01-02")
             ("Scale" "1:50") ("Modules" "2")))))

;; Narrow aisles on the sheet: measured, and named in the key.
(let* ((room (layout-set-venue (make-layout "Aisles") (new-venue "Hall" 240.0 180.0)))
       (l (car (add-placed (car (add-placed room mod-a '(30.0 30.0))) mod-a '(30.0 84.0))))
       (t (begin (print-layout l (temp "aisles.pdf")) (file-text (temp "aisles.pdf")))))
  (check "aisles measured on the sheet" (and (substring-index "(2' 6\") Tj" t) #t) #t)
  (check "and said so" (and (substring-index "aisles under 3' measured" t) #t) #t)
  (check "none, none said"
         (substring-index "aisles under"
                          (begin (print-layout room (temp "room.pdf")) (file-text (temp "room.pdf"))))
         #f)
  ;; As large as the sheet allows, in feet to the inch to a tenth; cropped to
  ;; the modules, larger still.
  (let* ((ft (lambda (r) (string->number (caddr (string-split (car r) "= ft")))))
         (whole (print-layout l (temp "whole.pdf")))
         (cropped (print-layout l (temp "crop.pdf") #:crop #t)))
    (check "the room fills the sheet" (car whole) "1 in = 2.2 ft")
    (check "cropped to the modules, larger" (< (ft cropped) (ft whole)) #t)
    (check "cropped, sound" (pdf-sound? (temp "crop.pdf")) #t)))

;; Chosen in the layout, kept in the file.
(let ((s (make-session)))
  (rpc s "new-layout" "Cropped")
  (check "whole room by default" (cdr (assoc "printCrop" (cdr (assoc "view" (rpc s "view"))))) #f)
  (rpc s "set-print-crop" #t)
  (check "just the modules" (list (value (session-doc s) 'print-crop)
                                  (cdr (assoc "printCrop" (cdr (assoc "view" (rpc s "view"))))))
         '(#t #t))
  (check "still valid" (document-errors (session-doc s)) '())
  (rpc s "set-print-crop" #f)
  (check "the whole room again, not stored" (entry (session-doc s) 'print-crop) #f))


(let ((s (make-session)))
  (check "no document" (cdr (assoc "view" (rpc s "view"))) 'null)
  (check "bad request survives"
         (reply-ok? (json-read (session-dispatch s "not json"))) #f)
  (check "unknown command"
         (substring-index "unknown command" (reply-error (rpc s "dance"))) 0)
  (check "edit before open" (reply-error (rpc s "undo")) "nothing to undo")
  (check "missing file" (reply-ok? (rpc s "open" "/no/such/file.rjm")) #f))

(let* ((s (make-session))
       (p (temp "session.rjm")))
  (save-document p (cornu-module))
  (let ((r (rpc s "open" p)))
    (check "open" (reply-ok? r) #t)
    (check "clean after open" (view-value r "dirty") #f)
    (check "view lists endplates" (length (view-value r "endplates")) 1)
    (check "view lists open end" (length (view-value r "openEnds")) 2)
    (check "view flattens track" (> (length (view-value r "polys")) 0) #t)
    (check "nothing to undo yet" (view-value r "canUndo") #f))
  (let ((r (rpc s "set-text" "owner" "Dab")))
    (check "edit dirties" (view-value r "dirty") #t)
    (check "owner" (view-value r "owner") "Dab")
    (check "can undo" (view-value r "canUndo") #t))
  (let ((r (rpc s "undo")))
    (check "undo restores" (view-value r "owner") "")
    (check "undo back to clean" (view-value r "dirty") #f)
    (check "can redo" (view-value r "canRedo") #t))
  (check "redo" (view-value (rpc s "redo") "owner") "Dab")
  (check "new edit clears redo"
         (begin (rpc s "undo")
                (view-value (rpc s "set-mss" "cascade") "canRedo"))
         #f)
  (check "bad mss refused, document kept"
         (reply-ok? (rpc s "set-mss" "both")) #f)
  (check "still cascade" (view-value (rpc s "view") "mss") "cascade")
  (check "needs power" (view-value (rpc s "set-needs-power" #t) "power") #t)
  (check "power undone" (view-value (rpc s "undo") "power") #f)
  (check "empty name refused" (reply-ok? (rpc s "set-text" "name" "")) #f)
  (let ((before (view-value (rpc s "view") "polys"))
        (p1 (rpc s "preview-cornu" 1 1 74.0 33.0)))
    (check "preview solves" (cdr (assoc "ok" p1)) #t)
    (check "preview reports radius" (> (cdr (assoc "minRadius" p1)) 0.0) #t)
    (check "preview changes nothing" (view-value (rpc s "view") "polys") before)
    (check "preview adds no undo"
           (begin (rpc s "undo") (rpc s "redo")
                  (view-value (rpc s "view") "mss"))
           "cascade"))
  (let ((r (rpc s "move-cornu-end" 1 1 74.0 33.0)))
    (check "move commits" (reply-ok? r) #t)
    (check "endplate moved in view"
           (cdr (assoc "x" (car (view-value r "endplates")))) 74))
  (let ((r (rpc s "save")))
    (check "save" (reply-ok? r) #t)
    (check "clean after save" (view-value r "dirty") #f)
    (check "revision rises" (view-value r "revision") 2))
  (check "file reloads" (module-revision (load-document p)) 2)
  (check "saved file has the move"
         (args (car (module-endplates (load-document p))) 'pos) '(74.0 33.0))
  (let ((r (rpc s "save")))
    (check "unchanged save keeps revision" (view-value r "revision") 2))
  (check "undo past a save is dirty"
         (view-value (rpc s "undo") "dirty") #t))

;; Importing never touches the source, and refuses to replace another file.
(let* ((s (make-session))
       (dir (current-directory))
       (src (fixture "module.xtc"))
       (absolute (if (absolute-pathname? src)
                     src
                     (make-pathname dir src)))
       (before (file-text absolute)))
  (change-directory temp-dir)
  (let ((r (rpc s "open" absolute)))
    (check "import opens" (reply-ok? r) #t)
    (check "import is unsaved" (view-value r "dirty") #t)
    (check "import is not the source" (substring-index ".rjm" (view-value r "path"))
           (- (string-length (view-value r "path")) 4))
    (check "proposed reach the UI"
           (cdr (assoc "proposed" (car (view-value r "endplates")))) #t))
  (let ((r (rpc s "confirm-all")))
    (check "confirm all"
           (map (lambda (e) (cdr (assoc "proposed" e))) (view-value r "endplates"))
           '(#f #f)))
  (check "import saves" (reply-ok? (rpc s "save")) #t)
  (check "first save keeps revision 1" (view-value (rpc s "view") "revision") 1)
  (let ((other (make-session)))
    (rpc other "open" absolute)
    (check "will not replace another file"
           (substring-index "exists:" (reply-error (rpc other "save"))) 0)
    (check "unless told to" (reply-ok? (rpc other "save" #t)) #t))
  (change-directory dir)
  (check "source untouched" (file-text absolute) before))

;; A new module is a blank sheet: one section, no outline, nothing drawn,
;; until a loop of edges makes the section, which keeps the name.
(let* ((s (make-session))
       (at (lambda (x y) (list (cons "x" x) (cons "y" y) (cons "tol" 0.01))))
       (r (rpc s "new" "Sheet"))
       (->list (lambda (v) (if (vector? v) (vector->list v) v)))
       (names (lambda (r) (map (lambda (x) (cdr (assoc "name" x))) (->list (view-value r "sections"))))))
  (check "a blank new module" (reply-ok? r) #t)
  (check "its one section" (names r) '("main"))
  (check "nothing drawn" (length (->list (cdr (assoc "points" (view-value r "sketch"))))) 0)
  (for-each (lambda (a b) (rpc s "add-line" (apply at a) (apply at b) "edge"))
            '((0.0 0.0) (48.0 0.0) (48.0 24.0) (0.0 24.0))
            '((48.0 0.0) (48.0 24.0) (0.0 24.0) (0.0 0.0)))
  (let ((r (rpc s "view")))
    (check "a loop drawn is main" (names r) '("main"))
    (check "with its corners" (length (->list (cdr (assoc "corners" (car (->list (view-value r "sections"))))))) 4)))

(let* ((s (make-session)) (dir (current-directory)))
  (change-directory temp-dir)
  (check "new needs a name" (reply-ok? (rpc s "new" "" 48 24)) #f)
  (check "new needs a size" (reply-ok? (rpc s "new" "x" 0 24)) #f)
  (let ((r (rpc s "new" "Blank" 48 24)))
    (check "new opens" (reply-ok? r) #t)
    (check "new is unsaved" (view-value r "dirty") #t)
    (check "new has no history" (view-value r "canUndo") #f))
  (rpc s "add-endplate-on-edge" "main" 3)
  (let ((r (rpc s "add-endplate-on-edge" "main" 1)))
    (check "edge endplates" (length (view-value r "endplates")) 2)
    (check "leads open" (length (view-value r "openEnds")) 4))
  (let ((p (rpc s "preview-flex" (open-end 1 1) (open-end 2 1))))
    (check "flex preview" (cdr (assoc "ok" p)) #t)
    (check "flex preview changes nothing"
           (length (view-value (rpc s "view") "openEnds")) 4))
  (let ((r (rpc s "add-flex" (open-end 1 1) (open-end 2 1))))
    (check "flex over the wire" (reply-ok? r) #t)
    (check "joined" (length (view-value r "openEnds")) 2)
    (check "joined view reports" (view-value r "joints") '()))
  (check "undo flex" (length (view-value (rpc s "undo") "openEnds")) 4)
  (rpc s "redo")
  (check "save new module" (reply-ok? (rpc s "save")) #t)
  (check "saved beside us" (and (file-exists? "Blank.rjm") #t) #t)
  (check "reload" (length (open-ends (load-document "Blank.rjm"))) 2)
  (change-directory dir))


;;; --- construction lines and snapping ----------------------------------------

(define (near? a b) (< (abs (- a b)) 1e-6))
(define (kinds-of m) (map constraint-kind (sketch-entries m)))
(define (count-kind m k) (length (keep (lambda (x) (eq? x k)) (kinds-of m))))
(define (snap-at m x y #!optional (tol 1.0) self (anchors '()))
  (let ((s (find-snap m x y tol self anchors)))
    (and s (list (snap-kind s) (snap-x s) (snap-y s)))))
(define (pt m id) (cdr (assv id (map cdr (entries (entry m 'sketch) 'point)))))
(define (field r key) (cdr (assoc key r)))
(define (vector->list* v) (car (if (vector? v) (vector->list v) v)))

(let ((m (new-module "Snap" 48.0 24.0)))
  (check "corner beats edge" (snap-at m 0.4 0.3) '(point 0.0 0.0))
  (check "midpoint of an edge" (snap-at m 24.3 0.4) '(midpoint 24.0 0.0))
  (check "on an edge" (snap-at m 10.0 0.5) '(on-line 10.0 0.0))
  (check "nothing near" (snap-at m 10.0 10.0) #f)
  (check "zero reach turns it off" (snap-at m 0.0 0.0 0.0) #f)
  (check "foot of a perpendicular"
         (snap-at m 11.0 0.9 1.5 #f '((#f 10.0 12.0))) '(perpendicular 10.0 0.0))
  (check "level with the start"
         (snap-at m 30.0 12.4 1.0 #f '((#f 10.0 12.0))) '(horizontal 30.0 12.0))
  ;; A centerline, from midpoint to midpoint.
  (let* ((l (add-line m '(0.2 12.2 1.0) '(47.8 11.9 1.0))))
    (check "line recorded" (length (drawn-lines l)) 1)
    (check "line valid" (document-errors l) '())
    (check "midpoints tie both ends" (count-kind l 'midpoint) 2)
    (check "no new freedom" (dof-of l) 0)
    (check "sections untouched" (length (args (car (module-sections l)) 'corners)) 4)
    (let* ((wider (set-dimension l 7 40.0))
           (ids (cdr (car (drawn-lines wider)))))
      (check "line follows the design" (near? (cadr (pt wider (car ids))) 20.0) #t)
      (check "other end too" (near? (cadr (pt wider (cadr ids))) 20.0) #t))
    (check "lines cross another line"
           (snap-at (add-line l '(24.0 0.3 1.0) '(24.0 23.7 1.0)) 24.4 12.3)
           '(intersection 24.0 12.0))
    (let ((crossed (add-line l '(10.0 0.2 1.0) '(10.0 23.8 1.0))))
      (check "intersection" (snap-at crossed 10.3 12.3) '(intersection 10.0 12.0))
      (check "two lines" (length (drawn-lines crossed)) 2))
    (let ((p (make-pathname temp-dir "lined.rjm")))
      (save-document p l)
      (check "line round trip" (load-document p) l))
    (let ((gone (delete-line l (car (car (drawn-lines l))))))
      (check "line gone" (drawn-lines gone) '())
      (check "its ends gone" (length (entries (entry gone 'sketch) 'point)) 4)
      (check "its constraints gone" (count-kind gone 'midpoint) 0))
    (check-error "no such line" "no line" (lambda () (delete-line l 9))))
  ;; An end on a corner shares it, and deleting the line leaves the corner.
  (let* ((l (add-line m '(0.1 0.1 1.0) '(30.0 15.0 0.0))))
    (check "shared corner" (cadr (car (drawn-lines l))) 1)
    (check "free end adds two freedoms" (dof-of l) 2)
    (check "corner survives" (length (entries (entry (delete-line l (car (car (drawn-lines l)))) 'sketch) 'point)) 4))
  (check-error "zero length" "two different ends"
               (lambda () (add-line m '(0.1 0.1 1.0) '(0.0 0.0 0.0)))))

;; Dragging a free line end ties it where it lands.
(let* ((m (add-line (new-module "D" 48.0 24.0) '(0.0 12.0 1.0) '(20.0 20.0 0.0)))
       (free (caddr (car (drawn-lines m))))
       (r (move-point-snapped m free 24.2 0.3 1.0)))
  (check "drop snaps" (snap-kind (cadr r)) 'midpoint)
  (check "nothing refused" (caddr r) '())
  (check "constraint added" (count-kind (car r) 'midpoint) 2)
  (let ((plain (move-point-snapped m free 24.2 0.3 0.0)))
    (check "tolerance 0 leaves it free" (cadr plain) #f)
    (check "exactly where dropped" (pt (car plain) free) '(24.2 0.3)))
  (check "no snap to its own line or neighbour"
         (find-snap m 0.0 12.0 0.5 free (list (list 5 0.0 12.0))) #f))

;; Points already held to one line are half coincident; tying them is still
;; taken, for where they lie along it. Tied again, nothing new is added.
(let* ((m (add-line (add-line (new-module "H" 48.0 24.0) '(5.0 8.0 0.0) '(20.0 8.0 0.0))
                    '(30.0 15.0 0.0) '(22.0 8.0 0.0)))
       (ls (drawn-lines m))
       (q1 (caddr (car ls))) (q2 (caddr (cadr ls)))
       (level (add-constraint m 'horizontal (list q1 q2)))
       (tied (add-constraint level 'coincident (list q1 q2))))
  (check "half coincident taken" (count-kind tied 'coincident) (+ 1 (count-kind level 'coincident)))
  (check "half coincident meets" (pt tied q1) (pt tied q2))
  (check-error "tied twice" "coincident"
               (lambda () (add-constraint tied 'coincident (list q2 q1)))))

;; Lines or arcs drawn twice over are noted, and a corner where an edge lies
;; doubled still comes out, taking the extra with it.
(let* ((m (new-module "D" 48.0 24.0))
       (a (insert-outline-vertex m "main" 0 24.0 0.0))
       (c (list-ref (args (car (module-sections a)) 'corners) 1))
       (twice (add-line a '(24.0 0.0 0.5) '(48.0 0.0 0.5) 'edge))
       (corners (lambda (x) (args (car (module-sections x)) 'corners))))
  (check "no doubles at first" (doubled-lines a) '())
  (check "edge drawn twice found" (map car (doubled-lines twice)) '(line))
  (check "the corner says what uses it"
         (map car (point-uses twice c)) '(section line line line))
  (let ((off (delete-many twice (list (list 'corner c)))))
    (check "doubled corner comes out" (length (corners off)) 4)
    (check "nothing doubled after" (doubled-lines off) '()))
  (let* ((l (add-line a '(5.0 5.0 0.0) '(10.0 10.0 0.0)))
         (ln (car (drawn-lines l)))
         (both (delete-many l (list (list 'line (car ln)) (list 'point (cadr ln))
                                    (list 'point c)))))
    (check "points swept up with others pass quietly"
           (list (length (drawn-lines both)) (length (args (car (module-sections both)) 'corners)))
           '(0 4)))
  (check-error "line end is not loose" "belongs to"
               (lambda () (let ((l (add-line a '(5.0 5.0 0.0) '(10.0 10.0 0.0))))
                            (delete-many l (list (list 'point (caddr (car (drawn-lines l))))))))))

;; The note for lines drawn twice shows in the view.
(let* ((s (make-session))
       (p (temp "double.rjm"))
       (m (add-line (add-line (new-module "N" 48.0 24.0) '(5.0 5.0 0.0) '(20.0 5.0 0.0))
                    '(5.0 5.0 0.5) '(20.0 5.0 0.5))))
  (save-document p m)
  (let* ((issues (view-value (rpc s "open" p) "issues"))
         (doubled (car (keep (lambda (i) (substring-index "on top" (cdr (assoc "text" i)))) issues)))
         (marks (cdr (assoc "marks" doubled)))
         (plate (keep (lambda (i) (substring-index "Endplate" (cdr (assoc "where" i))))
                      (view-value (rpc (make-session) "open" (fixture "sample.rjm")) "issues"))))
    (check "doubled note marks both lines"
           (sort (let ((v (cdr (assoc "lines" marks)))) (if (vector? v) (vector->list v) v)) <)
           (sort (map car (drawn-lines m)) <))
    (check "endplate issue marks its endplate"
           (and (pair? plate)
                (null? (keep (lambda (i) (let ((k (assoc "plates" (cdr (assoc "marks" i)))))
                                           (not (and k (= (length (let ((v (cdr k))) (if (vector? v) (vector->list v) v))) 1)))))
                             plate)))
           #t))
  (check "doubled note shown"
         (and (substring-index "lie on top of each other"
                               (apply string-append
                                      (map (lambda (i) (cdr (assoc "text" i)))
                                           (view-value (rpc s "open" p) "issues"))))
              #t)
         #t)
  (let ((r (rpc s "add-dimension" "length" (vector 1 3))))
    (check "session adds a driven dimension" (field r "driven") #t)
    (check "and says so" (and (substring-index "measures" (field r "note")) #t) #t)
    (let ((c (let ((v (cdr (assoc "constraints" (view-value r "sketch"))))) (car (reverse (if (vector? v) (vector->list v) v))))))
      (check "view marks it driven" (field c "driven") #t)
      (check "driving again refused"
             (reply-ok? (rpc s "set-driven" (field c "id") #f)) #f))))

;; Several points tied at once, each to the first; those already tied are passed.
(let* ((m (add-line (add-line (add-line (new-module "P" 48.0 24.0)
                                        '(5.0 5.0 0.0) '(10.0 10.0 0.0))
                              '(15.0 5.0 0.0) '(10.5 10.0 0.0))
                    '(10.0 18.0 0.0) '(10.2 10.3 0.0)))
       (ends (map caddr (drawn-lines m)))
       (tied (tie-points m ends)))
  (check "tied all" (count-kind tied 'coincident) (+ 2 (count-kind m 'coincident)))
  (check "tied in one place" (map (lambda (id) (pt tied id)) ends)
         (map (lambda (id) (pt tied (car ends))) ends))
  (check "tied again passes over" (count-kind (tie-points (add-constraint m 'coincident (list (car ends) (cadr ends))) ends) 'coincident)
         (+ 2 (count-kind m 'coincident)))
  (check-error "nothing to tie" "already tied"
               (lambda () (tie-points tied ends))))

;; Track ends tied together are made one point, so that the track meets: a
;; turnout begun at the end of a straight is found as one, not as a crossing.
(let* ((m (add-line (add-line (new-module "W" 48.0 24.0) '(4.0 12.0 0.0) '(10.0 12.0 0.0) #t)
                    '(12.0 12.0 0.0) '(20.0 12.0 0.0) #t))
       (lead (car (drawn-lines m))) (main (cadr (drawn-lines m)))
       (tied (tie-points m (list (caddr lead) (cadr main))))
       (lines (drawn-lines tied)))
  (check "weld: one point" (caddr (car lines)) (cadr (cadr lines)))
  (check "weld: the constraint goes with it" (count-kind tied 'coincident) (count-kind m 'coincident))
  (check "weld: the other point goes" (assv (cadr main) (map cdr (entries (entry tied (quote sketch)) (quote point)))) #f)
  (check "weld: valid" (document-errors tied) '())
  ;; A curve leaving there makes a turnout.
  (let ((t (add-tangent-arc tied (list 10.0 12.0 0.1) (list 20.0 10.0 0.0))))
    (check "weld: a turnout, not a crossing" (map car (track-junctions t)) '(turnout)))
  ;; Construction keeps its points, held by the constraint.
  (let* ((c (add-line (add-line (new-module "C" 48.0 24.0) '(4.0 12.0 0.0) '(10.0 12.0 0.0))
                      '(12.0 12.0 0.0) '(20.0 12.0 0.0)))
         (a (car (drawn-lines c))) (b (cadr (drawn-lines c)))
         (ct (tie-points c (list (caddr a) (cadr b)))))
    (check "weld: not construction" (count-kind ct 'coincident) (+ 1 (count-kind c 'coincident))))
  ;; Opening a file with ends held so welds them.
  (let* ((path (temp "loose.rjm"))
         (s (make-session)))
    (save-document path (add-line (new-module "L" 48.0 24.0) '(4.0 12.0 0.0) '(10.0 12.0 0.0) #t))
    ;; Written by hand: a second straight, its start held to the first's end.
    (let* ((doc (load-document path))
           (sk (entry doc 'sketch))
           (end (caddr (car (drawn-lines doc))))
           (doc2 (map (lambda (x)
                        (if (and (pair? x) (eq? (car x) 'sketch))
                            (append sk (list '(point 90 10.0 12.0) '(point 91 20.0 12.0)
                                             '(line 90 90 91 track)
                                             (list 'constraint 90 'coincident end 90)))
                            x))
                      doc)))
      (save-document path doc2)
      (rpc s "open" path)
      (check "weld: on opening" (map (lambda (l) (list (cadr l) (caddr l))) (drawn-lines (session-doc s)))
             (list (list (cadr (car (drawn-lines doc))) end) (list end 91))))))

;; An arc centre dropped where another lies, close to where it was, snaps and
;; is tied there.
(let* ((m (add-arc (new-module "C" 48.0 24.0) '(10.0 10.0 0.0) '(30.0 10.0 0.0) 20.0 20.0))
       (m (add-arc m '(14.0 10.001 0.0) '(26.0 10.001 0.0) 20.0 16.001))
       (arcs (sketch-arcs m))
       (c1 (cadr (car arcs))) (c2 (cadr (cadr arcs)))
       (r (move-point-snapped m c2 20.0 10.001 0.5)))
  (check "centre snaps near itself" (snap-kind (cadr r)) (quote point))
  (check "centres tied" (pt (car r) c2) (pt (car r) c1))
  (check "centre tie not refused" (caddr r) '()))

;; A tie that already holds through others is no refusal, and the move happens.
(let* ((m (add-line (new-module "R" 48.0 24.0) '(0.0 12.0 1.0) '(20.0 12.2 1.0)))
       (free (caddr (car (drawn-lines m))))
       (r (move-point-snapped m free 47.9 12.1 1.0)))
  (check "tied level on the way" (count-kind m 'horizontal) 3)
  (check "held tie not refused" (caddr r) '())
  (check "still moved" (pt (car r) free) '(48.0 12.0)))

;; Corners that lines use survive merging and corner deletion.
(let* ((m (new-module "M" 48.0 24.0))
       (a (insert-outline-vertex m "main" 0 24.0 0.0))
       (b (insert-outline-vertex a "main" 3 24.0 24.0))
       (split (split-section b "main" 1 4))
       (lined (add-line split '(24.0 0.1 0.5) '(10.0 10.0 0.0)))
       (merged (merge-sections lined "main" "section-1")))
  (check "line survives a merge" (length (drawn-lines merged)) 1)
  (check "merged valid" (document-errors merged) '())
  (check "its point survives" (and (assv 5 (map cdr (entries (entry merged 'sketch) 'point))) #t) #t)
  (let* ((fresh (add-line b '(24.0 0.1 0.5) '(10.0 10.0 0.0)))
         (off (delete-outline-vertex fresh "main" 1)))
    (check "corner leaves the ring" (length (args (car (module-sections off)) 'corners)) 5)
    (check "the line keeps its end" (and (assv 5 (map cdr (entries (entry off 'sketch) 'point))) #t) #t)))

;; Through the session, as the UI calls it.
(let ((s (make-session)))
  (rpc s "new" "Live" 48 24)
  (check "session snap" (field (field (rpc s "snap" 24.1 0.2 1.0) "snap") "kind")
         "midpoint")
  (check "session snap off" (field (rpc s "snap" 24.1 0.2 0) "snap") 'null)
  (rpc s "add-line" '(("x" . 24.1) ("y" . 0.2) ("tol" . 1.0))
                    '(("x" . 24.1) ("y" . 23.8) ("tol" . 1.0)))
  (let ((v (session-view s)))
    (check "one undo per line" (length (drawn-lines (session-doc s))) 1)
    (check "view lists lines, edges too"
           (vector-length (cdr (assoc "lines" (cdr (assoc "sketch" v))))) 5))
  (let* ((free (cdr (assoc "b" (last-of (field (field (view-of (rpc s "view")) "sketch") "lines")))))
         (r (rpc s "preview-point" free 24.0 11.8 0)))
    (check "preview without a snap" (field r "snap") 'null)
    (check "drop reply has a note" (field (rpc s "move-point" free 24.0 23.9 1.0) "note") ""))
  (rpc s "undo") (rpc s "undo")
  (check "undo removes the line and its points" (dof-of (session-doc s)) 0)
  (check "undone" (drawn-lines (session-doc s)) '()))

;; The flattened polygon need not land on an arc's highest point, hence 0.05 below.
;;; --- arcs --------------------------------------------------------------------

(define (arc-of m) (car (sketch-arcs m)))
(define (poly-of m) (section-polygon (entry m 'sketch) (car (module-sections m))))
(define (max-y pts) (apply max (map cadr pts)))
(define (implicit-ok? m)
  (let* ((a (arc-of m)) (c (pt m (cadr a))))
    (near? (dist c (pt m (caddr a))) (dist c (pt m (cadddr a))))))

(let* ((m (new-module "Arc" 48.0 24.0))
       (curved (make-arc m 3 4)))              ; the top edge
  (check "curved valid" (document-errors curved) '())
  (check "one arc" (length (sketch-arcs curved)) 1)
  (check "only its depth is free" (dof-of curved) 1)
  (check "corners stay corners" (args (car (module-sections curved)) 'corners) '(1 2 3 4))
  (check "bulges outward" (< (abs (- (max-y (poly-of curved)) 30.0)) 0.05) #t)
  (check "polygon has more points" (> (length (poly-of curved)) 8) #t)
  (check-error "not twice" "already an arc" (lambda () (make-arc curved 3 4)))
  (check-error "needs an edge" "straight edge" (lambda () (make-arc m 1 3)))
  (check-error "no endplate on an arc" "straight edge"
               (lambda () (add-endplate-on-edge curved "main" 2)))
  (let* ((p (make-pathname temp-dir "arc.rjm")))
    (save-document p curved)
    (check "arc round trip" (load-document p) curved))
  ;; A radius settles it, and the ends stay put.
  (let* ((a (arc-of curved))
         (r (add-constraint curved 'radius (list (cadr a) (caddr a)) 40.0)))
    (check "radius settles the arc" (dof-of r) 0)
    (check "radius met" (near? (dist (pt r (cadr a)) (pt r (caddr a))) 40.0) #t)
    (check "corner held" (pt r 3) '(48.0 24.0))
    (check "implicit held" (implicit-ok? r) #t)
    (let ((wider (set-dimension r 6 60.0)))
      (check "still valid after a resize" (implicit-ok? wider) #t)
      (check "radius survives a resize"
             (near? (dist (pt wider (cadr a)) (pt wider 3)) 40.0) #t)))
  ;; Pulling the arc through a point.
  (let* ((a (arc-of curved))
         (c (arc-pull curved (car a) 24.0 33.0))
         (moved (apply move-sketch-point c)))
    (check "pulled through the point" (< (abs (- (max-y (poly-of moved)) 33.0)) 0.05) #t)
    (check "same way, same ends" (arc-of (car c)) a)
    (check "holds near the chord" (arc-pull curved (car a) 24.0 24.2) #f)
    ;; Past the chord it bends the other way, into the section.
    (let* ((f (arc-pull curved (car a) 24.0 20.0))
           (flipped (apply move-sketch-point f))
           (b (arc-of flipped)))
      (check "ends swap" (list (caddr b) (cadddr b)) (list (cadddr a) (caddr a)))
      (check "centre crosses over" (> (cadr (pt flipped (cadr b))) 24.0) #t)
      (check "bows inward" (< (abs (polygon-area (poly-of flipped))) (* 48.0 24.0)) #t)
      (check "through the point"
             (near? (dist (pt flipped (cadr b)) '(24.0 20.0))
                    (dist (pt flipped (cadr b)) (pt flipped 3))) #t)
      (check "flipped valid" (document-errors flipped) '())
      (check "implicit held after flip" (implicit-ok? flipped) #t)
      ;; And back out again.
      (let ((back (apply move-sketch-point (arc-pull flipped (car a) 24.0 30.0))))
        (check "flips back" (arc-of back) (arc-of curved))
        (check "out again" (< (abs (- (max-y (poly-of back)) 30.0)) 0.05) #t))))
  ;; A tangent at an end would turn into a cusp, so it stops the flip.
  (let* ((a (arc-of curved))
         (t (add-constraint curved 'tangent (list (cadr a) 3 2 3))))
    (check-error "tangent stops a flip" "tangent"
                 (lambda () (arc-pull t (car a) 24.0 20.0))))
  ;; A corner on an arc cuts it in two about one centre.
  (let* ((cut (insert-outline-vertex curved "main" 2 24.0 29.0))
         (arcs (sketch-arcs cut)))
    (check "two arcs" (length arcs) 2)
    (check "same centre" (cadr (car arcs)) (cadr (cadr arcs)))
    (check "new corner on the circle" (near? (cadr (pt cut 6)) 30.0) #t)
    (check "cut valid" (document-errors cut) '()))
  ;; Straightening puts the edge back and drops the centre.
  (let ((flat (straighten-arc curved 1)))
    (check "arc gone" (sketch-arcs flat) '())
    (check "centre gone" (length (entries (entry flat 'sketch) 'point)) 4)
    (check "square again" (dof-of flat) 0)
    (check "polygon is corners" (length (poly-of flat)) 4))
  (check-error "no such arc" "no arc" (lambda () (delete-arc curved 9)))
  (let ((gone (delete-arc curved 1)))
    (check "deleting an outline arc opens the section"
           (and (entry (car (module-sections gone)) 'open) #t) #t)))

;; Lines bend into arcs too, and construction arcs are not edges.
(let* ((m (add-line (new-module "L" 48.0 24.0) '(10.0 10.0 0.0) '(30.0 10.0 0.0)))
       (bent (make-arc m 5 6)))
  (check "line becomes arc" (list (length (drawn-lines bent)) (length (sketch-arcs bent))) '(0 1))
  (check "outline untouched" (length (poly-of bent)) 4))

;; Drawing an arc from three points, in either direction.
(let* ((m (new-module "T" 48.0 24.0))
       (a (add-arc m '(10.0 10.0 0.0) '(30.0 10.0 0.0) 20.0 20.0))
       (b (add-arc m '(30.0 10.0 0.0) '(10.0 10.0 0.0) 20.0 20.0))
       (centre (lambda (x) (pt x (cadr (arc-of x))))))
  (check "three point centre" (and (near? (car (centre a)) 20.0) (near? (cadr (centre a)) 10.0)) #t)
  (check "same arc either way" (centre a) (centre b))
  (check "arc is construction" (length (poly-of a)) 4)
  (check-error "points in line" "in line"
               (lambda () (add-arc m '(10.0 10.0 0.0) '(30.0 10.0 0.0) 20.0 10.0)))
  (check-error "two ends" "two different ends"
               (lambda () (add-arc m '(10.0 10.0 0.0) '(10.0 10.0 0.0) 20.0 20.0)))
  ;; Snapping to it.
  (check "snap on arc" (car (snap-at a 20.0 19.8)) 'on-arc)
  (check "not off its end" (snap-at a 20.0 0.4 0.2) (snap-at m 20.0 0.4 0.2))
  (let* ((l (add-line a '(20.2 19.8 1.0) '(20.0 15.0 0.0))))
    (check "ties to the arc" (count-kind l 'on-arc) 1)
    (check "line crosses arc"
           (car (snap-at (add-line a '(4.0 16.0 0.0) '(36.0 16.0 0.0)) 12.1 16.1))
           'intersection)))

;; Tangency at a shared end.
(let* ((m (add-line (new-module "G" 48.0 24.0) '(10.0 10.0 0.0) '(20.0 10.5 0.0)))
       (p (caddr (car (drawn-lines m))))
       (a (add-arc m '(20.0 10.5 0.5) '(30.0 18.0 0.0) 27.0 12.0))
       (arc (arc-of a))
       (t (add-constraint a 'tangent (list (cadr arc) p 5 6))))
  (check "arc shares the line end"
         (and (memv p (cdr arc)) #t) #t)
  (check "tangent met" (< (abs (let* ((c (pt t (cadr arc))) (q (pt t p)) (a0 (pt t 5)) (b0 (pt t 6)))
                                 (+ (* (- (car q) (car c)) (- (car b0) (car a0)))
                                    (* (- (cadr q) (cadr c)) (- (cadr b0) (cadr a0))))))
                       1e-6) #t))

;; Merging keeps an arc's points, including its centre.
(let* ((m (new-module "M" 48.0 24.0))
       (a (insert-outline-vertex m "main" 0 24.0 0.0))
       (b (insert-outline-vertex a "main" 3 24.0 24.0))
       (split (split-section b "main" 1 4))
       (curved (make-arc split 3 6))
       (merged (merge-sections curved "main" "section-1")))
  (check "arc survives a merge" (length (sketch-arcs merged)) 1)
  (check "centre survives" (implicit-ok? merged) #t)
  (check "merged arc valid" (document-errors merged) '()))

;; Curved edges count in the checks.
(let* ((m (new-module "C" 48.0 24.0))
       (p (add-endplate-on-edge m "main" 3))
       (curved (make-arc p 3 4)))
  (check "checks run on a curved outline" (list? (module-issues curved)) #t))

;; Through the session.
(let ((s (make-session)))
  (rpc s "new" "Live" 48 24)
  (rpc s "make-arc" 3 4)
  (check "one undo for a curve" (length (sketch-arcs (session-doc s))) 1)
  (check "view lists arcs"
         (length (field (field (view-of (rpc s "view")) "sketch") "arcs")) 1)
  (check "pull preview" (field (rpc s "preview-arc" 1 24.0 32.0) "ok") #t)
  (check "pull near chord holds" (field (rpc s "preview-arc" 1 24.0 24.1) "ok") #f)
  (let ((r (rpc s "preview-arc" 1 24.0 20.0)))
    (check "pull past chord previews" (field r "ok") #t)
    (check "preview gives swapped ends" (field r "ends") (list 4 3)))
  (check "preview leaves the arc alone" (take-ends (arc-of (session-doc s))) '(3 4))
  (rpc s "move-arc" 1 24.0 20.0)
  (check "flipped through the session" (take-ends (arc-of (session-doc s))) '(4 3))
  (rpc s "undo")
  (check "one undo for a flip" (take-ends (arc-of (session-doc s))) '(3 4))
  (rpc s "move-arc" 1 24.0 32.0)
  (check "pulled" (< (abs (- (max-y (poly-of (session-doc s))) 32.0)) 0.05) #t)
  (rpc s "delete-arc" 1)
  (check "straight again" (sketch-arcs (session-doc s)) '())
  (rpc s "undo") (rpc s "undo") (rpc s "undo")
  (check "all undone" (sketch-arcs (session-doc s)) '()))

;;; --- track in the sketch -----------------------------------------------------

(define (point* x y #!optional (tol 0.0))
  (list (cons "x" x) (cons "y" y) (cons "tol" tol)))
(define (items-of m)
  (apply append (map (lambda (s) (keep (lambda (x) (and (pair? x) (memq (car x) '(straight curve cornu))))
                                       (cdr s)))
                     (module-sections m))))
(define (item-for m tag id)
  (let ((f (keep (lambda (x) (equal? (args x 'sketch) (list tag id))) (items-of m))))
    (and (pair? f) (car f))))
(define (home-of m tag id)
  (let ((f (keep (lambda (s) (pair? (keep (lambda (x) (and (pair? x) (equal? (args* x 'sketch) (list tag id))))
                                          (cdr s))))
                 (module-sections m))))
    (and (pair? f) (value (car f) 'name))))
(define (args* x key) (and (list? x) (entry x 'sketch) (args x key)))
(define (end-of item i) (list-ref (entries item 'end) i))
(define (close? a b) (< (abs (- a b)) 1e-6))
(define (close-pt? p q) (and (close? (car p) (car q)) (close? (cadr p) (cadr q))))
(define (kinds-of m) (map constraint-kind (entries (entry m 'sketch) 'constraint)))

(let* ((m (new-module "Track" 96.0 24.0))
       (one (add-line m '(10.0 12.0 0.0) '(30.0 12.0 0.0) #t))
       (l1 (car (drawn-lines one)))
       (s1 (item-for one 'line (car l1))))
  (check "track line marked" (track-line? l1) #t)
  (check "track line becomes an item" (car s1) 'straight)
  (check "item valid" (document-errors one) '())
  (check "ends where drawn" (args (end-of s1 0) 'pos) '(10.0 12.0))
  (check "first end faces west" (value (end-of s1 0) 'angle) 270.0)
  (check "second end faces east" (value (end-of s1 1) 'angle) 90.0)
  (check "construction makes no item"
         (length (items-of (add-line m '(10.0 2.0 0.0) '(30.0 2.0 0.0)))) 0)
  ;; Carrying on from the end goes straight on, and the two are joined.
  (let* ((two (add-line one '(30.0 12.0 0.5) '(50.0 13.0 0.0) #t))
         (l2 (cadr (drawn-lines two)))
         (s2 (item-for two 'line (car l2)))
         (s1 (item-for two 'line (car l1))))
    (check "shares the end" (cadr l2) (caddr l1))
    (check "carries straight on" (pt two (caddr l2)) '(50.0 12.0))
    (check "held in line" (and (memq 'parallel (kinds-of two)) #t) #t)
    (check "joined forward" (value (end-of s1 1) 'to) (value s2 'id))
    (check "joined back" (value (end-of s2 0) 'to) (value s1 'id))
    (check "leads at the open ends"
           (sort (map car (track-leads two)) <) (list (cadr l1) (caddr l2)))
    ;; A curve leaving it tangentially, turning left.
    (let* ((three (add-tangent-arc two '(50.0 12.0 0.5) '(70.0 22.0 0.0)))
           (a (car (sketch-arcs three)))
           (c (item-for three 'arc (car a)))
           (s2 (item-for three 'line (car l2))))
      (check "curve is track" (track-arc? a) #t)
      (check "curve centre" (pt three (cadr a)) '(50.0 37.0))
      (check "curve radius" (close? (value c 'radius) 25.0) #t)
      (check "curve item centre" (args c 'center) '(50.0 37.0))
      (check "runs anticlockwise from the join" (caddr a) (caddr l2))
      (check "tangent added" (and (memq 'tangent (kinds-of three)) #t) #t)
      (check "curve end faces back along the straight" (close? (value (end-of c 0) 'angle) 270.0) #t)
      (check "curve joined" (value (end-of c 0) 'to) (value s2 'id))
      (check "straight joined to curve" (value (end-of s2 1) 'to) (value c 'id))
      (check "curve drawn where the arc is"
             (let ((pts (cddr (car (item-polylines c)))))
               (or (close-pt? (car pts) '(70.0 22.0))
                   (close-pt? (car (reverse pts)) '(70.0 22.0)))) #t)
      (check "curve valid" (document-errors three) '())
      ;; Turning right instead puts the centre on the other side.
      (let ((right (add-tangent-arc two '(50.0 12.0 0.5) '(70.0 2.0 0.0))))
        (check "right turn centre" (pt right (cadr (car (sketch-arcs right)))) '(50.0 -13.0)))
      (check-error "tangent curve needs a track" "on a track"
                   (lambda () (add-tangent-arc two '(5.0 5.0 0.0) '(9.0 9.0 0.0))))
      (check-error "straight on is not a curve" "straight on"
                 (lambda () (add-tangent-arc two '(50.0 12.0 0.5) '(70.0 12.0 0.0))))
      ;; An easement from the curve's end, shaped by it.
      (let* ((four (add-cornu-track three '(70.0 22.0 0.5) '(90.0 30.0 0.0)))
             (k (car (sketch-cornus four)))
             (e (item-for four 'cornu (car k))))
        (check "easement item" (car e) 'cornu)
        (check "easement has a shape" (pair? (item-geometry-points e)) #t)
        (check "easement joined" (value (end-of e 0) 'to) (value c 'id))
        (check "easement takes the curve's radius"
               (close? (value (end-of e 0) 'radius) 25.0) #t)
        (check "easement valid" (document-errors four) '())
        (let ((wider (set-dimension four 6 100.0)))
          (check "untouched easement keeps its shape"
                 (args (item-for wider 'cornu (car k)) 'geometry) (args e 'geometry)))
        (let ((gone (delete-track four (value e 'id))))
          (check "easement deleted" (sketch-cornus gone) '())
          (check "its item goes" (item-for gone 'cornu (car k)) #f)
          (check "curve open again" (entry (end-of (item-for gone 'arc (car a)) 1) 'to) #f))
        (let ((p (make-pathname temp-dir "track.rjm")))
          (save-document p four)
          (check "track round trip" (load-document p) four)))
      ;; Deleting the straight leaves the curve's end where it was.
      (let ((cut (delete-track three (value s2 'id))))
        (check "straight gone" (length (drawn-lines cut)) 1)
        (check "shared point stays" (pt cut (caddr a)) '(50.0 12.0))
        (check "curve open at the cut" (entry (end-of (item-for cut 'arc (car a)) 0) 'to) #f)
        (check "tangent goes with it" (memq 'tangent (kinds-of cut)) #f))
      (check "snapping near track geometry"
             (and (find-snap three 70.1 22.1 0.5 #f '()) #t) #t)))
  ;; Construction and track, back and forth.
  (let ((off (set-track one 'line (car l1) #f)))
    (check "construction again" (track-line? (car (drawn-lines off))) #f)
    (check "no item then" (items-of off) '())
    (check "track again" (car (item-for (set-track off 'line (car l1) #t) 'line (car l1)))
           'straight))
  (let ((t (set-track (make-arc m 3 4) 'arc 1 #t)))
    (check "an outline arc can become track" (arc-kind (car (sketch-arcs t))) 'track)
    (check "which leaves its section open"
           (and (entry (car (module-sections t)) 'open) #t) #t)))

;; Sections are the areas edges close off.
(let* ((m (new-module "Loops" 48.0 24.0))
       (sk (lambda (m) (entry m 'sketch)))
       (names (lambda (m) (map (lambda (s) (value s 'name)) (module-sections m))))
       (open? (lambda (m) (map (lambda (s) (and (entry s 'open) #t)) (module-sections m)))))
  (check "a new module's outline is edge lines"
         (map line-kind (sketch-lines m)) '(edge edge edge edge))
  (check "and says its sections come from edges" (edges-make-sections? m) #t)
  ;; An edge across from side to side splits the sides there and makes two.
  (let* ((cut (add-line m '(24.0 0.1 0.5) '(24.0 23.9 0.5) 'edge))
         (secs (module-sections cut)))
    (check "an edge across makes two sections" (names cut) '("main" "section-1"))
    (check "neither open" (open? cut) '(#f #f))
    (check "the sides are split where it ends" (length (keep edge-line? (sketch-lines cut))) 7)
    (check "each half its share"
           (map (lambda (s) (abs (polygon-area (args s 'outline)))) secs) '(576.0 576.0))
    (check "one joint between them" (map (lambda (j) (args j 'sections)) (entries cut 'joint))
           '(("main" "section-1")))
    (check "cut valid" (document-errors cut) '())
    ;; Renamed, a section keeps its new name through later edits.
    (let ((west (rename-section cut "section-1" "west")))
      (check "renamed" (names west) '("main" "west"))
      (check "its joint follows" (map (lambda (j) (args j 'sections)) (entries west 'joint))
             '(("main" "west")))
      (check "keeps it after an edit" (names (set-dimension west 7 30.0)) '("main" "west"))
      (check "separable kept through renaming and edits"
             (value (entry (set-dimension (rename-section (set-separable cut "main" "section-1" #t)
                                                          "section-1" "west")
                                          7 30.0)
                           'joint)
                    'separable #f)
             #t)
      (check-error "names stay unique" "already a section"
                   (lambda () (rename-section west "west" "main")))
      (check-error "a name is needed" "needs a name"
                   (lambda () (rename-section west "west" ""))))
    (check "nothing open" (open-edges cut) '())
    ;; Taking the edge away again merges them, back under the first name.
    ;; The line across is the one whose ends are neither of the old corners.
    (let* ((across (car (keep (lambda (l) (not (or (memv (cadr l) '(1 2 3 4)) (memv (caddr l) '(1 2 3 4)))))
                              (sketch-lines cut))))
           (id (car across))
           (back (delete-line cut id)))
      (check "taking it away merges them" (names back) '("main"))
      (check "and its ends go from the sides" (length (keep edge-line? (sketch-lines back))) 4)
      (check "with what held them there" (length (entries (sk back) 'constraint)) 7)
      (check "no joint then" (entries back 'joint) '()))
    ;; Made construction, it no longer divides them.
    (let* ((across (car (keep (lambda (l) (not (or (memv (cadr l) '(1 2 3 4)) (memv (caddr l) '(1 2 3 4)))))
                              (sketch-lines cut))))
           (c (set-kind cut 'line (car across) 'construction)))
      (check "a construction line divides nothing" (names c) '("main"))
      (check "made an edge again, it divides" (names (set-kind c 'line (car across) 'edge))
             '("main" "section-1"))))
  ;; An edge that ends in the open closes nothing off.
  (let ((spur (add-line m '(24.0 0.1 0.5) '(24.0 12.0 0.0) 'edge)))
    (check "a spur makes no section" (names spur) '("main"))
    (check "the spur is open" (length (open-edges spur)) 1)
    (check "the section still closed" (open? spur) '(#f)))
  ;; Taking an outline edge away leaves the section open, not gone.
  (let* ((gap (delete-line m 3)))
    (check "a broken loop leaves the section" (names gap) '("main"))
    (check "marked open" (open? gap) '(#t))
    (check "its other edges are open" (length (open-edges gap)) 3)
    (check "closing it again" (open? (add-line gap '(48.0 24.0 0.5) '(0.0 24.0 0.5) 'edge)) '(#f)))
  ;; Edges crossing with no corner are pointed out.
  (let ((x (add-line (add-line m '(10.0 -5.0 0.0) '(10.0 5.0 0.0) 'edge)
                     '(5.0 3.0 0.0) '(15.0 3.0 0.0) 'edge)))
    (check "crossings found" (length (crossing-edges x)) 2)))

;; An older module's outlines become edges on its first edit.
(let* ((old (make-module "Old" sections:
                         (list (make-section "a" (cons 'outline '((0.0 0.0) (24.0 0.0) (24.0 12.0) (0.0 12.0))))
                               (make-section "b" (cons 'outline '((24.0 0.0) (48.0 0.0) (48.0 12.0) (24.0 12.0)))))))
       (e (ensure-sketch old)))
  (check "outlines become edges, shared ones once" (length (keep edge-line? (sketch-lines e))) 7)
  (let ((m (add-line e '(5.0 5.0 0.0) '(10.0 5.0 0.0))))
    (check "names kept" (map (lambda (s) (value s 'name)) (module-sections m)) '("a" "b"))
    (check "the shared edge is a joint" (map (lambda (j) (args j 'sections)) (entries m 'joint))
           '(("a" "b")))))

;; Lines and arcs are construction, track or edge, drawn as any and changed
;; between them freely, several at once.
(let* ((m (new-module "Kinds" 48.0 24.0))
       (e (add-line m '(10.0 30.0 0.0) '(20.0 30.0 0.0) 'edge))
       (l (last-of (sketch-lines e)))
       (items items-of))
  (check "drawn as edge" (line-kind l) 'edge)
  (check "an edge is no track" (items e) '())
  (check "construction has no mark" (line-kind (car (drawn-lines (add-line m '(1.0 1.0 0.0) '(5.0 1.0 0.0))))) 'construction)
  (let* ((a (add-arc e '(10.0 40.0 0.0) '(20.0 40.0 0.0) 15.0 42.0 'edge))
         (arc (car (sketch-arcs a))))
    (check "an arc drawn as edge" (arc-kind arc) 'edge)
    (let ((t (set-kinds a (list (list 'line (car l)) (list 'arc (car arc))) 'track)))
      (check "both made track" (map line-kind (drawn-lines t)) '(track))
      (check "the arc too" (map arc-kind (sketch-arcs t)) '(track))
      (check "and they are track items" (length (items t)) 2)
      (let ((c (set-kinds t (list (list 'line (car l)) (list 'arc (car arc))) 'construction)))
        (check "and back to construction" (map line-kind (drawn-lines c)) '(construction))
        (check "no items left" (items c) '())))
    (check "a bent edge line stays an edge"
           (map arc-kind (sketch-arcs (make-arc e (cadr l) (caddr l)))) '(edge)))
  (check-error "kinds are four" "construction, track, edge or drawing"
               (lambda () (set-kind e 'line (car l) 'fence))))

;; Endplates stand on the sketch, so they follow the benchwork.
(let* ((m (add-endplate-on-edge (new-module "Plates" 48.0 24.0) "main" 3))
       (e (car (module-endplates m)))
       (lead (item-for m 'line (car (car (drawn-lines m))))))
  (check "endplate on a point" (and (entry e 'point) #t) #t)
  (check "lead is sketch track" (car lead) 'straight)
  (check "endplate lists its lead" (args e 'track) (list (value lead 'id)))
  (check "lead is 4 in" (close? (dist (args (end-of lead 0) 'pos) (args (end-of lead 1) 'pos)) 4.0) #t)
  (check "endplate valid" (document-errors m) '())
  (check "lead fully held" (dof-of m) 0)
  (let* ((deeper (set-dimension m 7 30.0))
         (e2 (car (module-endplates deeper))))
    (check "endplate follows the edge" (args e2 'pos) '(0.0 15.0))
    (check "still faces out" (close? (value e2 'angle) 270.0) #t))
  (let ((no-lead (delete-track m (value lead 'id))))
    (check "endplate empty without its lead" (entries (car (module-endplates no-lead)) 'track) '())
    (check "its point stays" (and (assv (value e 'point) (map cdr (entries (entry no-lead 'sketch) 'point))) #t) #t)))

;; A second click on an edge with an endplate adds a track through it, at the
;; standard spacing, on the side clicked, and never within 4 in of the fascia.
;; The tracks stay centred, or at whatever offset they were given.
(let* ((m (add-endplate-on-edge (new-module "Double" 48.0 24.0) "main" 3))
       (two (add-endplate-on-edge m "main" 3 '(0.0 20.0)))
       (plates (module-endplates two))
       (e (car plates))
       (pts (map (lambda (id) (cdr (assv id (map cdr (entries (entry two 'sketch) 'point)))))
                 (args e 'point))))
  (check "still one endplate" (length plates) 1)
  (check "two points" (length (args e 'point)) 2)
  (check "two tracks" (length (entries e 'track)) 2)
  (check "toward the click" (close? (cadr (cadr pts)) 12.5625) #t)
  (check "the first makes room" (close? (cadr (car pts)) 11.4375) #t)
  (check "on the edge" (close? (car (cadr pts)) 0.0) #t)
  (check "the pair centred" (close? (cadr (args e 'pos)) 12.0) #t)
  (check "still square" (close? (value e 'angle) 270.0) #t)
  (check "double track held" (dof-of two) 0)
  (check "double track valid" (document-errors two) '())
  (check "no spacing issue"
         (keep (lambda (i) (substring-index "spacing" (caddr i))) (module-issues two)) '())
  (let* ((three (add-endplate-on-edge two "main" 3))
         (e3 (car (module-endplates three))))
    (check "a third on the roomier side" (length (args e3 'point)) 3)
    (check "third valid" (document-errors three) '())
    ;; Deleting a track takes its point off the endplate; the rest stay centred
    ;; and spaced, and nothing is left behind to delete.
    (let* ((sk-pts (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
           (ys (lambda (m)
                 (sort (map (lambda (id) (caddr (assv id (sk-pts m))))
                            (args (car (module-endplates m)) 'point))
                       <)))
           (by-y (lambda (m)
                   (sort (args (car (module-endplates m)) 'point)
                         (lambda (a b) (< (caddr (assv a (sk-pts m))) (caddr (assv b (sk-pts m))))))))
           (lead (lambda (m p)
                   (car (car (keep (lambda (l) (and (memv p (list (cadr l) (caddr l)))
                                                    (memq 'track (cdddr l))))
                                   (sketch-lines m))))))
           (pids (by-y three))
           (mid (delete-line three (lead three (cadr pids))))
           (outer (delete-line three (lead three (car pids)))))
      (check "a middle track goes" (args (car (module-endplates mid)) 'point)
             (keep (lambda (p) (not (eqv? p (cadr pids)))) (args (car (module-endplates three)) 'point)))
      (check "its point goes too" (assv (cadr pids) (sk-pts mid)) #f)
      (check "the others keep their spacing and centre"
             (map (lambda (y) (/ (round (* y 1e4)) 1e4)) (ys mid)) '(10.875 13.125))
      (check "middle gone, still held" (dof-of mid) 0)
      (check "an outer track goes"
             (map (lambda (y) (/ (round (* y 1e4)) 1e4)) (ys outer)) '(11.4375 12.5625))
      (check "outer gone, still held" (dof-of outer) 0)
      (check "outer gone, valid" (document-errors outer) '())
      (let ((none (delete-line (delete-line outer (lead outer (car (by-y outer))))
                               (lead outer (cadr (by-y outer))))))
        (check "the last track leaves the endplate a point"
               (length (args (car (module-endplates none)) 'point)) 1))))
  (let ((moved (set-dimension two 7 30.0)))
    (check "both follow the edge"
           (close? (cadr (args (car (module-endplates moved)) 'pos)) 15.0) #t))
  (let* ((y-of (lambda (m) (cadr (args (car (module-endplates m)) 'pos))))
         (ys (lambda (m)
               (map (lambda (id) (cadr (cdr (assv id (map cdr (entries (entry m 'sketch) 'point))))))
                    (args (car (module-endplates m)) 'point))))
         (first (set-endplate-offset two "A" 'first))
         (off (plate-offset-of first (car (module-endplates first)))))
    (check "first track on centre" (close? (car (ys first)) 12.0) #t)
    (check "the second beside it" (close? (cadr (ys first)) 13.125) #t)
    (check "first still held" (dof-of first) 0)
    (check "offset shown unsigned" (close? (abs (constraint-value off)) 0.5625) #t)
    (check "back to centre" (close? (y-of (set-endplate-offset first "A" 'centre)) 12.0) #t)
    (let ((far (set-dimension first (cadr off) 3.0)))
      (check "a typed offset keeps its side" (close? (y-of far) 15.0) #t)
      (check "a negative one crosses" (close? (y-of (set-dimension first (cadr off) -3.0)) 9.0) #t)
      (let ((three (add-endplate-on-edge far "main" 3)))
        (check "a third keeps the offset" (close? (y-of three) 15.0) #t)
        (check "three held" (dof-of three) 0)))
    (let* ((freed (delete-constraint two (cadr (plate-offset-of two (car (module-endplates two))))))
           (beside (add-endplate-on-edge freed "main" 3 '(0.0 2.0))))
      (check "freed, it slides" (dof-of freed) 1)
      (check "freed, the others stay put"
             (map (lambda (y) (/ (round (* y 1e4)) 1e4)) (sort (ys beside) <))
             '(10.3125 11.4375 12.5625))
      (check "the offset comes back" (close? (y-of (set-endplate-offset freed "A" 'centre)) 12.0) #t)
      ;; Any two points can be centred on a line the same way, by hand.
      (let* ((ids (args (car (module-endplates beside)) 'point))
             (lo (car (sort ids (lambda (a b) (< (caddr (assv a (map cdr (entries (entry beside 'sketch) 'point))))
                                                 (caddr (assv b (map cdr (entries (entry beside 'sketch) 'point)))))))))
             (hi (car (sort ids (lambda (a b) (> (caddr (assv a (map cdr (entries (entry beside 'sketch) 'point))))
                                                 (caddr (assv b (map cdr (entries (entry beside 'sketch) 'point)))))))))
             (ring (args (car (module-sections beside)) 'corners))
             (edge (list (list-ref ring 3) (list-ref ring 0)))
             (centred (add-constraint beside 'offset (list lo hi (car edge) (cadr edge)) 0.0)))
        (check "centred by hand" (map (lambda (y) (/ (round (* y 1e4)) 1e4)) (sort (ys centred) <))
               '(10.875 12.0 13.125))
        (check "centred by hand, held" (dof-of centred) 0)))))
;; Tracks spaced along an edge keep their order: the spacing is signed, so a
;; track dragged past its neighbour pushes it along rather than folding over it.
(let* ((m (add-endplate-on-edge (new-module "Fold" 48.0 24.0) "main" 3))
       (two (add-endplate-on-edge m "main" 3 '(0.0 20.0)))
       (pts (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
       (y (lambda (m id) (caddr (assv id (pts m)))))
       (ids (args (car (module-endplates two)) 'point))
       (lo (car ids)) (hi (cadr ids))
       (sp (keep (lambda (c) (eq? (constraint-kind c) 'spacing)) (entries (entry two (quote sketch)) (quote constraint))))
       (off (plate-offset-of two (car (module-endplates two))))
       (freed (delete-constraint two (cadr off))))
  (check "endplate tracks spaced along the edge" (length sp) 1)
  (check "the spacing is signed" (close? (abs (constraint-value (car sp))) 1.125) #t)
  (let ((dragged (move-sketch-point freed lo 0.0 16.0)))
    (check "dragged past, the order holds" (> (y dragged hi) (y dragged lo)) #t)
    (check "dragged past, still spaced" (close? (- (y dragged hi) (y dragged lo)) 1.125) #t))
  (check "a typed spacing keeps its side"
         (let ((w (set-dimension two (cadr (car sp)) 2.0)))
           (close? (- (y w hi) (y w lo)) 2.0))
         #t)
  (check-error "a spacing of nothing" "more than nothing"
               (lambda () (set-dimension two (cadr (car sp)) 0.0)))
  ;; A file from before, with a plain length there, is read as a spacing on
  ;; the side it is on; a Distance picked between two such points is one too.
  (let* ((old (replace-entries
               two 'sketch
               (lambda (sk)
                 (map (lambda (x)
                        (if (and (pair? x) (eq? (car x) 'constraint) (eq? (caddr x) 'spacing))
                            (list 'constraint (cadr x) 'length (cadddr x) (car (cddddr x)) 1.125)
                            x))
                      sk))))
         (up (move-sketch-point old lo 0.0 16.0))
         (c (car (keep (lambda (c) (eqv? (cadr c) (cadr (car sp)))) (entries (entry up (quote sketch)) (quote constraint))))))
    (check "an old length becomes a spacing" (constraint-kind c) 'spacing)
    (check "with its sign" (constraint-value c) (constraint-value (car sp)))
    (check "and holds the order" (> (y up hi) (y up lo)) #t)
    (let* ((plain (delete-constraint two (cadr (car sp))))
           (back (add-constraint plain 'length (list hi lo) 1.5))
           (c2 (car (reverse (entries (entry back (quote sketch)) (quote constraint))))))
      (check "a Distance along a line is a spacing" (constraint-kind c2) 'spacing)
      (check "on the side picked" (close? (- (y back hi) (y back lo)) 1.5) #t))))
;; One made before offsets, held at the middle of its edge, still takes a track.
(let* ((m (add-endplate-on-edge (new-module "Old" 48.0 24.0) "main" 3))
       (cs (entries (entry m 'sketch) 'constraint))
       (p (car (args (car (module-endplates m)) 'point)))
       (old (replace-entries
             m 'sketch
             (lambda (sk)
               (keep (lambda (x) x)
                (map (lambda (c)
                              (cond ((not (and (pair? c) (eq? (car c) 'constraint))) c)
                                    ((eq? (caddr c) 'offset) #f)
                                    ((eq? (caddr c) 'on-line) (list 'constraint (cadr c) 'midpoint p 4 1))
                                    (else c)))
                            sk)))))
       (two (add-endplate-on-edge old "main" 3)))
  (check "old endplate held" (dof-of old) 0)
  (check "old endplate at the middle" (plate-midpoint? old (car (module-endplates old))) #t)
  (check "new one is not" (plate-midpoint? m (car (module-endplates m))) #f)
  (check "old one centres its pair" (close? (cadr (args (car (module-endplates two)) 'pos)) 12.0) #t)
  (check "old pair held" (dof-of two) 0))
(let ((narrow (add-endplate-on-edge
               (add-endplate-on-edge (new-module "Narrow" 48.0 12.0) "main" 3) "main" 3)))
  (check "two fit in 12 in" (length (args (car (module-endplates narrow)) 'point)) 2)
  (let ((four (add-endplate-on-edge (add-endplate-on-edge narrow "main" 3) "main" 3)))
    (check "four fit, centred" (length (args (car (module-endplates four)) 'point)) 4)
    (check-error "no room for a fifth" "no room for another track"
                 (lambda () (add-endplate-on-edge four "main" 3)))))

;; Over the wire: the clicked spot picks the side, and the view gives the edge.
(let ((s (make-session)))
  (rpc s "new" "Wire" 48 24)
  (rpc s "add-endplate-on-edge" "main" 3)
  (let* ((r (rpc s "add-endplate-on-edge" "main" 3 0 4))
         (e (car (view-value r "endplates"))))
    (check "one endplate over the wire" (length (view-value r "endplates")) 1)
    (check "both tracks listed" (length (cdr (assoc "tracks" e))) 2)
    (check "centred over the wire" (close? (cdr (assoc "y" e)) 12.0) #t)
    (check "its offset shown" (and (cdr (assoc "offset" e)) #t) #t)
    (check "the endplate's edge" (map exact->inexact (cdr (assoc "edge" e))) '(0.0 24.0 0.0 0.0))))

;; An angle is shown and set as the lines run out from where they meet: the
;; ends of a wedge are 30 degrees apart, though stored as 150 by point order.
(let* ((m (move-sketch-point (delete-constraint (new-module "Wedge" 48.0 24.0) 3)
                             3 60.0 20.0))
       (m1 (add-constraint m 'angle '(2 3 4 1)))
       (c (lambda (m) (car (keep (lambda (c) (eq? (constraint-kind c) 'angle))
                                 (entries (entry m 'sketch) 'constraint)))))
       (x3 (lambda (m) (cadr (assv 3 (map cdr (entries (entry m 'sketch) 'point)))))))
  (check "wedge angle shown acute" (< (angle-shown m1 (c m1)) 90.0) #t)
  (check "stored the other way" (> (abs (constraint-value (c m1))) 90.0) #t)
  (let ((m2 (set-dimension m1 (cadr (c m1)) 30.0)))
    (check "set as shown" (close? (angle-shown m2 (c m2)) 30.0) #t)
    (check "the end leans 30 degrees" (close? (x3 m2) (+ 48.0 (* 24.0 0.5))) #t)
    (check "setting it again changes nothing"
           (close? (x3 (set-dimension m2 (cadr (c m2)) 30.0)) 60.0) #t)
    (check "and wider" (close? (angle-shown (set-dimension m2 (cadr (c m2)) 45.0)
                                            (c (set-dimension m2 (cadr (c m2)) 45.0))) 45.0) #t))
  (check-error "not 180" "between 0 and 180" (lambda () (set-dimension m1 (cadr (c m1)) 180.0))))

;; A curved side square to both ends of a wedge has its centre where they meet.
(let* ((m0 (add-constraint (move-sketch-point (delete-constraint
                                                (delete-constraint
                                                 (delete-constraint (new-module "Fan" 48.0 24.0) 3) 6) 2)
                                              3 60.0 20.0)
                           'angle '(2 3 4 1)))
       (m (set-dimension m0 (cadr (car (keep (lambda (c) (eq? (constraint-kind c) 'angle))
                                              (entries (entry m0 'sketch) 'constraint))))
                         30.0))
       (curved (make-arc m 1 2))
       (arc (car (map cdr (entries (entry curved 'sketch) 'arc))))
       (centre (cadr arc))
       (one (add-constraint curved 'perpendicular-arc (list centre 1 4 1)))
       (two (add-constraint one 'perpendicular-arc (list centre 2 2 3)))
       (xy (lambda (m id) (cdr (assv id (map cdr (entries (entry m 'sketch) 'point)))))))
  (check "square to the near end: centre on its line" (close? (car (xy one centre)) 0.0) #t)
  (let ((c (xy two centre)) (p2 (xy two 2)) (p3 (xy two 3)))
    (check "square to both: centre on the far end's line too"
           (< (abs (- (* (- (car p3) (car p2)) (- (cadr c) (cadr p2)))
                      (* (- (cadr p3) (cadr p2)) (- (car c) (car p2)))))
              1e-6)
           #t)
    (check "where the ends meet" (close? (car c) 0.0) #t)))

;; Track belongs to the section it lies in.
(let* ((m (new-module "Halves" 96.0 24.0))
       (cut (insert-outline-vertex (insert-outline-vertex m "main" 0 48.0 0.0) "main" 3 48.0 24.0))
       (two (split-section cut "main" 1 4))
       (t (add-line (add-line two '(10.0 12.0 0.0) '(30.0 12.0 0.0) #t)
                    '(60.0 12.0 0.0) '(80.0 12.0 0.0) #t)))
  (check "each in its own section"
         (equal? (home-of t 'line (car (car (drawn-lines t))))
                 (home-of t 'line (car (cadr (drawn-lines t)))))
         #f)
  (check "track in both halves valid" (document-errors t) '()))

;; A loop module's middle, closed off by the sections round it, is a hole and
;; no section, unless track is in it; in a venue it is an area. dab-loop's
;; middle came out as a section.
(let* ((grid (lambda (m)
               (foldl (lambda (m l) (add-line m (car l) (cadr l) 'edge))
                      m
                      ;; Across, in pieces from line to line, as edges meet only at points.
                      (append
                       (list (list '(20.0 0.0 0.5) '(20.0 60.0 0.5)) (list '(40.0 0.0 0.5) '(40.0 60.0 0.5)))
                       (apply append
                              (map (lambda (y)
                                     (map (lambda (x0 x1) (list (list x0 y 0.5) (list x1 y 0.5)))
                                          '(0.0 20.0 40.0) '(20.0 40.0 60.0)))
                                   '(20.0 40.0)))))))
       (m (grid (new-module "Ring" 60.0 60.0)))
       (in-middle (lambda (m) (keep (lambda (s) (point-in-polygon? '(30.0 30.0) (args s 'outline)))
                                    (module-sections m)))))
  (check "the middle is no section" (list (length (module-sections m)) (in-middle m)) '(8 ()))
  (check "ring valid" (document-errors m) '())
  (let ((with-track (add-line m '(25.0 30.0 0.0) '(35.0 30.0 0.0) #t)))
    (check "with track in it, it is" (length (in-middle with-track)) 1))
  (check "in a venue, an area" (length (venue-areas (grid (new-venue "Hall" 60.0 60.0)))) 9))

;; Deleting a line takes its constraints, as OnShape does: on a new module's
;; outline too, where sections come from edges, and on the pieces of a side
;; split where another edge meets it. dab-loop lost its rectangle's sides but
;; kept their constraints, holding points where no lines were.
(let* ((m (new-module "Loop" 48.0 24.0))
       (pts-of (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
       (line-at (lambda (m p q)
                  (let ((xy (lambda (id) (cdr (assv id (pts-of m))))))
                    (car (car (keep (lambda (l) (let ((a (xy (cadr l))) (b (xy (caddr l))))
                                                  (or (and (close-pt? a p) (close-pt? b q))
                                                      (and (close-pt? a q) (close-pt? b p)))))
                                    (sketch-lines m)))))))
       ;; The kinds of constraint naming both points, as (constraint id kind ...).
       (kinds-on (lambda (m a b)
                   (map caddr
                        (keep (lambda (c) (let ((ps (cdddr c)))
                                            (and (memv a ps) (memv b ps))))
                              (entries (entry m 'sketch) 'constraint)))))
       (corner (lambda (m p) (car (car (keep (lambda (q) (close-pt? (cdr q) p)) (pts-of m))))))
       (right (delete-line m (line-at m '(48.0 0.0) '(48.0 24.0)))))
  (check "a side deleted takes its constraints"
         (kinds-on right (corner right '(48.0 0.0)) (corner right '(48.0 24.0))) '())
  (check "others stay" (pair? (kinds-on right (corner right '(0.0 0.0)) (corner right '(48.0 0.0)))) #t)
  ;; An edge across splits the bottom; deleting one piece takes the bottom's
  ;; constraints, as no line now runs its length.
  (let* ((cut (add-line m '(20.0 0.0 0.5) '(20.0 24.0 0.5) 'edge))
         (a (corner cut '(0.0 0.0))) (b (corner cut '(48.0 0.0))))
    (check "split, the bottom keeps its constraints" (pair? (kinds-on cut a b)) #t)
    (let ((part (delete-line cut (line-at cut '(20.0 0.0) '(48.0 0.0)))))
      (check "a piece deleted takes them" (kinds-on part a b) '())
      (check "still valid" (document-errors part) '()))))

;; Track crossing a joint between sections is cut there, one item each side.
(define (parts-of m tag id)
  (let ((index (lambda (x) (let ((k (args x 'sketch))) (if (pair? (cddr k)) (caddr k) 0)))))
    (sort (keep (lambda (x) (let ((k (args x 'sketch))) (and (equal? (car k) tag) (equal? (cadr k) id))))
                (items-of m))
          (lambda (a b) (< (index a) (index b))))))
(define (section-holding m item)
  (value (car (keep (lambda (s) (member item (cdr s))) (module-sections m))) 'name))
(let* ((m (new-module "Halves" 96.0 24.0))
       (cut (insert-outline-vertex (insert-outline-vertex m "main" 0 48.0 0.0) "main" 3 48.0 24.0))
       (two (split-section cut "main" 1 4))
       (t (add-line two '(20.0 12.0 0.0) '(70.0 12.0 0.0) #t))
       (id (car (car (drawn-lines t))))
       (ps (parts-of t 'line id))
       (a (item-for t 'line id))
       (b (car (keep (lambda (x) (equal? (args x 'sketch) (list 'line id 1))) ps))))
  (check "straight across a joint makes two items" (length ps) 2)
  (check "first part ends at the joint" (args (end-of a 1) 'pos) '(48.0 12.0))
  (check "second part starts there" (args (end-of b 0) 'pos) '(48.0 12.0))
  (check "parts face each other" (list (value (end-of a 1) 'angle) (value (end-of b 0) 'angle))
         '(90.0 270.0))
  (check "parts joined" (list (value (end-of a 1) 'to) (value (end-of b 0) 'to))
         (list (value b 'id) (value a 'id)))
  (check "parts in different sections"
         (equal? (section-holding t a) (section-holding t b)) #f)
  (check "cut track valid" (document-errors t) '())
  (check "the sketch keeps one line" (length (drawn-lines t)) 1)
  ;; A separable joint: two endplates, one on each side, facing apart.
  (let* ((sep (set-separable t "section-1" "main" #t))
         (jp (joint-plates sep)))
    (check "marked separable" (value (entry sep 'joint) 'separable #f) #t)
    (check "separable valid" (document-errors sep) '())
    (check "not separable is not written" (entry (entry (set-separable sep "main" "section-1" #f) 'joint) 'separable)
           #f)
    (check "two endplates there"
           (map (lambda (e) (list (value e 'section) (args e 'pos) (value e 'angle) (args e 'track)))
                (cdar jp))
           (list (list "main" '(48.0 12.0) 90.0 (list (value a 'id)))
                 (list "section-1" '(48.0 12.0) 270.0 (list (value b 'id)))))
    (check "none where not separable" (joint-plates t) '())
    (check-error "no such joint" "no joint between"
                 (lambda () (set-separable t "main" "west" #t)))
    (let ((moved (move-sketch-point sep (car (args (entry t 'joint) 'corners)) 40.0 0.0)))
      (check "still separable after a change" (value (entry moved 'joint) 'separable #f) #t))
    ;; In a layout: placed as two pieces, joined, counted as one module.
    (check "two pieces" (module-pieces sep) '(("main") ("section-1")))
    (check "one piece when not separable" (module-pieces t) '(("main" "section-1")))
    (let* ((half (piece-module sep '("section-1")))
           (r (add-placed (make-layout "T") sep))
           (l (car r))
           (insts (map (lambda (p) (value p 'instance)) (layout-places l)))
           (count (lambda (l k) (cadr (assoc k (layout-figures l))))))
      (check "a piece has its own sections" (map (lambda (x) (value x 'name)) (module-sections half))
             '("section-1"))
      (check "and an endplate where it was cut" (map (lambda (e) (value e 'name)) (module-endplates half))
             '("section-1/main"))
      (check "the same piece each time" (eq? half (piece-module sep '("section-1"))) #t)
      ;; Labels go with the piece whose section holds them; one outside
      ;; every section, with the first section.
      (let* ((labelled (append sep (list '(label (text "West") (pos 20.0 12.0) (size 1.0))
                                         '(label (text "East") (pos 70.0 12.0) (size 1.0))
                                         '(label (text "Off") (pos 200.0 12.0) (size 1.0)))))
             (texts (lambda (names) (map (lambda (l) (value l 'text))
                                         (entries (piece-module labelled names) 'label)))))
        (check "a piece's labels" (list (texts '("main")) (texts '("section-1")))
               '(("West" "Off") ("East"))))
      (check "placed as pieces" insts '("Halves" "Halves section-1"))
      (check "in one group" (map place-group (layout-places l)) '("Halves" "Halves"))
      (check "layout valid" (document-errors l) '())
      (check "the pieces arrive joined" (length (layout-connections l)) 1)
      (check "one module" (count l "Modules") "1")
      (check "its own joint no join" (count l "Joins") "0")
      (check "no note at the joint" (has-check? l "Endplate main/section-1") #f)
      (check "track counted once" (count l "Track") (count (car (add-placed (make-layout "T") t)) "Track"))
      (check "listed once" (map (lambda (o) (map car (cdr o))) (layout-inventory l)) '(("Halves")))
      ;; As an MSS module: one run, and no signal next to itself.
      (let* ((sig (car (add-placed (make-layout "T") (set-mss sep 'cascade))))
             (texts (map caddr (layout-checks sig))))
        (check "a separable MSS module is one run"
               (keep (lambda (t) (or (substring-index "separate runs" t) (substring-index "signal module next" t)))
                     texts)
               '()))
      ;; Pulled apart, each end is open; left out, the piece is gone.
      (let ((apart (move-places l '("Halves section-1") 30.0 0.0)))
        (check "pulled apart" (layout-connections apart) '())
        (check "open where pulled apart" (has-check? apart "Endplate main/section-1 joins nothing") #t)
        (check "still one module" (count apart "Modules") "1")
        (let ((left (remove-places apart '("Halves section-1"))))
          (check "a piece left out" (map (lambda (p) (value p 'instance)) (layout-places left)) '("Halves"))
          (check "the module still there" (count left "Modules") "1")
          ;; Brought back, joined to the rest where that has gone since.
          (check "listed as left out" (map (lambda (g) (list (car g) (caddr g))) (left-out-pieces left))
                 '(("Halves" (("section-1")))))
          (check "none left out when whole" (left-out-pieces l) '())
          (let* ((there (move-places left '("Halves") 100.0 50.0))
                 (r (restore-piece there "Halves" '("section-1"))))
            (check "brought back as itself" (cdr r) "Halves section-1")
            (check "joined to the rest again" (length (layout-connections (car r))) 1)
            (check "nothing left out" (left-out-pieces (car r)) '())
            (check "brought back valid" (document-errors (car r)) '())
            (check "not twice" (handle-exceptions e #t (restore-piece (car r) "Halves" '("section-1")) #f) #t))
          ;; The first piece takes the group's name again.
          (let ((r (restore-piece (remove-places l '("Halves")) "Halves" '("main"))))
            (check "the first piece's name" (cdr r) "Halves")
            (check "and joined" (length (layout-connections (car r))) 1))
          (check "only a piece of it" (handle-exceptions e #t (restore-piece left "Halves" '("nowhere")) #f) #t)))
      (check "printed" (begin (print-layout l (temp "pieces.pdf")) #t) #t))
    ;; A middle piece, cut on both sides, turned end for end, still joins both.
    (let* ((cut3 (add-line sep '(72.0 0.0 0.5) '(72.0 24.0 0.5) 'edge))
           (three (foldl (lambda (m j) (set-separable m (car (args j 'sections)) (cadr (args j 'sections)) #t))
                         cut3 (entries cut3 'joint)))
           (l (car (add-placed (make-layout "T") three)))
           ;; The middle piece: joined on both sides.
           (mid (car (keep (lambda (i) (= 2 (length (keep (lambda (c) (or (equal? (car (args c 'from)) i)
                                                                           (equal? (car (args c 'to)) i)))
                                                           (layout-connections l)))))
                           (map (lambda (p) (value p 'instance)) (layout-places l))))))
      (check "three pieces" (length (module-pieces three)) 3)
      (check "middle joined both ways" (length (layout-connections l)) 2)
      (let ((turned (rotate-places l (list mid) 180.0)))
        (check "turned end for end, it joins again" (length (layout-connections turned)) 2)
        (check "turned valid" (document-errors turned) '())
        ;; Left out and brought back, it joins its neighbours as it arrived.
        (let* ((secs (args (car (keep (lambda (p) (equal? (value p 'instance) mid)) (layout-places turned))) 'sections))
               (r (restore-piece (remove-places turned (list mid)) (place-group (car (layout-places l))) secs)))
          (check "a middle piece brought back joins both" (length (layout-connections (car r))) 2)))))
  ;; Moving the joint moves the cut.
  (let* ((corners (args (entry t 'joint) 'corners))
         (moved (move-sketch-point (move-sketch-point t (car corners) 40.0 0.0)
                                   (cadr corners) 40.0 24.0))
         (a2 (item-for moved 'line id)))
    (check "cut follows the joint" (args (end-of a2 1) 'pos) '(40.0 12.0))
    (check "first part keeps its id" (value a2 'id) (value a 'id)))
  ;; Merging the sections makes it whole again.
  (let ((whole (merge-sections t "main" "section-1")))
    (check "merged track is one item" (length (parts-of whole 'line id)) 1)
    (check "whole item spans it" (args (end-of (item-for whole 'line id) 1) 'pos) '(70.0 12.0)))
  ;; Carrying on links to the part that touches.
  (let* ((on (add-line t '(70.0 12.0 0.5) '(90.0 12.0 0.0) #t))
         (l2 (car (car (reverse (drawn-lines on)))))
         (b2 (car (keep (lambda (x) (equal? (args x 'sketch) (list 'line id 1))) (items-of on)))))
    (check "next piece joins the far part"
           (value (end-of (item-for on 'line l2) 0) 'to) (value b2 'id)))
  ;; An end already on the joint is not cut again.
  (let ((meet (add-line two '(20.0 6.0 0.0) '(48.0 6.0 0.0) #t)))
    (check "track ending at the joint is one item"
           (length (parts-of meet 'line (car (car (drawn-lines meet))))) 1))
  ;; A curve is cut on the arc, keeping its centre.
  (let* ((c (add-arc two '(30.0 4.0 0.0) '(66.0 4.0 0.0) 48.0 20.0))
         (c (set-track c 'arc (car (car (sketch-arcs c))) #t))
         (arc (car (sketch-arcs c)))
         (ps (parts-of c 'arc (car arc))))
    (check "curve across a joint makes two items" (length ps) 2)
    (check "parts share the centre" (equal? (args (car ps) 'center) (args (cadr ps) 'center)) #t)
    (check "cut lies on the arc"
           (let* ((cen (args (car ps) 'center)) (r (value (car ps) 'radius))
                  (q (args (end-of (car ps) 1) 'pos)))
             (and (close? (car q) 48.0)
                  (< (abs (- (sqrt (+ (expt (- (car q) (car cen)) 2) (expt (- (cadr q) (cadr cen)) 2))) r))
                     1e-6)))
           #t)
    (check "cut curve valid" (document-errors c) '()))
  ;; An easement is cut along its shape.
  (let* ((e (add-cornu-track two '(20.0 12.0 0.0) '(70.0 18.0 0.0)))
         (k (car (car (sketch-cornus e))))
         (ps (parts-of e 'cornu k))
         (g0 (item-geometry-points (car ps)))
         (g1 (item-geometry-points (cadr ps))))
    (check "easement across a joint makes two items" (length ps) 2)
    (check "easement halves meet"
           (close-pt? (car (reverse g0)) (car g1)) #t)
    (check "easement cut at the joint" (close? (car (car g1)) 48.0) #t)
    (check "cut easement valid" (document-errors e) '())
    (check "easement shape kept on resync"
           (equal? (items-of (add-line e '(2.0 2.0 0.0) '(5.0 2.0 0.0))) (items-of e)) #t)))

;; Deleting a selection is one edit, and skips what went with something else.
(let* ((m (new-module "Many" 96.0 24.0))
       (m1 (insert-outline-vertex m "main" 0 48.0 0.0))
       (corner (list-ref (args (car (module-sections m1)) 'corners) 1))
       (m2 (add-line (add-line m1 '(10.0 12.0 0.0) '(30.0 12.0 0.0) #t)
                     '(10.0 4.0 0.0) '(30.0 4.0 0.0)))
       (track-line (car (car (drawn-lines m2))))
       (other (car (cadr (drawn-lines m2))))
       (item (value (item-for m2 'line track-line) 'id))
       (gone (delete-many m2 (list (list 'line track-line) (list 'track item)
                                   (list 'line other) (list 'corner corner)))))
  (check "lines deleted together" (drawn-lines gone) '())
  (check "their track item too" (items-of gone) '())
  (check "corner deleted" (length (args (car (module-sections gone)) 'corners)) 4)
  (check "deleted selection valid" (document-errors gone) '())
  (check "nothing to delete changes nothing" (delete-many m2 '()) m2)
  (check "a refusal deletes nothing"
         (handle-exceptions e 'refused
           (delete-many m2 (list (list 'line other) (list 'wall 1))))
         'refused))
(let ((s (make-session)))
  (rpc s "new" "Many" 48 24)
  (rpc s "add-line" (point* 10.0 12.0) (point* 30.0 12.0) #t)
  (rpc s "add-line" (point* 10.0 4.0) (point* 30.0 4.0))
  (rpc s "delete-many" (list->vector
                        (map (lambda (l) (list (cons "kind" "line") (cons "key" (car l))))
                             (drawn-lines (session-doc s)))))
  (check "delete-many through the session" (drawn-lines (session-doc s)) '())
  (rpc s "undo")
  (check "one undo brings both back" (length (drawn-lines (session-doc s))) 2))

;; Turnouts: a curve leaving a straight partway along splits it there.
(define (turnouts-of m) (keep (lambda (j) (eq? (car j) 'turnout)) (track-junctions m)))
(define (crossings-of m) (keep (lambda (j) (eq? (car j) 'crossing)) (track-junctions m)))
(let* ((m (new-module "Ladder" 96.0 24.0))
       (one (add-line m '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       (branch (add-tangent-arc one '(30.0 6.0 0.5) '(40.0 8.0 0.0)))
       (lines (keep track-line? (drawn-lines branch)))
       (arc (car (sketch-arcs branch)))
       (t (turnouts-of branch)))
  (check "branch splits the straight" (length lines) 2)
  (check "halves share the points" (caddr (car lines)) (cadr (cadr lines)))
  (check "curve leaves from the points" (and (memv (caddr (car lines)) (cddr arc)) #t) #t)
  (check "points where clicked" (pt branch (caddr (car lines))) '(30.0 6.0))
  (check "halves held in line" (and (memq 'parallel (kinds-of branch)) #t) #t)
  (check "curve tangent to the straight" (and (memq 'tangent (kinds-of branch)) #t) #t)
  (check "one turnout found" (length t) 1)
  (check "turnout points" (cadr (car t)) '(30.0 6.0))
  (check "branch valid" (document-errors branch) '())
  (check "three track items" (length (items-of branch)) 3)
  (check "the points are no open end"
         (keep (lambda (o) (close-pt? (caddr o) '(30.0 6.0))) (open-ends branch)) '())
  ;; Leaving the other way turns from the same straight in the other direction.
  (let ((back (add-tangent-arc one '(60.0 6.0 0.5) '(50.0 8.0 0.0))))
    (check "branch heading back" (length (turnouts-of back)) 1)
    (check "it bends back from the points"
           (let* ((item (item-for back 'arc (car (car (sketch-arcs back)))))
                  (far (keep (lambda (e) (not (close-pt? (args e 'pos) '(60.0 6.0))))
                             (entries item 'end))))
             (< (car (args (car far) 'pos)) 60.0))
           #t))
  ;; A straight leaving a curve partway along carries on along its tangent.
  (let* ((curve (add-tangent-arc (add-line m '(4.0 6.0 0.0) '(20.0 6.0 0.0) #t)
                                 '(20.0 6.0 0.5) '(60.0 20.0 0.0)))
         (c (car (sketch-arcs curve)))
         (mid (let ((pts (arc-points (pt curve (cadr c)) (pt curve (caddr c)) (pt curve (cadddr c)))))
                (list-ref pts (quotient (length pts) 2))))
         (off (add-line curve (list (car mid) (cadr mid) 0.5) '(90.0 30.0 0.0) #t)))
    (check "curve split by a straight" (length (sketch-arcs off)) 2)
    (check "straight off a curve is a turnout" (length (turnouts-of off)) 1)
    (check "straight off a curve valid" (document-errors off) '())
    ;; A tighter curve off the curve, on its inside: a curved turnout.
    (let* ((inner (add-tangent-arc curve (list (car mid) (cadr mid) 0.5) '(45.0 30.0 0.0)))
           (t (turnouts-of inner)))
      (check "curve off a curve is a turnout" (length t) 1)
      (check "held by tangent arcs" (and (memq 'tangent-arcs (kinds-of inner)) #t) #t)
      (check "curved turnout has a frog number" (> (list-ref (car t) 4) 1.0) #t))))

;; An easement can leave a straight partway along too.
(let* ((m (new-module "Ease" 96.0 24.0))
       (one (add-line m '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       (e (add-cornu-track one '(20.0 6.0 0.5) '(50.0 12.0 0.0))))
  (check "easement splits the straight" (length (keep track-line? (drawn-lines e))) 2)
  (check "easement leaving is a turnout" (length (turnouts-of e)) 1)
  (check "easement turnout valid" (document-errors e) '()))

;; Track drawn onto a straight or curve, ending partway along it, makes a
;; turnout as track drawn from there does.
(let* ((m (new-module "Onto" 96.0 40.0))
       (one (add-line m '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       (ease (add-cornu-track one '(50.0 12.0 0.0) '(20.0 6.0 0.5)))
       (arc1 (add-arc one '(50.0 14.0 0.0) '(20.0 6.0 0.5) 38.0 8.5 'track))
       (arc (set-track arc1 'arc (apply max (map car (sketch-arcs arc1))) #t)))
  (check "easement onto a straight splits it" (length (keep track-line? (drawn-lines ease))) 2)
  (check "easement onto a straight is a turnout" (length (turnouts-of ease)) 1)
  (check "and no crossing" (length (crossings-of ease)) 0)
  (check "easement onto a straight valid" (document-errors ease) '())
  (check "easement drawn to exactly where it ends"
         (equal? (car (reverse (item-geometry-points (item-for ease 'cornu 1)))) '(20.0 6.0)) #t)
  (check "arc onto a straight is a turnout" (length (turnouts-of arc)) 1)
  (check "arc onto a straight valid" (document-errors arc) '())
  (check-error "no straight onto a straight at an angle" "end partway along a straight"
               (lambda () (add-line one '(50.0 14.0 0.0) '(20.0 6.0 0.5) #t)))
  (check "construction may end there"
         (length (drawn-lines (add-line one '(50.0 14.0 0.0) '(20.0 6.0 0.5)))) 2))
(let* ((m (new-module "Onto curve" 96.0 40.0))
       (curve (add-tangent-arc (add-line m '(4.0 6.0 0.0) '(10.0 6.0 0.0) #t)
                               '(10.0 6.0 0.5) '(60.0 36.0 0.0)))
       (on (add-line curve '(60.0 10.0 0.0) '(30.0 9.5 0.5) #t)))
  (check "straight onto a curve is a turnout" (length (turnouts-of on)) 1)
  (check "straight onto a curve valid" (document-errors on) '()))

;; Flex added to flex carries on from it, as flex added to a straight does.
(let* ((m (new-module "Chain" 96.0 36.0))
       (one (add-line m '(4.0 6.0 0.0) '(10.0 6.0 0.0) #t))
       (two (add-cornu-track one '(10.0 6.0 0.5) '(40.0 14.0 0.0)))
       (three (add-cornu-track two '(40.0 14.0 0.5) '(70.0 30.0 0.0)))
       (end-at (lambda (m id xy)
                 (car (keep (lambda (e) (close-pt? (args e 'pos) xy))
                            (entries (item-for m 'cornu id) 'end)))))
       (a1 (value (end-at three 1 '(40.0 14.0)) 'angle))
       (a2 (value (end-at three 2 '(40.0 14.0)) 'angle))
       (d (- a1 a2 180.0)))
  (check "two easements" (length (sketch-cornus three)) 2)
  (check "second easement tangent to the first"
         (< (abs (- d (* 360.0 (round (/ d 360.0))))) 0.01) #t)
  (check "first easement keeps its shape"
         (close? (value (end-at two 1 '(40.0 14.0)) 'angle) a1) #t)
  (check "easement chain valid" (document-errors three) '())
  ;; Dragging the joint between them reshapes both and keeps them tangent.
  (let* ((joint (car (keep (lambda (p) (close-pt? (cddr p) '(40.0 14.0)))
                           (entries (entry three 'sketch) 'point))))
         (moved (move-sketch-point three (cadr joint) 42.0 18.0))
         (b1 (value (end-at moved 1 '(42.0 18.0)) 'angle))
         (b2 (value (end-at moved 2 '(42.0 18.0)) 'angle))
         (e (- b1 b2 180.0)))
    (check "joint moves" (close? b1 a1) #f)
    (check "still tangent after the joint moves"
           (< (abs (- e (* 360.0 (round (/ e 360.0))))) 0.01) #t)))

;; An arc drawn off the end of a Cornu curve leaves along the curve's heading.
(let* ((m (new-module "Off flex" 96.0 36.0))
       (one (add-line m '(4.0 6.0 0.0) '(10.0 6.0 0.0) #t))
       (two (add-cornu-track one '(10.0 6.0 0.5) '(40.0 14.0 0.0)))
       (end (car (keep (lambda (e) (close-pt? (args e 'pos) '(40.0 14.0)))
                       (entries (item-for two 'cornu 1) 'end))))
       (heading (value end 'angle))
       (pid (cadr (car (keep (lambda (p) (close-pt? (cddr p) '(40.0 14.0)))
                             (entries (entry two 'sketch) 'point))))))
  (check "Cornu end is a lead" (and (assv pid (track-leads two)) #t) #t)
  (check "lead has the Cornu heading"
         (< (abs (- (cadr (assv pid (track-leads two))) heading)) 1e-6) #t)
  (let* ((three (add-tangent-arc two '(40.0 14.0 0.5) '(60.0 30.0 0.0)))
         (arc (item-for three 'arc 1))
         (arc-end (car (keep (lambda (e) (close-pt? (args e 'pos) '(40.0 14.0)))
                             (entries arc 'end))))
         (d (- (value arc-end 'angle) heading 180.0)))
    (check "arc off a Cornu end is tangent to it"
           (< (abs (- d (* 360.0 (round (/ d 360.0))))) 0.01) #t)
    (check "arc off a Cornu end valid" (document-errors three) '()))
  ;; Turnouts leave straights and arcs, not partway along a Cornu curve.
  (let* ((on (car (keep (lambda (p) (and (< 28.0 (car p) 30.0)))
                        (item-geometry-points (item-for two 'cornu 1)))))
         (at (list (car on) (cadr on) 0.5)))
    (check-error "no straight off a Cornu curve" "straights and arcs"
                 (lambda () (add-line two at '(40.0 30.0 0.0) #t)))
    (check-error "no curve off a Cornu curve" "straights and arcs"
                 (lambda () (add-tangent-arc two at '(40.0 30.0 0.0))))
    (check-error "no easement off a Cornu curve" "straights and arcs"
                 (lambda () (add-cornu-track two at '(40.0 30.0 0.0))))
    (check "construction may start there"
           (length (drawn-lines (add-line two at '(40.0 30.0 0.0)))) 2)))

;; Two tracks on top of each other are noted; turnout routes, which share only
;; a short stretch at the points, are not, even with a broad curve.
(let* ((m (new-module "Stack" 96.0 24.0))
       (one (add-line m '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       (broad (add-tangent-arc one '(10.0 6.0 0.5)
                               (list 70.0 (+ 6.0 (- 200.0 (sqrt (- (* 200.0 200.0) 3600.0)))) 0.0)))
       (twice (add-line one '(4.0 6.0 0.5) '(40.0 6.0 0.0) #t))
       (stacked (stacked-tracks twice)))
  (check "a broad turnout is not stacked" (stacked-tracks broad) '())
  (check "a plain track is not stacked" (stacked-tracks one) '())
  (check "one track drawn over another" (length stacked) 1)
  (check "where they overlap" (close? (cadr (caddr (car stacked))) 6.0) #t)
  (check "stacked tracks noted"
         (let ((s (make-session)) (p (temp "stack.rjm")))
           (save-document p twice)
           (pair? (keep (lambda (i) (substring-index "on top of each other" (cdr (assoc "text" i))))
                        (view-value (rpc s "open" p) "issues"))))
         #t))

;; Frog number: a pure curve from the points needs 26 in for an N #6.
(let* ((m (new-module "Frog" 96.0 24.0))
       (one (add-line m '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       ;; Radius 26: end the curve 20 in on, at 26 - sqrt(26^2 - 20^2) to the side.
       (b (add-tangent-arc one '(10.0 6.0 0.5)
                           (list 30.0 (+ 6.0 (- 26.0 (sqrt (- (* 26.0 26.0) 400.0)))) 0.0)))
       (t (car (turnouts-of b))))
  (check "radius as asked" (close? (value (item-for b 'arc (car (car (sketch-arcs b)))) 'radius) 26.0) #t)
  (check "26 in curve is about a #6" (< (abs (- (list-ref t 4) 6.0)) 0.15) #t)
  (check "frog angle about 9.46" (< (abs (- (list-ref t 3) 9.46)) 0.1) #t)
  (check "frog a little over 4 in on" (< 4.0 (- (car (caddr t)) 10.0) 4.6) #t)
  (check "N gauge" (close? (scale-gauge b) (/ 9.0 25.4)) #t))

;; Curves flatten finer when asked, as imported turnouts are for the UI, so
;; their rails stay smooth at scale.
(check "arcs flatten at 6 degrees" (length (arc-chords 10.0 0.0 0.0 0.0 12.0)) 2)
(check "finer when asked"
       (parameterize ((chord-degrees 1.0)) (length (arc-chords 10.0 0.0 0.0 0.0 12.0))) 12)
(check "Bezier steps when asked"
       (parameterize ((bezier-steps 64))
         (length (bezier-chords '(0.0 0.0 1.0 0.0 2.0 1.0 3.0 1.0))))
       64)

;; Two tracks crossing make a crossing, with its angle.
(let* ((m (new-module "Diamond" 96.0 24.0))
       (x (add-line (add-line m '(4.0 12.0 0.0) '(90.0 12.0 0.0) #t)
                    '(40.0 2.0 0.0) '(60.0 22.0 0.0) #t))
       (c (crossings-of x)))
  (check "one crossing" (length c) 1)
  (check "crossing where they meet" (close-pt? (cadr (car c)) '(50.0 12.0)) #t)
  (check "crossing angle" (close? (caddr (car c)) 45.0) #t)
  (check "track meeting end to end is no crossing"
         (crossings-of (add-line m '(4.0 12.0 0.0) '(90.0 12.0 0.0) #t)) '()))

;; Through the session.
(let ((s (make-session)))
  (rpc s "new" "Live" 48 24)
  (rpc s "add-line" (point* 10.0 12.0) (point* 30.0 12.0) #t)
  (let* ((v (view-of (rpc s "view")))
         (sk (field v "sketch")))
    (check "view marks track lines" (field (last-of (field sk "lines")) "track") #t)
    (check "view lists leads" (length (field sk "leads")) 2)
    (check "polys say they come from the sketch" (field (car (field v "polys")) "sk") "line")
    (check "polys name their sketch entry" (field (car (field v "polys")) "skid")
           (car (car (drawn-lines (session-doc s))))))
  (rpc s "add-tangent-arc" (point* 30.0 12.0 0.5) (point* 40.0 20.0))
  (check "tangent arc through the session" (length (sketch-arcs (session-doc s))) 1)
  (rpc s "add-flex" (list (cons "x" 40.0) (cons "y" 20.0) (cons "tol" 0.5)) (point 46.0 22.0))
  (check "flex makes a sketch easement" (length (sketch-cornus (session-doc s))) 1)
  (let ((r (rpc s "preview-flex" (list (cons "x" 10.0) (cons "y" 12.0) (cons "tol" 0.5))
                (point 2.0 20.0))))
    (check "sketch flex preview" (field r "ok") #t)
    (check "preview leaves the document" (length (sketch-cornus (session-doc s))) 1))
  ;; A drag preview carries the sketch track and endplates as they would stand.
  (let* ((doc (session-doc s))
         (free (car (keep (lambda (p) (close-pt? (cdr p) '(46.0 22.0)))
                          (map cdr (entries (entry doc 'sketch) 'point)))))
         (r (rpc s "preview-point" (car free) 47.0 25.0 0))
         (polys (field r "polys")))
    (check "preview sends sketch track" (length polys) 3)
    (check "preview sends endplates" (list? (field r "endplates")) #t)
    (check "preview leaves the document alone" (session-doc s) doc))
  (check "view lists junctions" (list? (field (view-of (rpc s "view")) "junctions")) #t)
  (let ((ts (field (view-of (rpc s "view")) "trackScale")))
    ;; The view sends four decimals.
    (check "scale track gauge" (< (abs (- (field ts "gauge") (/ 9.0 25.4))) 1e-3) #t)
    (check "N ties 19.5 scale inches apart"
           (< (abs (- (field ts "tieSpacing") (/ 19.5 160.0))) 1e-3) #t)
    (check "N flangeway is a model one" (field ts "flangeway") 0.035))
  (let* ((id (car (car (drawn-lines (session-doc s)))))
         (line (lambda () (assv id (sketch-lines (session-doc s))))))
    (rpc s "set-track" "line" id #f)
    (check "set-track through the session" (track-line? (line)) #f)
    (let ((r (rpc s "set-kinds" (vector (list (cons "tag" "line") (cons "id" id))) "edge")))
      (check "set-kinds through the session" (line-kind (line)) 'edge)
      (check "the view says its kind"
             (field (car (keep (lambda (l) (equal? (field l "id") id))
                               (field (field (view-of r) "sketch") "lines")))
                    "kind")
             "edge"))))

;;; --- the file picker -------------------------------------------------------

(let* ((d (make-pathname temp-dir "picker"))
       (in (lambda (n) (make-pathname d n)))
       (touch (lambda (n) (with-output-to-file (in n) (lambda () (display "x")))))
       (s (make-session))
       (names (lambda (r) (vector->list* (list (field r "entries")))))
       (entries (lambda (text) (field (rpc s "complete" text) "entries")))
       (completion (lambda (text) (field (rpc s "complete" text) "completion"))))
  (create-directory d)
  (create-directory (in "albums"))
  (for-each touch '("alpha.rjm" "alpine.xtc" "beta.txt" ".hidden.rjm" "gamma.rjl"))
  (check "folders first, then files a picker opens"
         (entries (string-append d "/al")) '("albums/" "alpha.rjm" "alpine.xtc"))
  (check "completes as far as they agree"
         (completion (string-append d "/alp")) (string-append d "/alp"))
  (check "one match completes whole"
         (completion (string-append d "/alph")) (string-append d "/alpha.rjm"))
  (check "a folder completes with its slash"
         (completion (string-append d "/alb")) (string-append d "/albums/"))
  (check "other files and dot files left out"
         (entries (string-append d "/")) '("albums/" "alpha.rjm" "alpine.xtc" "gamma.rjl"))
  (check "dot files once a dot is typed"
         (entries (string-append d "/.")) '(".hidden.rjm"))
  (check "nothing in a missing folder" (entries "/no/such/folder/x") '())
  (check "start folder ends in a slash"
         (let ((f (field (rpc s "start-folder") "folder")))
           (string=? (substring f (- (string-length f) 1)) "/")) #t)
  ;; Save As.
  (rpc s "new" "Picked" 48 24)
  (check "a new module is not on disk" (view-value (rpc s "view") "onDisk") #f)
  (let ((r (rpc s "save-as" (in "picked"))))
    (check "save as adds .rjm" (and (file-exists? (in "picked.rjm")) #t) #t)
    (check "then it is on disk" (view-value r "onDisk") #t)
    (check "and the view says where" (view-value r "path") (in "picked.rjm")))
  (check "start folder follows the file"
         (field (rpc s "start-folder") "folder")
         (string-append (if (eq? (software-type) 'windows) (string-translate d "\\" "/") d) "/"))
  (check "save as will not replace unasked"
         (reply-error (rpc s "save-as" (in "alpha.rjm"))) (string-append "exists: " (in "alpha.rjm")))
  (check "save as replaces when told" (reply-ok? (rpc s "save-as" (in "alpha.rjm") #t)) #t)
  (check "saving again to the same file needs no asking"
         (reply-ok? (rpc s "save-as" (in "alpha.rjm"))) #t)
  (check "only modules" (reply-error (rpc s "save-as" (in "x.xtc"))) "save as a .rjm module")
  (check "open takes ~ and relative paths too"
         (reply-ok? (rpc s "open" (in "picked.rjm"))) #t)
  ;; Recent files: newest first, each once, only those still there.
  (let ((recent (lambda () (map (lambda (f) (field f "path"))
                                (field (rpc s "recent") "files")))))
    (delete-file* (temp "config/recent"))
    (rpc s "save-as" (in "alpha.rjm") #t)
    (rpc s "open" (in "picked.rjm"))
    (check "opened and saved files are remembered, newest first"
           (recent) (list (in "picked.rjm") (in "alpha.rjm")))
    (rpc s "open" (in "alpha.rjm"))
    (check "each file once" (recent) (list (in "alpha.rjm") (in "picked.rjm")))
    (delete-file (in "picked.rjm"))
    (check "files gone are left out" (recent) (list (in "alpha.rjm")))
    (check "names and folders for showing"
           (let ((f (car (field (rpc s "recent") "files"))))
             (list (field f "name") (field f "folder")))
           (list "alpha.rjm" d))
    (check "the list is kept in the settings folder"
           (and (file-exists? (temp "config/recent")) #t) #t)
    (for-each (lambda (i)
                (rpc s "save-as" (in (sprintf "m~a.rjm" i)) #t))
              '(1 2 3 4 5 6 7 8 9 10 11 12))
    (check "at most ten" (length (recent)) 10)
    (with-output-to-file (temp "config/recent") (lambda () (display "(recent")))
    (check "a broken list is an empty one" (recent) '())))

;; What is unsaved when the window is given up goes to a file of its own.
(let* ((s (make-session)) (p (temp "crash.rjm"))
       (id (lambda (s) (value (session-doc s) 'id)))
       (saved-text (lambda () (file-text p))))
  (check "recover: nothing open, nothing written" (session-recover! s) #f)
  (rpc s "new" "Yard: east/west" 48 24)
  (rpc s "save-as" p #t)
  (check "recover: nothing unsaved, nothing written" (session-recover! s) #f)
  (let ((before (saved-text)) (was (id s)) (rev (value (session-doc s) 'revision)))
    (rpc s "set-text" "owner" "Sam")
    (let* ((r (session-recover! s)) (r2 (session-recover! s)) (t (make-session)))
      (check "recover: a file in the settings folder"
             (and (substring-index "config/recovered/Yard- east-west " (string-translate r "\\" "/"))
                  (file-exists? r) #t) #t)
      (check "recover: never over another" (equal? r r2) #f)
      (check "recover: the person's file untouched" (string=? (saved-text) before) #t)
      (let* ((v (field (rpc t "open" r) "view")))
        (check "recover: opens as unsaved, at its own place"
               (list (field v "dirty") (field v "onDisk") (string-translate (field v "path") "\\" "/"))
               (list #t #f (string-translate p "\\" "/"))))
      (check "recover: the same module, a revision on"
             (list (id t) (value (session-doc t) 'revision) (value (session-doc t) 'owner))
             (list was (+ rev 1) "Sam"))
      (check "recover: its mark gone" (value (session-doc t) 'recovered-from #f) #f)
      (check "recover: saving asks before replacing"
             (and (substring-index "exists" (reply-error (rpc t "save-as" p))) #t) #t)
      (rpc t "save-as" p #t)
      (check "recover: saved in its place, still the same module"
             (list (id t) (value (load-document p) 'id)) (list was was)))))
(let ((s (make-session)))
  (rpc s "new-part" "Shed" "N")
  (rpc s "add-line" '(("x" . 0) ("y" . 0) ("tol" . 0)) '(("x" . 5) ("y" . 0) ("tol" . 0)) "track")
  (let ((r (session-recover! s)) (t (make-session)))
    (check "recover: a part, in a parts file" (and r (pathname-extension r)) "rjp")
    (check "recover: which opens as unsaved" (field (field (rpc t "open" r) "view") "dirty") #t)))
(let ((s (make-session)))
  (rpc s "new-layout" "Show") (rpc s "new-layout" "Show")
  (check "recover: a layout" (pathname-extension (session-recover! s)) "rjl"))

;;; --- objects --------------------------------------------------------------
;;;
;;; tests/data/params/N-Test.xtp is written for these tests, in XTrackCAD's
;;; parameter file format: a straight and a #6 turnout in N, and one HO piece.

(define test-params (fixture "params/N-Test.xtp"))
(define (items-of m) (keep (lambda (x) (and (pair? x) (memq (car x) (quote (straight curve cornu turnout))))) (apply append (map cdr (module-sections m)))))
(define (near? a b) (< (abs (- a b)) 1e-6))
(define (near-xy? a b) (and (near? (car a) (car b)) (near? (cadr a) (cadr b))))
(define (end-xys t) (map (lambda (e) (args e 'pos)) (entries t 'end)))

(let ((lib (library-objects test-params "N")))
  (check "library: only the scale asked for" (map object-title-text lib)
         '("Test Straight 5 in T-5" "Test #6 Right T-6R" "Test Shed T-S1"))
  (check "library: where each is kept"
         (map (lambda (o) (map (lambda (k) (value o k)) '(library collection group from kind))) lib)
         '(("XTrackCAD" "Test Track N Scale" "Test Track - Straights" "N-Test.xtp" track)
           ("XTrackCAD" "Test Track N Scale" "Test Track - Turnouts" "N-Test.xtp" track)
           ("XTrackCAD" "Test Track N Scale" "Test Track - Buildings" "N-Test.xtp" structure)))
  ;; A structure is drawing only; its older shape forms are read, and a line
  ;; with a typo is passed over rather than losing the building.
  (check "library: a structure's shapes" (map car (args (caddr lib) 'geometry))
         '(line line line arc filled-polygon))
;; Imported drawings keep their colours as library shapes do; track never.
  (check "import: shapes' colours"
         (map shape-colour
              (decode-segments '("\tL3 11579568 0.050000 0.0 0.0 0 1.0 1.0 0"
                                 "\tS 255 0.000000 0.0 0.0 1.0 1.0"
                                 "\tF4 8405056 0.000000 3 0" "\t\t0.0 0.0 0" "\t\t1.0 0.0 0" "\t\t1.0 1.0 0"
                                 "\tA3 0 0.000000 1.0 0.0 0.0 0 0.0 90.0")
                               (lambda (t) #f)))
         '("#b0b0b0" #f "#804040" #f))
  ;; Each keeps its colour where it has one; a fill always, black included.
  (check "library: shapes' colours" (map shape-colour (args (caddr lib) 'geometry))
         '(#f "#ff0000" #f #f "#000000"))
  (check "library: a coloured shape still draws"
         (length (item-polylines (append '(drawing (id 1) (origin 0.0 0.0) (angle 0.0)) (cdr (caddr lib))))) 5)
  (check "library: styled polylines carry the colour"
         (map caddr (item-polylines (append '(drawing (id 1) (origin 0.0 0.0) (angle 0.0)) (cdr (caddr lib))) #t))
         '(#f ("#ff0000" #f 0.075) #f #f ("#000000" #t #f)))
  (let* ((m1 (place-object (new-module "Shed" 48.0 24.0) (caddr lib) 30.0 4.0 0.0))
         (d (keep (lambda (x) (and (pair? x) (eq? (car x) 'drawing) (entry x 'sketch)))
                  (apply append (map cdr (module-sections m1))))))
    (check "a structure is placed as a drawing" (map (lambda (x) (args x 'sketch)) d) '((object 1)))
    (check "a placed structure goes to DXF" (length (dxf-entities (section-dxf m1 "main") "DRAWING")) 5)
    (check "valid" (document-errors m1) '())
    (check "it moves" (args (car (keep (lambda (x) (and (pair? x) (eq? (car x) 'drawing) (entry x 'sketch)))
                                       (apply append (map cdr (module-sections (move-object m1 1 1.0 2.0 0.0))))))
                            'origin)
           '(31.0 6.0))
    (check "the sketch keeps one drawing as it changes"
           (length (keep (lambda (x) (and (pair? x) (eq? (car x) 'drawing) (entry x 'sketch)))
                         (apply append (map cdr (module-sections (move-object (move-object m1 1 1.0 0.0 0.0) 1 1.0 0.0 0.0))))))
           1)
    (check "deleted as an object" (sketch-objects (delete-many m1 '((object 1)))) '())
    (check "exported as a STRUCTURE, so XTrackCAD knows the part"
           (let ((l (module->xtc m1)))
             (list (and (member "STRUCTURE 1 0 0 0 0 N 2 30.000000 4.000000 0 0.000000 \"Test\tShed\tT-S1\"" l) #t)
                   (and (member "\tD 0.000000 0.000000" l) #t)))
           '(#t #t))
    (check "exported in its colours"
           (list (and (member "\tL3 16711680 0.075000 3.000000 0.000000 0 3.000000 2.000000 0" (module->xtc m1)) #t)
                 (and (member "\tF4 0 0.000000 4 0" (module->xtc m1)) #t))
           '(#t #t)))
  (check "library: ends in its own coordinates" (end-xys (cadr lib))
         '((0.0 0.0) (6.0 0.0) (2.95876 -0.244684)))
  (check "library: paths and shapes" (list (length (entries (cadr lib) 'path))
                                           (length (args (cadr lib) 'geometry)))
         '(2 2))
  (let* ((turnout (cadr lib))
         (m0 (new-module "Objects" 48.0 24.0))
         (m1 (place-object m0 turnout 10.0 12.0 90.0))
         (t (car (items-of m1))))
    (check "placed object valid" (document-errors m1) '())
    (check "placed as a turnout item" (list (car t) (args t 'sketch) (args t 'title))
           '(turnout (object 1) ("Test" "#6 Right" "T-6R")))
    (check "turned and placed" (list (args t 'origin) (value t 'angle)) '((10.0 12.0) 90.0))
    (check "its ends where they belong"
           (map near-xy? (end-xys t) '((10.0 12.0) (10.0 6.0) (9.755316 9.04124)))
           '(#t #t #t))
    (check "end headings turn with it" (map (lambda (e) (value e 'angle)) (entries t 'end))
           '(0.0 180.0 189.462322))
    (check "its origin and handles are hidden" (length (object-hidden-ids m1)) 5)
    ;; Moved and turned, it keeps its shape.
    (let* ((m2 (move-object m1 1 2.0 1.0 15.0))
           (t2 (car (items-of m2)))
           (d (lambda (t i j) (dist (list-ref (end-xys t) i) (list-ref (end-xys t) j)))))
      (check "moved" (near-xy? (args t2 'origin) '(12.0 13.0)) #t)
      (check "turned" (near? (value t2 'angle) 105.0) #t)
      (check "rigid" (map (lambda (ij) (near? (d t (car ij) (cadr ij)) (d t2 (car ij) (cadr ij))))
                          '((0 1) (0 2) (1 2)))
             '(#t #t #t)))
    ;; Track drawn on from an end is joined to it, and goes where it goes.
    (let* ((m2 (add-line m1 '(10.0 12.0 0.1) '(10.0 22.0 0.0) #t))
           (t2 (keep (lambda (x) (eq? (car x) 'turnout)) (items-of m2)))
           (s2 (keep (lambda (x) (eq? (car x) 'straight)) (items-of m2)))
           (m3 (move-object m2 1 0.0 0.0 10.0))
           (s3 (keep (lambda (x) (eq? (car x) 'straight)) (items-of m3))))
      (check "track drawn from an object end is linked"
             (list (value (car (entries (car t2) 'end)) 'to #f)
                   (value (car (entries (car s2) 'end)) 'to #f))
             (list (value (car s2) 'id) (value (car t2) 'id)))
      (check "and held in line with it"
             (< (abs (- (value (car (entries (car s3) 'end)) 'angle) 190.0)) 1e-3) #t)
      (check "an object end leads on, its handles do not"
             (map car (track-leads m2)) '(13 9 11))
      ;; Dragged together by their bodies, objects move as one, and track
      ;; joined to them comes along, to within the solver's tolerance.
      (let* ((close-xy? (lambda (a b) (< (dist a b) 1e-4)))
             (m5 (place-object m2 (car lib) 30.0 5.0 0.0))
             (m6 (move-objects m5 '(1 2) 3.0 -1.0 0.0))
             (origins (lambda (m) (map (lambda (t) (args t 'origin))
                                       (keep (lambda (x) (eq? (car x) 'turnout)) (items-of m))))))
        (check "objects moved together"
               (map close-xy? (origins m6) (map (lambda (o) (list (+ (car o) 3.0) (- (cadr o) 1.0))) (origins m5)))
               '(#t #t))
        (check "the track joined to one follows"
               (close-xy? (args (car (entries (car (keep (lambda (x) (eq? (car x) 'straight)) (items-of m6))) 'end)) 'pos)
                         '(13.0 11.0))
               #t))
      ;; Deleting it leaves the track, standing on the end it met.
      (let* ((m4 (delete-track m2 (value (car t2) 'id))))
        (check "object deleted" (list (sketch-objects m4) (map car (items-of m4)))
               '(() (straight)))
        (check "its hidden points go, the shared one stays"
               (length (entries (entry m4 'sketch) 'point)) (+ 4 2))
        (check "and the track is open" (entries (car (entries (car (items-of m4)) 'end)) 'to) '())))
    ;; Dropped on a track end, it comes to the track, lined up exactly.
    (let* ((m2 (add-line m0 '(4.0 12.0 0.0) '(20.0 12.0 0.0) #t))
           (pt (cadr (last-of (entries (entry m2 'sketch) 'point))))
           (m3 (place-object m2 turnout 20.1 12.05 2.0 (list (cons 0 pt))))
           (s (car (keep (lambda (x) (eq? (car x) 'straight)) (items-of m3))))
           (t (car (keep (lambda (x) (eq? (car x) 'turnout)) (items-of m3)))))
      (check "the track stays put" (end-xys s) '((4.0 12.0) (20.0 12.0)))
      (check "the object meets it" (list (args t 'origin) (value t 'angle)) '((20.0 12.0) 0.0))
      (check "they are linked" (value (car (entries t 'end)) 'to) (value s 'id))
      (check "saved and loaded the same"
             (begin (save-document (temp "objects.rjm") m3) (load-document (temp "objects.rjm")))
             m3)
      (let ((l (module->xtc m3)))
        (check "exported as an XTrackCAD turnout"
               (and (member "TURNOUT 2 0 0 0 0 N 2 20.000000 12.000000 0 0.000000 \"Test\t#6 Right\tT-6R\"" l) #t)
               #t)
        (check "linked in the export"
               (and (member "\tT4 1 20.000000 12.000000 270.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000 " l) #t)
               #t))
      ;; Placed apart and askew, then dragged by its body with its free end
      ;; snapped to the track's: turned about that end and joined, the same
      ;; as dropping it there when placed.
      (let* ((m4 (place-object m2 turnout 30.0 5.0 10.0))
             (e0 (car (map car (object-end-points (car (sketch-objects m4))))))
             (m5 (move-objects m4 '(1) -10.0 7.0 -10.0 '(30.0 5.0) (list (cons e0 pt))))
             (s5 (car (keep (lambda (x) (eq? (car x) 'straight)) (items-of m5))))
             (t5 (car (keep (lambda (x) (eq? (car x) 'turnout)) (items-of m5)))))
        (check "snapped: the track stays put" (end-xys s5) '((4.0 12.0) (20.0 12.0)))
        (check "snapped: turned and moved onto it"
               (list (near-xy? (args t5 'origin) '(20.0 12.0)) (near? (value t5 'angle) 0.0)) '(#t #t))
        (check "snapped: linked" (value (car (entries t5 'end)) 'to) (value s5 'id))
        (check "snapped: the end takes the track's point"
               (list (length (entries (entry m5 'sketch) 'point)) (memv e0 (map cadr (entries (entry m5 'sketch) 'point))))
               (list (length (entries (entry m3 'sketch) 'point)) #f))
        (check "snapped: held in line"
               (length (keep (lambda (c) (eq? (caddr c) 'parallel)) (entries (entry m5 'sketch) 'constraint)))
               (length (keep (lambda (c) (eq? (caddr c) 'parallel)) (entries (entry m3 'sketch) 'constraint))))
        (check "an end already joined is not joined again"
               (move-objects m5 '(1) 0.0 0.0 0.0 '(20.0 12.0) (list (cons pt pt)))
               (move-objects m5 '(1) 0.0 0.0 0.0 '(20.0 12.0)))))))

;;; settings file and parts files

(define (write-settings-text text)
  (create-directory (temp "config") #t)
  (call-with-output-file (temp "config/settings") (lambda (p) (display text p))))

(write-settings-text (sprintf ";; hand-written\n(settings\n  (library ~s ~s)\n  (library \"~~/rj-nowhere\")\n  (xtrackcad ~s))\n"
                         (fixture "parts") (temp "no-such") (fixture "params")))
(check "settings: library folders, the settings folder's first, only those there"
       (begin (create-directory (temp "config/library") #t) (parts-dirs))
       (list (temp "config/library") (fixture "parts")))
(check "settings: ~ is home"
       (setting-values (read-settings) 'library)
       (list (fixture "parts") (temp "no-such")
             (string-append (home-folder) "/rj-nowhere")))
(check "settings: XTrackCAD's folders" (xtrackcad-dirs) (list (fixture "params")))
(write-settings-text "(settings (library \"unclosed)")
(check "settings: unreadable is none" (read-settings) '())
;; ... and left alone, hand edits and all, until mended; the panel says why.
(let* ((s (make-session))
       (before (file-text (temp "config/settings")))
       (r (rpc s "set-setting" "name" "Pat")))
  (check "settings: unreadable not written over" (reply-ok? r) #f)
  (check "settings: still as it was" (file-text (temp "config/settings")) before)
  (check "settings: why told"
         (string? (cdr (assoc "problem" (cdr (assoc "settings" (rpc s "settings"))))))
         #t))
(write-settings-text "(settings)")
(check "settings: readable, no problem" (settings-problem) #f)
(check "settings: XTrackCAD where it is usually installed, without them"
       (xtrackcad-dirs '()) (keep directory-exists? '("/usr/share/xtrkcad/params" "/usr/local/share/xtrkcad/params"
                                                      "/opt/homebrew/share/xtrkcad/params")))

(let* ((path (fixture "parts/hand-laid.rjp"))
       (n (parts-objects path "N"))
       (t (car n)))
  (check "parts: the scale asked for" (map object-title-text n) '("Test #6 Right T-6R" "Test Tool shed"))
  (check "parts: HO too" (map object-title-text (parts-objects path "HO")) '("Test HO straight"))
  (check "parts: told where from"
         (map (lambda (k) (value t k)) '(scale kind library collection group from))
         '("N" track "Test parts" "Hand-laid N" "Turnouts" "hand-laid.rjp"))
  (check "parts: ends, paths, shapes and the rest kept"
         (list (length (entries t 'end)) (length (entries t 'path)) (length (args t 'geometry)) (value t 'note))
         '(3 2 3 "kept as it is"))
  (check "parts: a structure" (list (value (cadr n) 'kind) (value (cadr n) 'group)) '(structure "Buildings"))
  (check "parts: placed as XTrackCAD's are"
         (length (entries (entry (place-object (new-module "P" 48.0 24.0) t 10.0 12.0 0.0) 'sketch) 'object))
         1))

(define (bad-parts name text)
  (let ((p (temp name))) (call-with-output-file p (lambda (o) (display text o))) p))
(let ((ok-end "(end (pos 0.0 0.0) (angle 90.0))"))
  (check "parts: library and collection from the file when not given"
         (let ((o (car (parts-objects (bad-parts "Mine.rjp" (sprintf "(parts (format-version 1) (object (title \"A\") (scale \"N\") ~a))" ok-end)) "N"))))
           (list (value o 'library) (value o 'collection) (value o 'kind) (entry o 'group)))
         '("Railjoiner" "Mine" track #f))
  (check-error "parts: not one" "not a Railjoiner parts file"
               (lambda () (parts-objects (bad-parts "m.rjp" "(module)") "N")))
  (check-error "parts: newer" "reads up to 1"
               (lambda () (parts-objects (bad-parts "v.rjp" "(parts (format-version 2))") "N")))
  (check-error "parts: no scale" "has no scale"
               (lambda () (parts-objects (bad-parts "s.rjp" (sprintf "(parts (format-version 1) (object (title \"A\") ~a))" ok-end)) "N")))
  (check-error "parts: track without ends" "needs at least one end"
               (lambda () (parts-objects (bad-parts "e.rjp" "(parts (format-version 1) (scale \"N\") (object (title \"A\") (kind track)))") "N")))
  (check-error "parts: a path past the shapes" "names shapes 1 to 1 only"
               (lambda () (parts-objects (bad-parts "p.rjp" (sprintf "(parts (format-version 1) (scale \"N\") (object (title \"A\") ~a (path \"N\" 1 2) (geometry (track-line 0 0 1 0))))" ok-end)) "N")))
  (check-error "parts: an end without its angle" "angle"
               (lambda () (parts-objects (bad-parts "a.rjp" "(parts (format-version 1) (scale \"N\") (object (title \"A\") (end (pos 0 0))))") "N"))))

;; The session reads the library from the folders the settings give, in the
;; module's scale: Railjoiner's parts files, then XTrackCAD's.
(write-settings-text (sprintf "(settings (xtrackcad ~s))" (fixture "params")))
(let ((s (make-session)))
  (rpc s "new" "Objects" 48 24)
  (let ((r (rpc s "library")))
    (check "library listed" (map (lambda (o) (cdr (assoc "name" o)))
                                 (cdr (assoc "objects" r)))
           '("Straight 5 in" "#6 Right" "Shed")))
  (check "library shapes for the ghost"
         (length (cdr (assoc "ends" (rpc s "library-shapes" 1)))) 3)
  (let* ((r (rpc s "place-object" 1 10 12 90))
         (pts (cdr (assoc "points" (view-value r "sketch")))))
    (check "placed from the library" (reply-ok? r) #t)
    (check "hidden points marked"
           (length (keep (lambda (p) (cdr (assoc "hidden" p))) pts)) 5))
  (check "moved by the session" (reply-ok? (rpc s "move-object" 1 1 0 0)) #t)
  (let ((r (rpc s "preview-objects" (vector 1) 2 0)))
    (check "a drag previewed" (and (reply-ok? r) (pair? (cdr (assoc "points" r)))) #t))
  (check "dragged by the session" (reply-ok? (rpc s "move-objects" (vector 1) 2 0 0)) #t)
  ;; A straight dropped on the turnout's far end, joined there.
  (let* ((r (rpc s "place-object" 0 11 6 180 (vector (vector 0 11)))))
    (check "placed with a join" (reply-ok? r) #t)
    (check "joined by the session"
           (length (keep (lambda (c) (string=? (cdr (assoc "kind" c)) "parallel"))
                         (cdr (assoc "constraints" (view-value r "sketch")))))
           1))
  (check "no such object" (reply-ok? (rpc s "place-object" 9 0 0 0)) #f))

(write-settings-text (sprintf "(settings (library ~s ~s) (xtrackcad ~s))"
                         (fixture "parts") temp-dir (fixture "params")))
(let ((s (make-session)))
  (rpc s "new" "Objects" 48 24)
  (let ((r (rpc s "library")))
    (check "library: parts files first"
           (map (lambda (o) (list (cdr (assoc "library" o)) (cdr (assoc "name" o))))
                (cdr (assoc "objects" r)))
           '(("Test parts" "#6 Right") ("Test parts" "Tool shed") ("Railjoiner" "")
             ("XTrackCAD" "Straight 5 in") ("XTrackCAD" "#6 Right") ("XTrackCAD" "Shed")))
    (check "library: files that could not be read told"
           (map (lambda (p) (car (string-split p ":"))) (cdr (assoc "problems" r)))
           '("a.rjp" "e.rjp" "m.rjp" "p.rjp" "s.rjp" "v.rjp")))
  (check "library: placed from a parts file" (reply-ok? (rpc s "place-object" 0 10 12 0)) #t))
(write-settings-text "(settings)")

;;; The About box: the version from VERSION, and each licence in full.
(let* ((r (rpc (make-session) "about"))
       (got (lambda (k) (cdr (assoc k r))))
       (notices (got "notices")))
  (check "about: the version is VERSION's"
         (got "version")
         (call-with-input-file "../VERSION" (lambda (p) (read-line p))))
  (check "about: named with it" (substring (got "text") 0 (string-length "Railjoiner 0"))
         "Railjoiner 0")
  (check "about: the licences built in"
         (map (lambda (n) (cdr (assoc "name" n))) notices)
         (append '("Railjoiner" "CHICKEN Scheme" "webview")
                 (if (eq? (software-type) 'windows) '("MinGW-w64 runtime" "winpthreads") '())))
  (check "about: each licence in full"
         (map (lambda (n) (> (string-length (cdr (assoc "text" n))) 900)) notices)
         (map (lambda (n) #t) notices)))

;;; The manual's Markdown, and the manual built in.
(let ((md (lambda (t) (markdown->html t))))
  (check "markdown: a number wrapped to a line's start stays in the paragraph"
       (markdown->html "Part of Windows\n11. On a computer without it.\n")
       "<p>Part of Windows\n11. On a computer without it.</p>\n")
(check "markdown: 1. still starts a list after a paragraph"
       (markdown->html "Steps:\n1. One\n2. Two\n")
       "<p>Steps:</p>\n<ol>\n<li>One</li>\n<li>Two</li>\n</ol>\n")
(check "markdown: a heading, with an id from its words"
         (md "## Laying *track*, by hand")
         "<h2 id=\"laying-track-by-hand\">Laying <em>track</em>, by hand</h2>\n")
  (check "markdown: a paragraph's marks, and HTML shown as text"
         (md "**Shift-C** and `a<b>` & [the keys](keys.md#tools)\nand \\*this\\*")
         "<p><strong>Shift-C</strong> and <code>a&lt;b&gt;</code> &amp; <a href=\"keys.md#tools\">the keys</a>\nand *this*</p>\n")
  (check "markdown: a tight list, nested"
         (md "- one\n- two\n  - under\n- three\r\n  lazy")
         "<ul>\n<li>one</li>\n<li>two<ul>\n<li>under</li>\n</ul></li>\n<li>three\nlazy</li>\n</ul>\n")
  (check "markdown: a loose list, numbered"
         (md "1. first\n\n   more\n2. second")
         "<ol>\n<li><p>first</p>\n<p>more</p>\n</li>\n<li><p>second</p>\n</li>\n</ol>\n")
  (check "markdown: a table, a quote and code"
         (md "| Key | Does |\n|---|---|\n| A \\| B | x |\n\n> note\n\n```\n<pre>\n```")
         "<table>\n<thead><tr><th>Key</th><th>Does</th></tr></thead>\n<tbody>\n<tr><td>A | B</td><td>x</td></tr>\n</tbody>\n</table>\n<blockquote>\n<p>note</p>\n</blockquote>\n<pre><code>&lt;pre&gt;</code></pre>\n")
  (check "markdown: a picture's source given to the page"
         (markdown->html "![The window](images/w.png)" (lambda (l) l) (lambda (i) (string-append "x:" i)))
         "<p><img src=\"x:images/w.png\" alt=\"The window\"></p>\n")
  (check "markdown: the title" (markdown-title "Some text\n\n# The *first* heading\n## Not this") "The first heading"))

(let* ((r (rpc (make-session) "help"))
       (pages (map (lambda (p) (cdr (assoc "page" p))) (cdr (assoc "pages" r)))))
  (check "help: the contents first" (cons (cdr (assoc "page" r)) (car pages)) '("index.md" . "index.md"))
  (check "help: the pages in the contents' order"
         (and (member "getting-started.md" pages) (member "keys.md" pages)
              (< (length (member "keys.md" pages)) (length (member "getting-started.md" pages))))
         #t)
  (check "help: where the downloads are on the web"
         (let ((site (cdr (assoc "site" r))))
           (list (substring-index "http" site) (string-ref site (- (string-length site) 1)))) '(0 #\/))
  (check "help: a page not there" (reply-ok? (rpc (make-session) "help" "no-such.md")) #f)
  ;; Every link goes to a page there, and to a heading on it; every picture
  ;; is built in.
  (let ((bad '()))
    (for-each
     (lambda (name)
       (let* ((page (help-page name)) (html (cadr page)))
         (let loop ((i 0))
           (let ((j (substring-index "href=\"" html i)))
             (when j
               (let* ((k (substring-index "\"" html (+ j 6)))
                      (href (substring html (+ j 6) k))
                      (parts (string-split href "#" #t))
                      (target (if (string=? (car parts) "") name (car parts)))
                      (there (help-page target)))
                 ;; Links to downloads go beside the manual's web pages.
                 (unless (or (and (not (string=? (car parts) ""))
                                  (not (let ((f (car parts))) (and (> (string-length f) 3) (substring=? ".md" f 0 (- (string-length f) 3))))))
                             there)
                   (set! bad (cons (string-append name ": " href) bad)))
                 (unless (or (not there) (and there
                              (or (null? (cdr parts))
                                  (substring-index (string-append "id=\"" (cadr parts) "\"")
                                                   (cadr there)))))
                   (set! bad (cons (string-append name ": " href) bad)))
                 (loop k)))))
         (when (substring-index "src=\"images/" html)
           (set! bad (cons (string-append name ": a picture not built in") bad)))))
     pages)
    (check "help: every link and picture found" (reverse bad) '())))

;;; Settings from the window: written whole, with a note that comments go.
(write-settings-text ";; mine\n(settings (frobnicate 3) (library \"/rj-nowhere\"))\n")
(let* ((s (make-session))
       (got (lambda (r k) (cdr (assoc k (cdr (assoc "settings" r)))))))
  (check "settings: shown, defaults where none" (got (rpc s "settings") "aisle") 36)
  (check "settings: a missing folder said" (got (rpc s "settings") "missing") '("/rj-nowhere"))
  (check "settings: a name, trimmed" (got (rpc s "set-setting" "name" "  Pat Smith ") "name") "Pat Smith")
  (check "settings: an aisle" (got (rpc s "set-setting" "aisle" 42) "aisle") 42)
  (check "settings: paper" (got (rpc s "set-setting" "paper" "tabloid") "paper") "tabloid")
  (check "settings: no such paper" (reply-ok? (rpc s "set-setting" "paper" "napkin")) #f)
  (check "settings: track coloured by grade unless turned off" (got (rpc s "settings") "gradeColours") #t)
  (check "settings: grade colours off" (got (rpc s "set-setting" "grade-colours" #f) "gradeColours") #f)
  (check "settings: grade colours off, kept" (setting-value (read-settings) 'grade-colours #t) #f)
  (check "settings: grade colours on again, entry gone"
         (begin (rpc s "set-setting" "grade-colours" #t) (assq 'grade-colours (read-settings))) #f)
  (check "settings: no aisle of nothing" (reply-ok? (rpc s "set-setting" "aisle" 0)) #f)
  (check "settings: a new folder must be there" (reply-ok? (rpc s "set-setting" "library" (vector "/rj-nowhere" "/rj-nope"))) #f)
  (check "settings: one already listed may be missing, and a slash at the end goes"
         (got (rpc s "set-setting" "library" (vector "/rj-nowhere" (string-append (temp "config") "/"))) "library")
         (list "/rj-nowhere" (temp "config")))
  (let ((text (with-input-from-file (temp "config/settings") read-string)))
    (check "settings: the file says comments go, at its top"
           (and (char=? (string-ref text 0) #\;) (< (substring-index "comments are lost" text) (substring-index "(settings" text))) #t)
    (check "settings: a hand comment is gone" (substring-index "mine" text) #f)
    (check "settings: what it does not know is kept" (and (substring-index "(frobnicate 3)" text) #t) #t))
  (rpc s "new" "Mine" 48 24)
  (check "settings: a new module's owner" (value (session-doc s) 'owner) "Pat Smith")
  (rpc s "new-layout" "Show")
  (check "settings: a new layout's drawer, paper and aisle"
         (map (lambda (k) (value (session-doc s) k)) '(drawn-by paper aisle))
         '("Pat Smith" tabloid 42.0))
  (check "settings: the default takes the entry away"
         (begin (rpc s "set-setting" "aisle" 36) (assq 'aisle (read-settings))) #f)
  ;; The narrowest way through: a gap of 15 in is an aisle under 3 ft until
  ;; the settings say 18 in is no way through.
  (parameterize ((narrowest-way 18.0)) (check "settings: the gap is a parameter" (narrowest-way) 18.0))
  (rpc s "set-setting" "narrowest-gap" 18)
  (check "settings: the gap set" (got (rpc s "settings") "narrowestGap") 18))
(write-settings-text "(settings)")

;;; drawings: lines and arcs of the kind drawing, fills, and labels

(define (drawing-items m)
  (apply append (map (lambda (s) (keep drawing-item? (cdr s))) (module-sections m))))
(define (drawing-shapes-of m) (apply append (map (lambda (d) (args d 'geometry)) (drawing-items m))))
(define (shape-tags m) (map car (drawing-shapes-of m)))
(define (shape-body-numbers g) (keep number? (cdr g)))

;; A rectangle's two corners snap as a line's ends do.
(define (memf-close m x y)
  (pair? (keep (lambda (p) (and (close? (cadr p) x) (close? (caddr p) y))) (points-in m))))
(define (points-in m) (map cdr (entries (entry m 'sketch) 'point)))
(let* ((m (new-module "Snapped" 48.0 24.0))
       (count (lambda (x) (length (points-in x))))
       (kinds (lambda (x) (map caddr (entries (entry x 'sketch) 'constraint))))
       (rect (lambda (m x0 y0 x1 y1 tol) (add-rectangle m x0 y0 x1 y1 'drawing #f #f tol tol)))
       (corner (rect m 47.7 0.2 60.0 10.0 1.0))
       (middle (rect m 30.0 40.0 24.3 23.8 1.0)))
  (check "rectangle: a corner on a point shares it" (- (count corner) (count m)) 3)
  (check "rectangle: and the rest is square to it"
         (and (memf-close corner 48.0 10.0) (memf-close corner 60.0 0.0) #t) #t)
  (check "rectangle: a corner on a midpoint is tied there"
         (and (memv 'midpoint (kinds middle)) (memf-close middle 24.0 24.0) #t) #t)
  (check "rectangle: with no reach, nothing snaps"
         (- (count (rect m 47.7 0.2 60.0 10.0 0.0)) (count m)) 4))
;; Drawn in the gap between two others, it shares their sides.
(let* ((m (new-module "Gap"))
       (rect (lambda (m x0 y0 x1 y1) (add-rectangle m x0 y0 x1 y1 'edge #f #f 1.0 1.0)))
       (two (rect (rect m 0.0 0.0 24.0 24.0) 48.0 0.0 72.0 24.0))
       (three (rect two 24.2 0.1 47.9 23.8)))
  (check "gap: no points added" (length (points-in three)) (length (points-in two)))
  (check "gap: two sides added" (length (sketch-lines three)) 10)
  (check "gap: three sections" (length (module-sections three)) 3)
  (check "gap: a valid module" (document-errors three) '())
  (check-error "gap: not drawn twice" "already" (lambda () (rect three 24.0 0.0 48.0 24.0))))

(let* ((m (new-module "Town" 48.0 24.0))
       (m1 (add-rectangle m 10.0 4.0 16.0 8.0 'drawing "#aa0000"))
       (lines (keep drawing-line? (sketch-lines m1))))
  (check "drawing: a rectangle of four lines" (length lines) 4)
  (check "drawing: in its colour" (map (lambda (l) (shape-colour-of (cdddr l))) lines)
         '("#aa0000" "#aa0000" "#aa0000" "#aa0000"))
  (check "drawing: held square, free to turn"
         (map cadr (list-tail (map cdr (entries (entry m1 'sketch) 'constraint))
                              (length (entries (entry m 'sketch) 'constraint))))
         '(perpendicular perpendicular perpendicular))
  (check "drawing: mirrored as a drawing item" (shape-tags m1) '(line line line line))
  (check "drawing: no edges, so no new section" (length (module-sections m1)) 1)
  (check-error "drawing: not track" "not track" (lambda () (add-rectangle m 0.0 0.0 1.0 1.0 'track)))
  (check-error "rectangle: needs some size" "width and height"
               (lambda () (add-rectangle m 10.0 4.0 10.0 8.0 'drawing)))
  (let* ((m2 (fill-at m1 12.0 6.0 "#c0c0c0"))
         (f (fill-shapes m2)))
    (check "fill: the area round the click" (map cadr f) '("#c0c0c0"))
    (check "fill: under the lines" (car (shape-tags m2)) 'filled-polygon)
    (check "fill: recoloured" (map cadr (fill-shapes (fill-at m2 12.0 6.0 "#00ff00"))) '("#00ff00"))
    (check "fill: the same colour again takes it off" (fill-shapes (fill-at m2 12.0 6.0 "#c0c0c0")) '())
    (check-error "fill: only inside drawing lines" "No area closed off"
                 (lambda () (fill-at m2 30.0 20.0 "#c0c0c0")))
    ;; The fill follows its lines when they move.
    (let* ((corner (cadr (car (keep drawing-line? (sketch-lines m2)))))
           (m3 (move-sketch-point m2 corner 9.0 3.0))
           (poly (caddr (car (fill-shapes m3)))))
      (check "fill: follows its lines" (and (member '(9.0 3.0) (map (lambda (p) (map (lambda (v) (/ (round (* v 1e3)) 1e3)) p)) poly)) #t) #t))
    ;; A line of its ring deleted: the fill is no longer closed, and noted.
    (let* ((m4 (delete-line m2 (car (car (keep drawing-line? (sketch-lines m2)))))))
      (check "fill: open once a line goes" (map caddr (fill-shapes m4)) '(#f)))
    (let ((s (make-session)) (path (temp "filled.rjm")))
      (save-document path m2)
      (rpc s "open" path)
      (check "fill: noted in the checks"
             (pair? (keep (lambda (i) (substring-index "no longer closed" (cdr (assoc "text" i))))
                          (view-value (rpc s "delete-line" (car (car (keep drawing-line? (sketch-lines m2))))) "issues")))
             #t)))
  (check "drawing: an arc" (begin
                             (shape-tags (add-arc m '(2.0 2.0 0.0) '(6.0 2.0 0.0) 4.0 4.0 'drawing)))
         '(arc))
  (check "drawing: the arc's compass shape"
         (map (lambda (v) (/ (round (* 1000.0 v)) 1000.0))
              (shape-body-numbers (car (drawing-shapes-of (add-arc m '(2.0 2.0 0.0) '(6.0 2.0 0.0) 4.0 4.0 'drawing)))))
         '(2.0 4.0 2.0 270.0 180.0))
  (check "drawing: set-colour"
         (let* ((l (car (keep drawing-line? (sketch-lines m1))))
                (m5 (set-colour m1 (list (list 'line (car l))) "#123456")))
           (shape-colour-of (cdddr (assv (car l) (sketch-lines m5)))))
         "#123456")
  (check "drawing: construction stays out" (shape-tags (add-line m '(1.0 1.0 0.0) '(3.0 1.0 0.0))) '())
  ;; DXF and XTrackCAD take them.
  (let ((d (section-dxf (fill-at m1 12.0 6.0 "#c0c0c0") "main")))
    (check "drawing: DXF layer" (dxf-entities d "DRAWING") '("LINE" "LINE" "LINE" "LINE"))
    (check "drawing: not construction too" (dxf-entities d "CONSTRUCTION") '()))
  (check "drawing: exported as a DRAW"
         (pair? (keep (lambda (l) (and (>= (string-length l) 5) (string=? (substring l 0 5) "DRAW ")))
                      (module->xtc (fill-at m1 12.0 6.0 "#c0c0c0"))))
         #t))

;; Circles, widths, and fills and labels taken with a selection.
(let* ((m (new-module "Tank" 48.0 24.0))
       (m1 (add-circle m '(20.0 12.0 0.0) '(23.0 12.0 0.0) 'drawing "#336699" 0.03125))
       (c (car (sketch-circles m1))))
  (check "circle: drawn" (list (length (sketch-circles m1)) (circle-kind c)) '(1 drawing))
  (check "circle: mirrored all the way round, with its width"
         (drawing-shapes-of m1) '((arc 3.0 20.0 12.0 0.0 360.0 (colour "#336699") (width 0.03125))))
  (check-error "circle: not track" "construction or drawing"
               (lambda () (add-circle m '(5.0 5.0 0.0) '(6.0 5.0 0.0) 'track)))
  (check "circle: a radius holds it"
         (let ((m2 (add-constraint m1 'radius (list (cadr c) (caddr c)) 4.0)))
           (car (shape-body-numbers (car (drawing-shapes-of m2)))))
         4.0)
  ;; A rectangle inside it: a click in the rectangle fills that, one outside
  ;; it but in the circle fills the circle.
  (let* ((m2 (add-rectangle m1 19.0 11.0 21.0 13.0 'drawing "#000000"))
         (m3 (fill-at (fill-at m2 20.0 12.0 "#ff0000") 22.5 12.0 "#00ff00")))
    (check "circle: the smaller area is filled" (map cadr (fill-shapes m3)) '("#ff0000" "#00ff00"))
    (check "circle: a disc for its fill" (car (assq 'disc (map shape-body (drawing-shapes-of m3))))
           'disc)
    (check "circle: deleted with its fill" (map cadr (fill-shapes (delete-circle m3 (car c)))) '("#ff0000"))
    (check "circle: its points go too"
           (length (entries (entry (delete-circle m3 (car c)) 'sketch) 'point))
           (- (length (entries (entry m3 'sketch) 'point)) 2))
    ;; Taken with a selection: recoloured or deleted as one.
    (let ((f (car (car (fill-shapes m3)))))
      (check "fill: recoloured with others" (map cadr (fill-shapes (set-colour m3 (list (list 'fill f) (list 'circle (car c))) "#0000ff")))
             '("#0000ff" "#00ff00"))
      (check "fill: deleted with others" (map car (fill-shapes (delete-many m3 (list (list 'fill f))))) (list (+ f 1)))))
  ;; Widths go on drawing lines only.
  (let* ((m4 (add-line (add-line m '(1.0 1.0 0.0) '(5.0 1.0 0.0) 'drawing) '(1.0 3.0 0.0) '(5.0 3.0 0.0)))
         (ls (drawn-lines m4))
         (m5 (set-width m4 (map (lambda (l) (list 'line (car l))) ls) 0.0625)))
    (check "width: drawing lines take it" (map (lambda (l) (shape-width-of (cdddr l))) (drawn-lines m5)) '(0.0625 #f))
    (check "width: none again" (map (lambda (l) (shape-width-of (cdddr l)))
                                    (drawn-lines (set-width m5 (list (list 'line (car (car ls)))) 0))) '(#f #f))
    (check "width: to XTrackCAD"
           (pair? (keep (lambda (l) (substring-index "L3 4210752 0.062500 " l)) (module->xtc m5))) #t)))

;; Areas closed off by circles and lines together.
(let* ((m (add-circle (new-module "Mixed" 48.0 24.0) '(20.0 12.0 0.0) '(24.0 12.0 0.0) 'drawing))
       (m1 (add-line m '(16.05 12.0 0.3) '(20.0 16.05 0.3) 'drawing))
       (area (lambda (m colour)
               (let ((f (keep (lambda (f) (equal? (cadr f) colour)) (fill-shapes m))))
                 (and (pair? f) (caddr (car f)) (abs (polygon-area (caddr (car f)))))))))
  (check "mixed: a line's ends snap onto a circle"
         (length (keep (lambda (k) (eq? k 'on-arc)) (kinds-of m1))) 2)
  ;; A chord: the two sides fill apart, though their corners are the same.
  (let* ((m2 (fill-at m1 18.0 15.0 "#ff0000"))
         (m3 (fill-at m2 21.0 11.0 "#00ff00")))
    (check "mixed: the small side of a chord"
           (< (abs (- (area m3 "#ff0000") (* 8.0 (- (/ pi 2.0) 1.0)))) 0.1) #t)
    (check "mixed: the large side" (< (abs (- (area m3 "#00ff00") (- (* 16.0 pi) (* 8.0 (- (/ pi 2.0) 1.0))))) 0.2) #t)
    (check "mixed: a fill keeps its sides" (args (car (sketch-fills m3)) 'sides) '((circle 1) (line 5)))
    (check "mixed: clicked again, only that side's fill goes"
           (map cadr (fill-shapes (fill-at m3 21.0 11.0 "#00ff00"))) '("#ff0000"))
    (check "mixed: drawn as filled shapes"
           (length (keep (lambda (g) (eq? (car g) 'filled-polygon)) (drawing-shapes-of m3))) 2)
    (check "mixed: a fill whose circle goes is kept, not drawn"
           (map caddr (fill-shapes (delete-circle m3 1))) '(#f #f)))
  ;; Outside the circle: lines closing off a corner with a quarter of it.
  (let* ((m4 (add-line (add-line (add-line (add-line m '(24.0 12.0 0.3) '(30.0 12.0 0.0) 'drawing)
                                           '(30.0 12.0 0.3) '(30.0 20.0 0.0) 'drawing)
                                 '(30.0 20.0 0.3) '(20.0 20.0 0.0) 'drawing)
                       '(20.0 20.0 0.3) '(20.0 16.05 0.3) 'drawing))
         (m5 (fill-at m4 27.0 17.0 "#0000ff")))
    (check "mixed: an area running round the outside of a circle"
           (< (abs (- (area m5 "#0000ff") (- 80.0 (* 4.0 pi)))) 0.1) #t)
    (check "mixed: that side goes clockwise" (and (member '(circle 1 cw) (args (car (sketch-fills m5)) 'sides)) #t) #t)
    (check "mixed: the circle alone still fills whole"
           (< (abs (- (area (fill-at m4 21.0 11.0 "#00ff00") "#00ff00") (* 16.0 pi))) 0.1) #t)))

;; Labels turned, coloured, moved and deleted together.
(let* ((m (add-label (add-label (new-module "Turn" 48.0 24.0) "One" 10.0 10.0 1.0) "Two" 20.0 10.0 1.0))
       (t (rotate-labels m '(0 1) 30.0))
       (texts (lambda (m) (keep (lambda (g) (eq? (car g) 'text)) (drawing-shapes-of m)))))
  (check "label: turned" (map (lambda (l) (value l 'angle 0.0)) (entries t 'label)) '(30.0 30.0))
  (check "label: turned back, no angle" (entry (car (entries (rotate-labels t '(0) -30.0) 'label)) 'angle) #f)
  (check "label: mirrored turned clockwise, as XTrackCAD has it" (map (lambda (g) (list-ref g 3)) (texts t)) '(330.0 330.0))
  (check "label: coloured" (value (cadr (entries (set-colour t '((label 1)) "#aa0000") 'label)) 'colour) "#aa0000")
  (check "label: coloured text" (shape-colour (cadr (texts (set-colour t '((label 1)) "#aa0000")))) "#aa0000")
  (check "label: moved together" (map (lambda (l) (args l 'pos)) (entries (move-labels t '(0 1) 1.0 -2.0) 'label))
         '((11.0 8.0) (21.0 8.0)))
  (check "label: deleted together" (entries (delete-many t '((label 0) (label 1))) 'label) '())
  (check "label: in DXF, turned"
         (let ((d (section-dxf t "main")))
           (and (member "50" d) (member "30.0" d) #t))
         #t))

;; Labels in a module, through the session, mirrored as text.
(let ((s (make-session)))
  (rpc s "new" "Labelled" 48 24)
  (rpc s "add-rectangle" 10 4 16 8 "drawing" "#aa0000")
  (let ((r (rpc s "add-label" "Freight house" 13 6)))
    (check "label: in a module" (map (lambda (l) (cdr (assoc "text" l))) (view-value r "labels")) '("Freight house"))
    (check "label: an inch high" (= 1 (cdr (assoc "size" (car (view-value r "labels"))))) #t)
    (check "label: mirrored as text" (shape-tags (session-doc s)) '(line line line line text)))
  (let ((r (rpc s "fill-at" 12 6 "#c0c0c0")))
    (check "fill: through the session" (map (lambda (f) (cdr (assoc "colour" f))) (cdr (assoc "fills" (view-value r "sketch"))))
           '("#c0c0c0")))
  (let ((r (rpc s "add-line" (point* 20.0 4.0) (point* 26.0 4.0) "drawing" "#0000ff")))
    (check "drawing: a line in the colour given"
           (cdr (assoc "colour" (last-of (cdr (assoc "lines" (view-value r "sketch"))))))
           "#0000ff"))
  (rpc s "delete-label" 0)
  (check "label: deleted, its text goes" (memq 'text (shape-tags (session-doc s))) #f)
  (rpc s "add-label" "Depot" 30 12)
  (check "label: mirrored in points, from its start"
         (map (lambda (v) (/ (round (* 100.0 v)) 100.0))
              (keep number? (cdr (car (keep (lambda (g) (eq? (car g) 'text)) (drawing-shapes-of (session-doc s)))))))
         '(28.62 11.5 0.0 72.0))
  ;; A layout shows the module's drawing as it does a structure's.
  (let ((path (temp "labelled.rjm")))
    (rpc s "save-as" path #t)
    (rpc s "new-layout" "Town")
    (let ((r (rpc s "layout-add" (vector path))))
      (check "drawing: shown in a layout"
             (map (lambda (x) (list (cdr (assoc "col" x)) (cdr (assoc "fill" x))))
                  (cdr (assoc "structures" (car (view-value r "modules")))))
             '(("#c0c0c0" #t) ("#aa0000" #f) ("#aa0000" #f) ("#aa0000" #f) ("#aa0000" #f) ("#0000ff" #f)))
      (check "label: shown in a layout"
             (map (lambda (l) (list (cdr (assoc "text" l)) (exact->inexact (cdr (assoc "x" l)))
                                    (exact->inexact (cdr (assoc "y" l)))))
                  (cdr (assoc "labels" (car (view-value r "modules")))))
             '(("Depot" 30.0 12.0)))
      (let ((pdf (temp "labelled.pdf")))
        (when (file-exists? pdf) (delete-file pdf))
        (rpc s "print-pdf" pdf)
        (check "label: on the printed sheet"
               (and (substring-index "(Depot)" (with-input-from-file pdf read-string)) #t) #t)))))

;; A structure drawn as a part: walls, a roof filled, a label; saved and
;; opened again, nothing doubled.
(let ((s (make-session))
      (path (temp "structures.rjp")))
  (when (file-exists? path) (delete-file path))
  (rpc s "new-part" "Shed" "N")
  (rpc s "add-rectangle" 0 0 4 2 "drawing" "#804020")
  (rpc s "fill-at" 1 1 "#a0a0a0")
  (rpc s "add-label" "Shed" 2 1)
  (check "structure part: saved" (reply-ok? (rpc s "save-as" path)) #t)
  (let ((o (car (parts-objects path "N"))))
    (check "structure part: a structure" (value o 'kind) 'structure)
    (check "structure part: its shapes" (map car (args o 'geometry)) '(filled-polygon line line line line text))
    (check "structure part: centred on its origin"
           (map (lambda (p) (if (number? (car p)) (map (lambda (v) (/ (round (* 1000.0 v)) 1000.0)) p) p))
                (cdr (car (args o 'geometry))))
           '((-2.0 1.0) (-2.0 -1.0) (2.0 -1.0) (2.0 1.0) (colour "#a0a0a0")))
    (check "structure part: placed copies leave labels behind" (entry o 'label) #f))
  (rpc s "open" path 0)
  (check "structure part: reopened, nothing doubled"
         (begin (rpc s "save")
                (map car (args (car (parts-objects path "N")) 'geometry)))
         '(filled-polygon line line line line text))
  (check "structure part: its label back" (length (entries (session-doc s) 'label)) 1))

;;; parts drawn in the editor and saved into parts files

(define (copy-file* from to)
  (call-with-output-file to
    (lambda (o) (display (call-with-input-file from (lambda (i) (read-string #f i))) o))))
(define (route-names r) (map cadr (entries r 'path)))
(define (obj-titled objs name)
  (car (keep (lambda (o) (equal? (cadr (args o 'title)) name)) objs)))

;; An object without a sketch, as parts files made elsewhere have, opens as sketch
;; track; its ends and routes are found again from that track.
(let ((s (make-session))
      (path (temp "parts-copy.rjp")))
  (copy-file* (fixture "parts/hand-laid.rjp") path)
  (check "parts-in lists a file's parts"
         (map (lambda (x) (list (cdr (assoc "title" x)) (cdr (assoc "group" x))))
              (cdr (assoc "parts" (rpc s "parts-in" path))))
         '(("Test #6 Right T-6R" "Turnouts") ("Test Tool shed" "Buildings") ("Test HO straight" "")))
  (let ((r (rpc s "open" path 0)))
    (check "part: opened" (reply-ok? r) #t)
    (check "part: its fields" (map (lambda (k) (view-value r k)) '("kind" "name" "maker" "number" "group" "scale"))
           '("part" "#6 Right" "Test" "T-6R" "Turnouts" "N"))
    (check "part: its track as sketch track"
           (map (lambda (l) (cdr (assoc "track" l))) (cdr (assoc "lines" (view-value r "sketch"))))
           '(#t #t))
    (check "part: ends found from the track" (length (view-value r "partEnds")) 3)
    (check "part: routes found" (length (view-value r "routes")) 2)
    (check "part: held where pieces meet in line"
           (sort (map (lambda (c) (cdr (assoc "kind" c))) (cdr (assoc "constraints" (view-value r "sketch")))) string<?)
           '("tangent")))
  (check "part: no edges" (reply-error (rpc s "add-line" (point* 0.0 3.0) (point* 2.0 3.0) "edge"))
         "A part has no edges: draw it as track or construction")
  (rpc s "set-part-text" "number" "T-6R-2")
  (check "part: saved back into its file" (reply-ok? (rpc s "save")) #t)
  (let* ((objs (parts-objects path "N"))
         (o (obj-titled objs "#6 Right")))
    (check "part: in its place, the others kept"
           (map object-title-text objs) '("Test #6 Right T-6R-2" "Test Tool shed"))
    (check "part: as it was" (list (length (entries o 'end)) (route-names o) (value o 'note) (value o 'group))
           '(3 ("Normal" "Reverse") "kept as it is" "Turnouts"))
    (check "part: origin where most routes start" (cdar (entries o 'end)) '((pos 0.0 0.0) (angle 270.0)))
    (check "part: placed copies leave the sketch behind" (list (entry o 'sketch) (entry o 'sketch-origin)) '(#f #f)))
  (check "part: the file's opening comment kept"
         (call-with-input-file path (lambda (i) (read-line i)))
         ";; A small parts file for the tests: one collection, two groups.")
  (check "part: the file keeps the sketch"
         (and (entry (cadr (entries (read-sexp-file path) 'group)) 'name)
              (let ((g (car (entries (read-sexp-file path) 'group))))
                (and (entry (car (entries g 'object)) 'sketch) #t)))
         #t)
  ;; A structure: its drawing kept as it came, colour and all.
  (rpc s "open" path 1)
  (check "part: a structure saved as it was"
         (begin (rpc s "set-part-text" "group" "Sheds") (rpc s "save")
                (let ((o (obj-titled (parts-objects path "N") "Tool shed")))
                  (list (value o 'kind) (value o 'group) (args o 'geometry))))
         '(structure "Sheds" ((polygon (-1.0 -0.5) (1.0 -0.5) (1.0 0.5) (-1.0 0.5) (colour "#804020")))))
  (check "part: an emptied group goes"
         (map (lambda (g) (value g 'name)) (entries (read-sexp-file path) 'group))
         '("Turnouts" "Sheds")))

;; A part drawn from nothing: a straight, and a curve leaving it partway along,
;; saved into a new parts file and opened again.
(let ((s (make-session))
      (path (temp "drawn.rjp")))
  (when (file-exists? path) (delete-file path))
  (rpc s "new-part" "Drawn #5" "N")
  (rpc s "add-line" (point* 10.0 6.0) (point* 20.0 6.0) #t)
  (let ((r (rpc s "add-tangent-arc" (point* 13.0 6.0 0.5) (point* 18.0 7.0))))
    (check "drawn part: a turnout" (list (length (view-value r "partEnds")) (length (view-value r "routes"))) '(3 2))
    (check "drawn part: not on disk" (view-value r "onDisk") #f))
  (rpc s "set-part-text" "maker" "Me")
  (check "drawn part: saved as a new file" (reply-ok? (rpc s "save-as" path)) #t)
  (let ((o (car (parts-objects path "N"))))
    (check "drawn part: its title" (args o 'title) '("Me" "Drawn #5" ""))
    (check "drawn part: origin at the points end, facing out"
           (cdar (entries o 'end)) '((pos 0.0 0.0) (angle 270.0)))
    (check "drawn part: the straight end straight on"
           (map (lambda (x) (/ (round (* 1000.0 x)) 1000.0)) (args (cadr (entries o 'end)) 'pos))
           '(10.0 0.0))
    (check "drawn part: routes named" (route-names o) '("Normal" "Reverse"))
    (check "drawn part: placed in a module"
           (length (entries (entry (place-object (new-module "P" 48.0 24.0) o 10.0 12.0 0.0) 'sketch) 'object))
           1))
  ;; Saved again elsewhere, a part of the same name already there is asked about.
  (rpc s "new-part" "Drawn #5" "N")
  (rpc s "add-line" (point* 0.0 0.0) (point* 5.0 0.0) #t)
  (rpc s "set-part-text" "maker" "Me")
  (check "drawn part: one of that name is asked about"
         (reply-error (rpc s "save-as" path)) "exists: Me Drawn #5 in drawn.rjp")
  (check "drawn part: replaced when asked" (reply-ok? (rpc s "save-as" path #t)) #t)
  (check "drawn part: one part still" (length (parts-objects path "N")) 1)
  (rpc s "new-part" "Straight 5" "N")
  (rpc s "add-line" (point* 0.0 0.0) (point* 5.0 0.0) #t)
  (rpc s "save-as" path)
  (check "drawn part: another added beside it" (map object-title-text (parts-objects path "N"))
         '("Me Drawn #5" "Straight 5"))
  ;; Opened again, it comes back as drawn, sketch and all.
  (let ((r (rpc s "open" path 0)))
    (check "drawn part: reopened" (list (view-value r "name") (length (view-value r "partEnds"))) '("Drawn #5" 2)))
  (check "drawn part: nothing drawn is not saved"
         (begin (rpc s "new-part" "Empty" "N") (reply-error (rpc s "save-as" path)))
         "the part has nothing drawn yet"))

;; A layout shows a module's structures, in their colours, besides its track.
(let* ((s (make-session))
       (path (temp "shed.rjm"))
       (m (place-object (new-module "Shed" 48.0 24.0) (caddr (library-objects test-params "N")) 30.0 4.0 0.0)))
  (save-document path m)
  (rpc s "new-layout" "Sheds")
  (let* ((r (rpc s "layout-add" (vector path)))
         (st (cdr (assoc "structures" (car (view-value r "modules"))))))
    (check "a layout's module brings its structures" (length st) 5)
    (check "in their colours"
           (map (lambda (x) (list (cdr (assoc "col" x)) (cdr (assoc "fill" x)))) st)
           '((null #f) ("#ff0000" #f) (null #f) (null #f) ("#000000" #t))))
  ;; And the printed sheet draws them: the black fill lightened, the red wall.
  (let* ((pdf (temp "sheds.pdf"))
         (r (rpc s "print-pdf" pdf #t))
         (text (call-with-input-file pdf (lambda (p) (read-string #f p)) #:binary)))
    (check "printed" (reply-ok? r) #t)
    (check "structures on the sheet"
           (list (and (substring-index "0.3 0.3 0.3 rg" text) #t) (and (substring-index "1 0 0 RG" text) #t))
           '(#t #t))))

;; A STRUCTURE record placed in XTrackCAD is imported as a drawing that names
;; its part, written back unchanged, and shown and exported in a layout.
(let* ((xtc (temp "shed.xtc")) (rjm (temp "shed-imported.rjm"))
       (m (place-object (new-module "Shed" 48.0 24.0) (caddr (library-objects test-params "N")) 30.0 4.0 0.0)))
  (export-module-xtc m xtc)
  (let-values (((d r) (import-xtc xtc)))
    (let ((st (keep (lambda (x) (and (list? x) (eq? (car x) 'drawing) (entry x 'title)))
                    (apply append (map cdr (entries d 'section))))))
      (check "import: a placed structure" (map (lambda (x) (list (args x 'title) (args x 'origin) (value x 'scale)))
                                               st)
             '((("Test" "Shed" "T-S1") (30.0 4.0) "N")))
      (check "import: its colours" (map shape-colour (args (car st) 'geometry))
             '(#f "#ff0000" #f #f "#000000"))
      (check "import: valid" (document-errors d) '())
      (check "import: written back unchanged" (module->xtc d) (call-with-input-file xtc read-lines)))
    (save-document rjm d))
  (let ((s (make-session)))
    (rpc s "new-layout" "Imported sheds")
    (let ((r (rpc s "layout-add" (vector rjm))))
      (check "a layout shows an imported structure"
             (length (cdr (assoc "structures" (car (view-value r "modules"))))) 5))
    (rpc s "export-xtc" (temp "imported-sheds.xtc") #t)
    (let ((l (call-with-input-file (temp "imported-sheds.xtc") read-lines)))
      (check "and exports it as a STRUCTURE"
             (length (keep (lambda (x) (and (>= (string-length x) 10) (string=? (substring x 0 10) "STRUCTURE ")
                                            (substring-index "\"Test\tShed\tT-S1\"" x)))
                           l))
             1))))

;; A file from before XTrackCAD 5: records closed by a bare END, ends as T
;; and E without elevations, the file closed by END, and Latin-1 text. It
;; imports, and goes back byte for byte.
(let ((path (temp "old.xtc"))
      (lines '("#XTrkCad Version: 4.0.1, Date: Sun Apr  8 12:30:42 2007"
               ""
               "VERSION 10 3.0.0"
               "TITLE1 Old"
               "MAPSCALE 18"
               "ROOMSIZE 56.0 x 17.0"
               "SCALE HO"
               "LAYERS 0 1 0 1 255 0 0 0 0 \"Main\""
               "LAYERS CURRENT 0"
               "STRAIGHT 1 0 0 0 0 HO 2"
               "\tE 4.000000 8.000000 270.000000"
               "\tT 2 10.000000 8.000000 90.000000"
               "\tEND"
               "STRAIGHT 2 0 0 0 0 HO 2"
               "\tT 1 10.000000 8.000000 270.000000"
               "\tE 16.000000 8.000000 90.000000"
               "\tEND"
               "STRUCTURE 3 0 0 0 0 HO 2 20.000000 2.000000 0 0.000000 \"Maker\tShed 30\xb0\t5100\""
               "\tD 0.000000 0.000000"
               "\tL3 0 0.000000 0.000000 0.000000 0 2.000000 0.000000 0"
               "\tEND"
               "END")))
  (call-with-output-file path
    (lambda (o) (for-each (lambda (l) (write-string l #f o) (write-string "\n" #f o)) lines))
    #:binary)
  (let-values (((d r) (import-xtc path)))
    (let ((tracks (keep (lambda (x) (and (list? x) (eq? (car x) 'straight)))
                        (apply append (map cdr (entries d 'section))))))
      (check "old file: its records read" (length tracks) 2)
      (check "old file: T and E ends, linked, no elevation read from the angle"
             (map (lambda (e) (list (args e 'pos) (value e 'angle) (value e 'to #f) (value e 'elevation #f)))
                  (entries (car tracks) 'end))
             '(((4.0 8.0) 270.0 #f #f) ((10.0 8.0) 90.0 2 #f)))
      (check "old file: Latin-1 noted" (value d 'xtc-encoding) 'latin-1)
      (check "old file: its title recoded"
             (map (lambda (x) (args x 'title))
                  (keep (lambda (x) (and (list? x) (eq? (car x) 'drawing) (entry x 'title)))
                        (apply append (map cdr (entries d 'section)))))
             '(("Maker" "Shed 30\xc2\xb0" "5100")))
      (check "old file: valid" (document-errors d) '())
      (let ((back (temp "old-back.xtc")))
        (export-module-xtc d back)
        (check "old file: written back byte for byte"
               (call-with-input-file back (lambda (p) (read-string #f p)) #:binary)
               (call-with-input-file path (lambda (p) (read-string #f p)) #:binary))))))

;; Records only files before XTrackCAD 5 have, all going back byte for byte.
(define (write-lines path lines)
  (call-with-output-file path
    (lambda (o) (for-each (lambda (l) (write-string l #f o) (write-string "\n" #f o)) lines))
    #:binary))
(define (file-bytes path) (call-with-input-file path (lambda (p) (read-string #f p)) #:binary))
(define (doc-items d) (apply append (map cdr (entries d 'section))))
(define (items-of kind d) (keep (lambda (x) (and (pair? x) (eq? (car x) kind))) (doc-items d)))

;; Version 7: a turnout's header has no elevation, and a table edge is a
;; record of one line.
(let ((path (temp "v7.xtc")))
  (write-lines path
               '("#XTrkCad Version: 2.1.1, Date: Tue Aug 25 20:06:44 1998"
                 ""
                 "VERSION 7"
                 "TITLE1 Seven"
                 "ROOMSIZE 48.0 x 24.0"
                 "SCALE N"
                 "LAYERS 0 1 0 1 4 0 0 0 0 \"Main\""
                 "TURNOUT  1 0 0 0 0 N -1 0.015625 4.000000 90.000000 \"Atlas\t2 1/2in Straight\tXXX\""
                 "\tE 0.015625 4.000000 270.000000"
                 "\tE 2.470625 4.000000 90.000000"
                 "\tD 0.000000 0.000000"
                 "\tP \"Normal\" 1"
                 "\tS 0 0.000000 0.000000 0.000000 2.455000 0.000000"
                 "\tEND"
                 "TABLEEDGE 2 0 0 0 0 0.000000 0.000000 0.000000 24.000000"
                 "TABLEEDGE 3 0 0 0 0 0.000000 24.000000 48.000000 24.000000"
                 "END"))
  (let-values (((d r) (import-xtc path)))
    (let ((t (car (items-of 'turnout d))))
      (check "v7: turnout angle and title"
             (list (value t 'angle) (args t 'title))
             '(90.0 ("Atlas" "2 1/2in Straight" "XXX"))))
    (check "v7: table edges are drawn"
           (map (lambda (x) (args x 'geometry)) (items-of 'drawing d))
           '(((table-edge 0.0 0.0 0.0 24.0)) ((table-edge 0.0 24.0 48.0 24.0))))
    (let ((back (temp "v7-back.xtc")))
      (export-module-xtc d back)
      (check "v7: written back byte for byte" (file-bytes back) (file-bytes path)))
    ;; A turnout written afresh into the file keeps version 7's header.
    (let* ((edited (map (lambda (x)
                          (if (and (pair? x) (eq? (car x) 'section))
                              (map (lambda (i)
                                     (if (and (pair? i) (eq? (car i) 'turnout))
                                         (remove-entries i 'xtc-source)
                                         i))
                                   x)
                              x))
                        d))
           (back (temp "v7-edited.xtc")))
      (export-module-xtc edited back)
      (let-values (((d2 r2) (import-xtc back)))
        (let ((t (car (items-of 'turnout d2))))
          (check "v7: a rewritten turnout reads back"
                 (list (value t 'angle) (args t 'title))
                 '(90.0 ("Atlas" "2 1/2in Straight" "XXX"))))))))

;; Version 10: a spiral easement (JOINT) between a straight and a curve, a
;; label of one line, a note and a car with text on lines of their own.
(let ((path (temp "v10.xtc")))
  (write-lines path
               '("#XTrkCad Version: 3.0.0, Date: Sun Mar  5 16:08:47 2000"
                 ""
                 "VERSION 10 3.0.0"
                 "TITLE1 Ten"
                 "SCALE N"
                 "LAYERS 0 1 0 1 255 0 0 0 0 \"Main\""
                 "LAYERS CURRENT 0"
                 "NOTE MAIN 0 0 0 0 20"
                 "A note."
                 ""
                 "Two paragraphs."
                 "END"
                 "STRAIGHT 1 0 0 0 0 N 0"
                 "\tE 0.000000 10.000000 270.000000"
                 "\tT 2 10.000000 10.000000 90.000000"
                 "\tEND"
                 "TEXT 4 0 0 0 0 5.000000 12.000000 0.000000 \"Yard\" 18"
                 "JOINT 2 0 0 0 0 N 0 0.000000 2.000000 12.000000 4.000000 0 0 0 10.000000 10.000000 0 90.000000"
                 "\tT 1 10.000000 10.000000 270.000000"
                 "\tT 3 13.999334 10.111093 93.183100"
                 "\tEND"
                 "CURVE 3 0 0 0 0 N 0 13.999334 22.111093 0 12.000000 0"
                 "\tT 2 13.999334 10.111093 273.183100"
                 "\tE 25.999334 22.111093 0.000000"
                 "\tEND"
                 "CAR 5 N \"Custom\tGondola\t\t\t\t\t\" 769 30100"
                 "From a magazine"
                 "    END"
                 "\tE 1.000000 1.000000 90.000000"
                 "\tEND"
                 "END"))
  (let-values (((d r) (import-xtc path)))
    (let ((j (car (items-of 'cornu d))))
      (check "v10: the JOINT is a shaped easement, curving into the curve"
             (list (pair? (args j 'geometry))
                   (map (lambda (e) (value e 'radius 0.0)) (entries j 'end)))
             '(#t (0.0 12.0))))
    (check "v10: the label reads"
           (map (lambda (x) (args x 'geometry)) (keep (lambda (x) (not (entry x 'title))) (items-of 'drawing d)))
           '(((text 5.0 12.0 0.0 18.0 "Yard"))))
    (check "v10: note and car kept whole" (length (entries d 'xtc-other)) 3)
    (check "v10: valid" (document-errors d) '())
    (let ((back (temp "v10-back.xtc")))
      (export-module-xtc d back)
      (check "v10: written back byte for byte" (file-bytes back) (file-bytes path)))))

;;; --- heights ------------------------------------------------------------------

;; The solver alone: even grades between heights set, a grade carried on
;; past a dead end and into both routes at points, flat with nothing set,
;; and what is set but cannot hold told.
(let ((h (lambda (r) (map (lambda (p) (cons (car p) (/ (round (* 1e4 (cdr p))) 1e4))) (car r)))))
  (check "heights: even between"
         (h (solve-heights '(1 2 3 4) '((1 2 10.0) (2 3 10.0) (3 4 10.0)) '((2 0 1) (3 1 2))
                           '((1 0.0 a) (4 3.0 b)) '()))
         '((1 . 0.0) (2 . 1.0) (3 . 2.0) (4 . 3.0)))
  (check "heights: a grade carried on"
         (h (solve-heights '(1 2 3) '((1 2 10.0) (2 3 10.0)) '((2 0 1)) '((1 0.0 a)) '((0 2.0 g))))
         '((1 . 0.0) (2 . 0.2) (3 . 0.4)))
  (check "heights: both routes carry on"
         (h (solve-heights '(1 2 3 4) '((1 2 10.0) (2 3 10.0) (2 4 10.0)) '((2 0 1) (2 0 2))
                           '((1 0.0 a)) '((0 1.0 g))))
         '((1 . 0.0) (2 . 0.1) (3 . 0.2) (4 . 0.2)))
  (check "heights: flat with nothing set"
         (h (solve-heights '(1 2) '((1 2 10.0)) '() '() '())) '((1 . 0.0) (2 . 0.0)))
  (check "heights: a dead end stays at the height set"
         (h (solve-heights '(1 2 3) '((1 2 10.0) (2 3 30.0)) '((2 0 1)) '((1 1.5 a)) '()))
         '((1 . 1.5) (2 . 1.5) (3 . 1.5)))
  (check "heights: what cannot hold is told"
         (cdr (solve-heights '(1 2) '((1 2 10.0)) '() '((1 0.0 #f) (2 0.0 #f)) '((0 2.0 g))))
         '(#f #f g)))

;; A module of two endplates and track between them, from the end of one's
;; lead to the middle and on to the other's.
(let* ((m0 (add-endplate-on-edge (add-endplate-on-edge (new-module "Grade" 96.0 24.0) "main" 3) "main" 1))
       (m (add-line (add-line m0 '(4.0 12.0 0.1) '(48.0 12.0 0.1) #t) '(48.0 12.0 0.1) '(92.0 12.0 0.1) #t))
       (pt (lambda (m x) (car (car (keep (lambda (p) (and (< (abs (- (cadr p) x)) 0.01) (< (abs (- (caddr p) 12.0)) 0.01)))
                                         (map cdr (entries (entry m 'sketch) 'point)))))))
       (mid (pt m 48.0)) (west (pt m 4.0))
       (ends (lambda (m) (sort (apply append (map (lambda (x) (map (lambda (e) (list (car (args e 'pos)) (value e 'elevation 0.0)))
                                                        (entries x 'end)))
                                       (keep (lambda (x) (and (pair? x) (eq? (car x) 'straight)))
                                             (cdr (car (module-sections m))))))
                     (lambda (a b) (< (car a) (car b))))))
       (rounded (lambda (l) (map (lambda (e) (list (car e) (/ (round (* 1e4 (cadr e))) 1e4))) l)))
       (flat-items (lambda (m) (apply append (map (lambda (x) (keep (lambda (e) (entry e 'elevation)) (entries x 'end)))
                                       (keep (lambda (x) (and (pair? x) (eq? (car x) 'straight)))
                                             (cdr (car (module-sections m))))))))
       (raised (add-height m 'height (list mid) 0.5)))
  (check "heights: flat track has no elevations" (flat-items m) '())
  (check "heights: one set is driving" (cdr raised) #f)
  (check "heights: written into the ends, leads level"
         (rounded (ends (car raised)))
         '((0.0 0.0) (4.0 0.0) (4.0 0.0) (48.0 0.5) (48.0 0.5) (92.0 0.0) (92.0 0.0) (96.0 0.0)))
  (let ((g (add-height (car raised) 'grade (list west mid))))
    (check "heights: a grade the others set comes in driven" (cdr g) #t)
    (check "heights: its value is the grade there"
           (list-ref (car (reverse (entries (entry (car g) 'sketch) 'constraint))) 5)
           (/ (round (* 1e6 (* 100.0 (/ 0.5 44.0)))) 1e6))
    ;; Driven, it follows a change to the height.
    (let* ((hid (constraint-id (car (keep (lambda (c) (eq? (caddr c) 'height)) (entries (entry (car g) 'sketch) 'constraint)))))
           (higher (set-dimension (car g) hid 1.0)))
      (check "heights: a driven grade follows"
             (list-ref (car (reverse (entries (entry higher 'sketch) 'constraint))) 5)
             (/ (round (* 1e6 (* 100.0 (/ 1.0 44.0)))) 1e6))
      (check "heights: no conflicts" (height-conflicts higher) '())
      (check "heights: 2.27% noted"
             (pair? (keep (lambda (i) (substring-index "is over 2%" (caddr i))) (module-issues higher))) #t)
      (check-error "heights: a grade the others set refused" "already set"
                   (lambda () (add-height higher 'grade (list mid (pt higher 92.0)) 3.0)))
      ;; Heights in a file that cannot all hold are told, not forced.
      (let* ((sk (entry higher 'sketch))
             (bad (sync-outlines
                   (map (lambda (x) (if (and (pair? x) (eq? (car x) 'sketch))
                                        (append x (list (list 'constraint 900 'grade west mid 5.0)))
                                        x))
                        higher))))
        (check "heights: disagreeing heights found" (and (memv 900 (height-conflicts bad)) #t) #t)
        (save-document (temp "disagree.rjm") bad)
        (check "heights: disagreeing heights noted"
               (let ((issues (view-value (rpc (make-session) "open" (temp "disagree.rjm")) "issues")))
                 (pair? (keep (lambda (i) (substring-index "cannot" (cdr (assoc "text" i))))
                              (if (vector? issues) (vector->list issues) issues))))
               #t))
      (check-error "heights: driving where the others set it refused" "already set"
                   (lambda () (set-driven (car g) (constraint-id (car (reverse (entries (entry (car g) 'sketch) 'constraint))))
                                          #f)))))
  ;; A height set at a lead's end wins over holding the lead level.
  (let ((lead (add-height (car raised) 'height (list west) 0.3)))
    (check "heights: a lead given a height climbs" (height-conflicts (car lead)) '())
    (check "heights: so it is not level, said"
           (pair? (keep (lambda (i) (and (equal? (cadr i) "Endplate A") (substring-index "level track" (caddr i))))
                        (module-issues (car lead))))
           #t))
  ;; A steep grade, and an endplate raised by other than 3/4 in.
  (let* ((steep (car (add-height m 'height (list mid) 2.0)))
         (plate (pt steep 0.0))
         (up (car (add-height steep 'height (list plate) 0.5))))
    (check "heights: steep noted"
           (length (keep (lambda (i) (substring-index "is over 2%" (caddr i))) (module-issues steep))) 2)
    (check "heights: endplates not 3/4 in apart said"
           (pair? (keep (lambda (i) (substring-index "multiple of 3/4" (caddr i))) (module-issues up))) #t)
    (check "heights: 3/4 in apart is fine"
           (keep (lambda (i) (substring-index "multiple of 3/4" (caddr i)))
                 (module-issues (car (add-height steep 'height (list plate) 0.75))))
           '())
    ;; XTrackCAD is given every end's height, as set.
    (check "heights: exported as heights set"
           (and (member "1 0.000000 0.000000 2.000000 2.000000 0 1 0 2.000000"
                        (map (lambda (l) (let ((f (string-split l " ")))
                                           (if (> (length f) 5) (string-intersperse (list-tail f 5) " ") "")))
                             (module->xtc steep)))
                #t)
           #t))
  ;; Taken off, the ends are flat again.
  (let* ((c (car (keep (lambda (c) (eq? (caddr c) 'height)) (entries (entry (car raised) 'sketch) 'constraint))))
         (gone (delete-constraint (car raised) (constraint-id c))))
    (check "heights: none left, none written" (flat-items (sync-outlines gone)) '())
    (check "heights: deleting one rewrites the ends" (flat-items gone) '()))
  ;; The window is told the pieces, for grades, and the heights found.
  (save-document (temp "heights.rjm") m)
  (let* ((s (make-session))
         (sk (lambda (r) (view-value r "sketch")))
         (as-l (lambda (x) (if (vector? x) (vector->list x) x)))
         (get (lambda (r key) (as-l (cdr (assoc key (sk r))))))
         (_ (rpc s "open" (temp "heights.rjm")))
         (r (rpc s "add-dimension" "height" (vector mid)))
         (c (car (reverse (get r "constraints"))))
         (r2 (rpc s "set-dimension" (cdr (assoc "id" c)) 0.5)))
    (check "heights: window told the pieces"
           ;; Two leads and the two pieces of track.
           (map (lambda (p) (cdr (assoc "tag" p))) (get r2 "pieces")) (quote ("line" "line" "line" "line")))
    (check "heights: window told the height found"
           (map (lambda (h) (cdr (assoc "h" h)))
                (keep (lambda (h) (equal? (cdr (assoc "pt" h)) mid)) (get r2 "heights")))
           '(0.5))
    (check "heights: window told the value"
           (cdr (assoc "value" (car (reverse (get r2 "constraints"))))) 0.5)
    (check "heights: none set, none told"
           (as-l (cdr (assoc "heights" (sk (rpc s "delete-constraint" (cdr (assoc "id" c))))))) '())))

;; A height set is a firm boundary: the climb beyond it does not pull the
;; free track behind it below level, as it did through a turnout in a.rjm.
(let* ((m0 (add-endplate-on-edge (new-module "Spur" 96.0 24.0) "main" 3))
       (m (add-line (add-line (add-line m0 '(4.0 12.0 0.1) '(20.0 12.0 0.1) #t)
                              '(20.0 12.0 0.1) '(40.0 12.0 0.1) #t)
                    '(40.0 12.0 0.1) '(80.0 12.0 0.1) #t))
       (pt (lambda (m x) (car (car (keep (lambda (p) (and (< (abs (- (cadr p) x)) 0.01) (< (abs (- (caddr p) 12.0)) 0.01)))
                                         (map cdr (entries (entry m 'sketch) 'point)))))))
       (m1 (car (add-height m 'height (list (pt m 40.0)) 0.0)))
       (m2 (car (add-height m1 'height (list (pt m1 80.0)) 1.0))))
  (check "heights: no dip behind a height set"
         (< (abs (cdr (assoc (pt m2 20.0) (track-heights m2)))) 1e-6) #t))

;; A grade on a spur leaves the main level: the main through the points, held
;; at 0 by its endplates, carries on as it came, and the spur climbs from the
;; points. Before, the points rose and the main humped.
(let* ((m0 (add-endplate-on-edge (add-endplate-on-edge (new-module "Spur grade" 96.0 24.0) "main" 3) "main" 1))
       (m (add-line m0 '(0.0 12.0 0.1) '(96.0 12.0 0.1) #t))
       (m (add-tangent-arc m '(30.0 12.0 0.5) '(60.0 18.0 0.0)))
       (pts (lambda (m) (map cdr (entries (entry m 'sketch) 'point))))
       (y (lambda (m id) (caddr (assv id (pts m)))))
       (near (lambda (m x0 y0) (car (sort (map car (pts m))
                                          (lambda (a b) (let ((d (lambda (i) (let ((q (cdr (assv i (pts m)))))
                                                                               (+ (abs (- (car q) x0)) (abs (- (cadr q) y0)))))))
                                                          (< (d a) (d b))))))))
       (m (let* ((end (near m 60.0 18.0))
                 (q (cdr (assv end (pts m)))))
            (add-line m (list (car q) (cadr q) 0.1) (list (+ (car q) 20.0) (+ (cadr q) 4.0) 0.0) #t)))
       (spur (car (keep (lambda (l) (and (track-line? l) (> (y m (cadr l)) 12.5))) (drawn-lines m))))
       (graded (car (add-height m 'grade (list (cadr spur) (caddr spur)) 3.0)))
       (hs (track-heights graded))
       (main (keep (lambda (p) (and (< (abs (- (y graded (car p)) 12.0)) 0.01) (assv (car p) hs)))
                   (pts graded))))
  (check "heights: the spur climbs" (> (cdr (assv (caddr spur) hs)) 0.5) #t)
  (check "heights: a spur's grade leaves the main level"
         (< (apply max (map (lambda (p) (abs (cdr (assv (car p) hs)))) main)) 1e-3) #t))

;; A grade set on a piece carries onto both halves when a turnout splits it.
(let* ((m (add-line (new-module "Split grade" 96.0 24.0) '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       (l (car (keep track-line? (drawn-lines m))))
       (a (cadr l)) (b (caddr l))
       (graded (add-height m 'grade (list a b) 1.5))
       (split (add-tangent-arc (car graded) '(30.0 6.0 0.5) '(40.0 8.0 0.0)))
       (grades (keep (lambda (c) (eq? (caddr c) 'grade)) (entries (entry split 'sketch) 'constraint)))
       (p (caddr (car (keep (lambda (l) (eqv? (cadr l) a)) (keep track-line? (drawn-lines split))))))
       (h (lambda (id) (cdr (assv id (track-heights split))))))
  (check "heights: a grade set comes in driving" (cdr graded) #f)
  (check "heights: a split grade goes onto both halves"
         (sort (map (lambda (c) (list (cadddr c) (list-ref c 4) (list-ref c 5))) grades)
               (lambda (x y) (< (car x) (car y))))
         (sort (list (list a p 1.5) (list p b 1.5)) (lambda (x y) (< (car x) (car y)))))
  (check "heights: both halves climb at it"
         (list (/ (round (* 1e4 (- (h p) (h a)))) 1e4) (/ (round (* 1e4 (- (h b) (h p)))) 1e4))
         (list (/ (round (* 1e4 (* 0.015 26.0))) 1e4) (/ (round (* 1e4 (* 0.015 60.0))) 1e4)))
  (check "heights: the halves' grades hold" (height-conflicts split) '()))

;; Track passing over track: no diamond, but the height between them, and a
;; check that there is room under the bridge for a train.
(let* ((m0 (add-line (new-module "Over" 96.0 24.0) '(4.0 6.0 0.0) '(90.0 6.0 0.0) #t))
       (m (add-line m0 '(40.0 1.0 0.0) '(50.0 20.0 0.0) #t))
       (up (lambda (m h)
             (let* ((l (car (keep (lambda (l) (and (track-line? l) (not (memv (cadr l) (map cadr (keep track-line? (drawn-lines m0)))))))
                                  (drawn-lines m))))
                    (m1 (car (add-height m 'height (list (cadr l)) h))))
               (car (add-height m1 'height (list (caddr l)) h)))))
       (high (up m 2.0))
       (low (up m 1.5))
       (issues (lambda (m)
                 (save-document (temp "over.rjm") m)
                 (let ((v (view-value (rpc (make-session) "open" (temp "over.rjm")) "issues")))
                   (map (lambda (i) (cdr (assoc "text" i)))
                        (keep (lambda (i) (equal? (cdr (assoc "where" i)) "Clearance"))
                              (if (vector? v) (vector->list v) v)))))))
  (check "clearance: flat track crossing is a diamond" (track-crossovers m) '())
  (check "clearance: track over track found, rails apart"
         (map (lambda (o) (/ (round (* 100 (cadr o))) 100)) (track-crossovers high)) '(2.0))
  (check "clearance: room enough said nothing" (issues high) '())
  (check "clearance: too little room noted"
         (map (lambda (t) (and (substring-index "1.25 in below the bridge" t) #t)) (issues low)) '(#t))
  (check "clearance: the module's bridge depth used"
         (map (lambda (t) (and (substring-index "1.5 in below the bridge" t) #t)) (issues (set-bridge-depth low 0.0))) '(#t))
  (check "clearance: a shallower bridge can leave room" (issues (set-bridge-depth high 0.2)) '())
  (check "clearance: the module's bridge depth kept" (bridge-depth (set-bridge-depth low 0.1)) 0.1)
  (check "clearance: taken away, the usual depth" (bridge-depth (set-bridge-depth (set-bridge-depth low 0.1) #f))
         default-bridge-depth))

;; A placed part carrying track over track: found as sketch track is, its
;; height along it taken from its ends, and its own bridge depth used.
(let* ((bridge '(object (title "Test" "Bridge" "B1") (scale "N") (kind track)
                  (end (pos 0.0 0.0) (angle 270.0)) (end (pos 10.0 0.0) (angle 90.0))
                  (path "Normal" 1) (geometry (track-line 0.0 0.0 10.0 0.0)) (bridge-depth 0.6)))
       (plain (keep (lambda (e) (not (and (pair? e) (eq? (car e) 'bridge-depth)))) bridge))
       (m0 (add-line (new-module "Over" 96.0 24.0) '(4.0 12.0 0.0) '(90.0 12.0 0.0) #t))
       (place (lambda (obj) (place-object m0 obj 40.0 17.0 60.0)))
       (ends (lambda (m) (let ((o (car (entries (entry m 'sketch) 'object))))
                           (let ((ps (args o 'points))) (list (list-ref ps 2) (list-ref ps 4))))))
       (raise (lambda (m h0 h1)
                (let ((e (ends m)))
                  (car (add-height (car (add-height m 'height (list (car e)) h0)) 'height (list (cadr e)) h1)))))
       (clearance (lambda (m)
                    (save-document (temp "bridge.rjm") m)
                    (let ((v (view-value (rpc (make-session) "open" (temp "bridge.rjm")) "issues")))
                      (map (lambda (i) (cdr (assoc "text" i)))
                           (keep (lambda (i) (equal? (cdr (assoc "where" i)) "Clearance"))
                                 (if (vector? v) (vector->list v) v))))))
       (round2 (lambda (v) (/ (round (* 100 v)) 100))))
  (check "bridge part: crossing sketch track found"
         (map (lambda (j) (list (car j) (round2 (caddr j)))) (track-junctions (place bridge)))
         '((crossing 60.0)))
  (check "bridge part: level with it, no crossover" (track-crossovers (place bridge)) '())
  (check "bridge part: raised, on top"
         (map (lambda (o) (list (round2 (cadr o)) (let ((p (list-ref o 5))) (list (cadr p) (caddr p))))) (track-crossovers (raise (place bridge) 2.4 2.4)))
         '((2.4 (object 1))))
  (check "bridge part: its height evenly along it"
         (map (lambda (o) (round2 (cadr o))) (track-crossovers (raise (place bridge) 0.0 4.0)))
         (list (round2 (* 4.0 (/ (sqrt (+ (* 2.88675 2.88675) 25.0)) 10.0)))))
  (check "bridge part: room enough said nothing" (clearance (raise (place bridge) 2.4 2.4)) '())
  (check "bridge part: its own depth used"
         (map (lambda (t) (and (substring-index "0.6 in deep, as its part says" t) #t))
              (clearance (raise (place bridge) 2.2 2.2)))
         '(#t))
  (check "bridge part: without one, the module's"
         (map (lambda (t) (and (substring-index "1.65 in below the bridge" t)
                               (not (substring-index "its part" t)) #t))
              (clearance (raise (place plain) 1.9 1.9)))
         '(#t)))

;; A placed part's drawn lines keep their widths in the editor's view.
(let* ((girders '(object (title "Test" "Girders" "G1") (scale "N") (kind track)
                   (end (pos 0.0 0.0) (angle 270.0)) (end (pos 8.0 0.0) (angle 90.0))
                   (path "Normal" 1)
                   (geometry (track-line 0.0 0.0 8.0 0.0)
                             (line 1.0 0.62 7.0 0.62 (colour "#505060") (width 0.12))
                             (line 1.0 0.62 1.0 -0.62 (colour "#505060")))))
       (m (place-object (new-module "Widths" 48.0 24.0) girders 20.0 12.0 90.0)))
  (save-document (temp "widths.rjm") m)
  (let ((polys (view-value (rpc (make-session) "open" (temp "widths.rjm")) "polys")))
    (check "library shapes: widths sent"
           (map (lambda (p) (cdr (assoc "w" p)))
                (keep (lambda (p) (equal? (cdr (assoc "k" p)) "d"))
                      (if (vector? polys) (vector->list polys) polys)))
           '(0.12 0)))
  ;; A layout shows them too, though the part carries track.
  (let ((s (make-session)))
    (rpc s "new-layout" "Bridged")
    (check "library shapes: a placed part's drawings shown in a layout"
           (map (lambda (x) (list (cdr (assoc "col" x)) (cdr (assoc "w" x))))
                (cdr (assoc "structures" (car (view-value (rpc s "layout-add" (vector (temp "widths.rjm"))) "modules")))))
           '(("#505060" 0.12) ("#505060" 0)))))

;; A part's bridge depth, set in the part editor, goes with it when placed.
(let ((s (make-session)))
  (rpc s "new-part" "Girder" "N")
  (rpc s "add-line" (point* 0.0 0.0) (point* 5.0 0.0) #t)
  (check "part bridge depth: none to start" (view-value (rpc s "view") "bridgeDepth") 'null)
  (check "part bridge depth: set" (view-value (rpc s "set-part-bridge-depth" 0.5) "bridgeDepth") 0.5)
  (check "part bridge depth: in the object it saves as"
         (value (part-object (session-doc s)) 'bridge-depth #f) 0.5)
  (check "part bridge depth: and back from it"
         (value (object->part (part-object (session-doc s)) #f "N") 'bridge-depth #f) 0.5)
  (check "part bridge depth: taken away" (view-value (rpc s "set-part-bridge-depth" 'null) "bridgeDepth") 'null))

;;; --- nothing lost: files, failed commands, and copies ----------------------

(define (near-point p) (point* (car p) (cadr p) 0.5))
(define (box! s kind . pts)
  (for-each (lambda (a b) (rpc s "add-line" (near-point a) (near-point b) kind))
            pts (append (cdr pts) (list (car pts)))))
(define (boxed name)
  (let ((s (make-session)))
    (rpc s "new" name)
    (box! s "edge" '(0.0 0.0) '(24.0 0.0) '(24.0 12.0) '(0.0 12.0))
    s))
(define (file-text path) (call-with-input-file path (lambda (p) (read-string #f p)) #:binary))
(define (put-text path text) (call-with-output-file path (lambda (p) (write-string text #f p)) #:binary))
(define (as-items v) (if (vector? v) (vector->list v) v))
(define (doc-id s) (module-id (session-doc s)))

;; A write that fails says so, and leaves the file there as it was.
(let ((p (temp "kept.txt")))
  (write-text-file p "good")
  (check "write-text-file writes" (file-text p) "good")
  (check "write-text-file leaves nothing beside it" (file-exists? (string-append p ".tmp")) #f)
  (when (and (not (eq? (software-type) 'windows)) (file-exists? "/dev/full"))
    (create-symbolic-link "/dev/full" (temp "full"))
    (check-error "a full disk is told" "could not be written"
                 (lambda () (parameterize ((spare-name (lambda (path ending) (temp "full")))) (write-text-file p "bad"))))
    (check "and the file is as it was" (file-text p) "good"))
  (unless (eq? (software-type) 'windows)
    (let ((link (temp "link.txt")))
      (create-symbolic-link p link)
      (write-text-file link "through")
      (check "a link is written through" (list (symbolic-link? link) (file-text p)) '(#t "through")))
    (set-file-permissions! p #o600)
    (write-text-file p "again")
    (check "a file keeps its permissions" (bitwise-and (file-permissions p) #o777) #o600))
  (check-error "a folder that is not there" "could not be written"
               (lambda () (write-text-file (temp "no-such/x.txt") "x"))))

;; A person's own files beside the one saved are not touched, and one marked
;; read-only is not replaced. Root may write anything, so is not asked.
(let ((p (temp "own.rjm")) (others (lambda (p) (map (lambda (e) (file-text (string-append p e))) '(".tmp" ".old")))))
  (write-text-file p "one")
  (put-text (string-append p ".tmp") "my tmp")
  (put-text (string-append p ".old") "my old")
  (write-text-file p "two")
  (check "saved beside the person's own" (cons (file-text p) (others p)) '("two" "my tmp" "my old"))
  (put-text (temp "own-new") "three")
  (move-aside (temp "own-new") p)
  (check "as Windows does it too" (cons (file-text p) (others p)) '("three" "my tmp" "my old"))
  (check "and nothing more is left" (length (keep (lambda (f) (substring-index "own" f)) (directory temp-dir))) 3)
  (check "one that cannot take its place" (handle-exceptions e 'failed (move-aside (temp "own-none") p)) 'failed)
  (check "puts the old one back" (cons (file-text p) (others p)) '("three" "my tmp" "my old"))
  (set-file-permissions! p #o444)
  (unless (file-writable? p)
    (check-error "a read-only file is refused" "is read-only" (lambda () (write-text-file p "four")))
    (check "and is as it was" (cons (file-text p) (others p)) '("three" "my tmp" "my old"))
    (check "with nothing left beside it" (length (keep (lambda (f) (substring-index "own" f)) (directory temp-dir))) 3))
  (set-file-permissions! p #o644)
  (unless (eq? (software-type) 'windows)
    (set-file-permissions! p #o000)
    (unless (file-readable? p)
      (check-error "one that will not open says so" "could not be opened" (lambda () (read-sexp-file p))))
    (set-file-permissions! p #o644)))

;; Save As that fails leaves Save going where it did.
(unless (eq? (software-type) 'windows)
  (let ((s (boxed "Placed")) (p (temp "placed.rjm")) (q (temp "elsewhere.rjm")))
    (rpc s "save-as" p)
    (rpc s "set-text" "owner" "Pat")
    (create-symbolic-link "/dev/full" (temp "full"))
    (check "a failed Save As"
           (reply-ok? (parameterize ((spare-name (lambda (path ending) (temp "full")))) (rpc s "save-as" q))) #f)
    (check "keeps the file's place" (view-value (rpc s "view") "path") p)
    (let ((id (doc-id s)))
      (check "and still saves there" (reply-ok? (rpc s "save")) #t)
      (check "as the module it was" (module-id (load-document p)) id))))

;; What JSON cannot hold.
(check "json: infinity and NaN" (json-write (vector +inf.0 -inf.0 +nan.0)) "[null,null,null]")
(check "json: a huge number" (string->number (json-write 1e305)) 1e305)
(let ((bad (string-append "caf" (string (integer->char #xe9)) ".rjm")))
  (check "json: bytes that are not UTF-8"
         (json-write bad)
         (string-append "\"caf" (list->string (map integer->char '(#xef #xbf #xbd))) ".rjm\"")))
(check "json: accents kept" (json-write "café") "\"café\"")

;; A file that opens but cannot be shown leaves what was open open.
(let ((s (boxed "Mine")) (p (temp "broken.rjm")))
  (rpc s "save-as" (temp "mine.rjm"))
  (put-text p (string-append "(module (format-version 1) (id \"x\") (name \"Broken\") (revision 1) (units inch)"
                             " (standard free-mon) (sketch (point 1 a b)) (section (name \"main\")))"))
  (check "a broken sketch is refused" (reply-ok? (rpc s "open" p)) #f)
  (check "and what was open still is" (view-value (rpc s "view") "name") "Mine")
  (check "where it was" (view-value (rpc s "view") "path") (temp "mine.rjm")))

;; A module with nothing drawn, in a layout.
(let ((s (make-session)) (p (temp "blank-sheet.rjm")) (l (temp "blanks.rjl")))
  (rpc s "new" "Blank")
  (rpc s "save-as" p)
  (rpc s "new-layout" "Blanks")
  (check "a blank module joins a layout" (reply-ok? (rpc s "layout-add" (vector p p))) #t)
  (check "which saves" (reply-ok? (rpc s "save-as" l)) #t)
  (check "opens" (reply-ok? (rpc (make-session) "open" l)) #t)
  (check "and says why it cannot print" (reply-error (rpc s "print-pdf" (temp "blanks.pdf")))
         "there is nothing to print yet"))

;; Two parts of one title in different groups are different parts.
(let ((p (temp "twins.rjp")) (s (make-session)))
  (define (make! group len)
    (rpc s "new-part" "Twin" "N")
    (rpc s "set-part-text" "group" group)
    (rpc s "add-line" (point* 0.0 0.0) (point* len 0.0) #t)
    (rpc s "save-as" p))
  (define (groups)
    (map (lambda (x) (cdr (assoc "group" x))) (cdr (assoc "parts" (rpc s "parts-in" p)))))
  (make! "One" 5.0)
  (check "a part's twin in another group saves unasked" (reply-ok? (make! "Two" 7.0)) #t)
  (check "beside it" (groups) '("One" "Two"))
  (rpc s "open" p 1)
  (rpc s "set-part-text" "number" "9")
  (check "the second changed" (reply-ok? (rpc s "save")) #t)
  (check "leaves the first" (groups) '("One" "Two"))
  (rpc s "set-part-text" "number" "10")
  (rpc s "save")
  (check "and again" (groups) '("One" "Two"))
  (check "asked about in its own group" (reply-error (make! "One" 3.0)) "exists: Twin in twins.rjp")
  (put-text p "(parts (format-version 9) (object (title \"x\")))")
  (check "a newer parts file is not overwritten" (reply-ok? (rpc s "save-as" p #t)) #f))

;; Save As makes a copy a module of its own; undo goes back within the copy.
(let ((s (boxed "First")) (a (temp "first.rjm")) (b (temp "second.rjm")))
  (let ((id0 (doc-id s)))
    (rpc s "save-as" a)
    (check "the first save keeps the id" (list (doc-id s) (module-revision (session-doc s))) (list id0 1))
    (rpc s "set-text" "owner" "Pat")
    (rpc s "save")
    (check "a save raises the revision" (module-revision (session-doc s)) 2)
    (rpc s "undo")
    (rpc s "set-text" "owner" "Sam")
    (rpc s "save")
    (check "and after undo, past the last saved" (module-revision (session-doc s)) 3)
    (rpc s "save-as" b)
    (let ((id1 (doc-id s)))
      (check "a copy has its own id" (equal? id0 id1) #f)
      (check "from revision 1" (module-revision (session-doc s)) 1)
      (rpc s "undo")
      (check "undo stays in the copy" (doc-id s) id1)
      (rpc s "save")
      (check "and saves as it" (list (module-id (load-document b)) (module-revision (load-document b))) (list id1 2))
      (check "the first is as it was" (list (module-id (load-document a)) (module-revision (load-document a))) (list id0 3))
      (rpc s "save-as" b)
      (check "saved over itself it is the same" (doc-id s) id1)
      (delete-file b)
      (rpc s "save-as" (temp "third.rjm"))
      (check "its file gone, it has only moved" (doc-id s) id1))))

;; Two files sharing an id and revision, from a copy made outside Railjoiner.
(let* ((s (boxed "Same")) (a (temp "same.rjm")) (b (temp "other.rjm")))
  (rpc s "save-as" a)
  (save-document b (set-entry (load-document a) 'name "Other"))
  (rpc s "new-layout" "Two")
  (check "the first is taken as it is" (as-items (cdr (assoc "alike" (rpc s "layout-add" (vector a))))) '())
  (check "the other is told of" (as-items (cdr (assoc "alike" (rpc s "layout-add" (vector b))))) '("Other"))
  (rpc s "layout-add" (vector a b))
  (let ((d (session-doc s)))
    (check "each place has its own module"
           (map (lambda (p) (module-name (placed-module d p))) (layout-places d))
           '("Same" "Other" "Same" "Other"))
    (check "each is held once" (length (layout-modules d)) 2)))

;; A line and an arc joining the same corners: each section has its own side.
(let* ((s (boxed "Bay")) (dxf-kinds (lambda (d name)
                                      (sort (dxf-entities (section-dxf d name) "OUTLINE") string<?)))
       (area (lambda (d name)
               (let ((sec (car (keep (lambda (x) (equal? (value x 'name) name)) (module-sections d)))))
                 (abs (polygon-area (section-polygon (entry d 'sketch) sec)))))))
  (rpc s "add-arc" (near-point (list 24.0 12.0)) (near-point (list 0.0 12.0)) 12.0 18.0 "edge")
  (let ((d (session-doc s)))
    (check "the box keeps its straight side" (dxf-kinds d "main") '("LINE" "LINE" "LINE" "LINE"))
    (check "and its area" (area d "main") 288.0)
    (check "the bay has the arc and the chord" (dxf-kinds d "section-1") '("ARC" "LINE"))
    (check "and an area" (< 95.0 (area d "section-1") 105.0) #t)
    ;; Saved before sides were kept, they are found on opening.
    (let ((old (replace-entries d 'section (lambda (x) (remove-entries x 'sides)))) (p (temp "bay.rjm")))
      (save-document p old)
      (rpc s "open" p)
      (check "an older file's sides are found" (dxf-kinds (session-doc s) "main") '("LINE" "LINE" "LINE" "LINE"))
      (check "without its being changed" (view-value (rpc s "view") "dirty") #f))
    ;; Two arcs drawn the same way between the same corners: a crescent.
    (let ((c (make-session)))
      (rpc c "new" "Crescent")
      (for-each (lambda (y) (rpc c "add-arc" (near-point (list 24.0 0.0)) (near-point (list 0.0 0.0)) 12.0 y "edge"))
                '(6.0 10.0))
      (let ((d (session-doc c)))
        (check "a crescent has both its arcs" (dxf-kinds d "main") '("ARC" "ARC"))
        (check "and the area between them" (< 65.0 (area d "main") 85.0) #t)))
    (check "an ordinary section lists no sides"
           (entry (car (module-sections (session-doc (boxed "Plain")))) 'sides) #f)))

;; As many pieces of track as stopped the program for good: list joining by
;; apply never ended past some 34,000 pairs.
(check "joining a long list" (length (mapcat (lambda (i) (if (even? i) (list i) '())) (let loop ((i 50000) (l '())) (if (= i 0) l (loop (- i 1) (cons i l)))))) 25000)

;;; --- faster ways give the same answers -------------------------------------

;; Short decimals are read by one division of exact floats: as the ratio says.
(let loop ((i 0) (bad '()))
  (if (< i 3000)
      (let* ((mant (pseudo-random-integer (expt 10 (+ 1 (modulo i 15))))) (places (modulo i 17))
             (digits (let ((d (number->string mant))) (string-append (make-string (max 0 (- (+ places 1) (string-length d))) #\0) d)))
             (cut (- (string-length digits) places))
             (text (string-append (substring digits 0 cut) "." (substring digits cut (string-length digits)) (if (= places 0) "0" ""))))
        (loop (+ i 1)
              (if (= (decimal->number text) (exact->inexact (/ mant (expt 10 places)))) bad (cons text bad))))
      (check "short decimals are read exactly" bad '())))

;; Analyses are kept, but never given for another sketch.
(let* ((pts '((1 0.0 0.0) (2 10.0 0.0))) (level '((constraint 1 horizontal 1 2)))
       (dof (lambda (pts cs) (cdr (assq 'dof (sketch-analyze pts cs))))))
  (check "analysis follows the constraints"
         (list (dof pts '()) (dof pts level) (dof pts '()) (dof (cons '(3 5.0 5.0) pts) level) (dof pts level))
         '(4 3 4 5 3)))

(define (iota n first)
  (let loop ((i (- n 1)) (out '())) (if (< i 0) out (loop (- i 1) (cons (+ first i) out)))))

;; What a constraint is tied to, through others, in the order given.
(check "a constraint's group"
       (sketch-group '(constraint 9 horizontal 5 6)
                     '((1 0.0 0.0) (2 1.0 0.0) (3 2.0 0.0) (4 3.0 0.0) (5 4.0 0.0) (6 5.0 0.0) (7 6.0 0.0))
                     '((constraint 1 vertical 1 2) (constraint 2 length 3 4 1.0) (constraint 3 horizontal 4 5) (constraint 4 made-up 7)))
       '(((3 2.0 0.0) (4 3.0 0.0) (5 4.0 0.0) (6 5.0 0.0)) (constraint 2 length 3 4 1.0) (constraint 3 horizontal 4 5)))

;; Track made editable stays where it was imported: held in line where it is
;; nearly so, but not where that would move it.
(let ((adopted (lambda (off)
                 (let* ((m (new-module "Bent" 48.0 12.0))
                        (item (lambda (id x0 y0 x1 y1)
                                `(straight (id ,id) (scale N) (end (pos ,x0 ,y0) (angle 270.0)) (end (pos ,x1 ,y1) (angle 90.0)))))
                        (m1 (replace-entries m 'section
                              (lambda (s) (append s (list (item 901 2.0 6.0 22.0 6.0) (item 902 22.0 6.0 42.0 (+ 6.0 off))))))))
                   (adopt-track m1))))
      (last-y (lambda (m) (caddr (last-of (map cdr (entries (entry m 'sketch) 'point))))))
      (holds (lambda (m) (length (keep (lambda (c) (eq? (caddr c) 'parallel)) (entries (entry m 'sketch) 'constraint))))))
  (check "nearly straight track is held straight" (holds (adopted 0.02)) (+ 1 (holds (new-module "Bent" 48.0 12.0))))
  (let ((m (adopted 0.5)))
    (check "track that would have to move is not" (holds m) (holds (new-module "Bent" 48.0 12.0)))
    (check "and stays" (last-y m) 6.5)))

;; Rows taken out of order, some saying the same thing twice, still solve.
(let* ((n 30)
       (pts (map (lambda (i) (list i (* 10.0 i) (if (even? i) 0.3 -0.2))) (iota n 1)))
       (cs (append (map (lambda (i) (list 'constraint i 'horizontal i (+ i 1))) (iota (- n 1) 1))
                   (list '(constraint 90 horizontal 1 30) '(constraint 91 fixed 7 70.0 2.0))
                   (map (lambda (i) (list 'constraint (+ i 100) 'length i (+ i 1) 9.0)) (iota (- n 1) 1))))
       (r (sketch-solve pts cs)))
  (check "a long chain solves" (< (cdr r) 1e-9) #t)
  (check "every point level with the fixed one" (keep (lambda (p) (> (abs (- (caddr p) 2.0)) 1e-6)) (car r)) '())
  (check "and spaced from it" (< (abs (- (cadr (assv 30 (car r))) (+ 70.0 (* 9.0 23)))) 1e-6) #t))

;;; --- editing the sketch: found in review -------------------------------------

(define (dedupe-values l) (cond ((null? l) '()) ((member (car l) (cdr l)) (dedupe-values (cdr l))) (else (cons (car l) (dedupe-values (cdr l))))))
(define (box! s kind . pts)
  (for-each (lambda (a b) (rpc s "add-line" (near-point a) (near-point b) kind))
            pts (append (cdr pts) (list (car pts)))))
(define (near-point p) (point* (car p) (cadr p) 0.5))
(define (boxed name)
  (let ((s (make-session)))
    (rpc s "new" name)
    (box! s "edge" '(0.0 0.0) '(48.0 0.0) '(48.0 24.0) '(0.0 24.0))
    s))
(define (at-point s x y)
  (let ((f (keep (lambda (p) (< (+ (abs (- (cadr p) x)) (abs (- (caddr p) y))) 0.02))
                 (map cdr (entries (entry (session-doc s) 'sketch) 'point)))))
    (and (pair? f) (car (car f)))))
(define (sk s tag) (entries (entry (session-doc s) 'sketch) tag))
(define (line-at s ax ay bx by)
  (let* ((a (at-point s ax ay)) (b (at-point s bx by))
         (f (keep (lambda (l) (or (equal? (list (caddr l) (cadddr l)) (list a b)) (equal? (list (caddr l) (cadddr l)) (list b a))))
                  (sk s 'line))))
    (and (pair? f) (cadr (car f)))))
(define (object-point-ids* m) (mapcat (lambda (o) (args o 'points)) (entries (entry m 'sketch) 'object)))
(define (thing tag id) (list (cons "kind" tag) (cons "key" id) (cons "tag" tag) (cons "id" id)))

;; A second track at an endplate slides the first; what is drawn on from it follows.
(let ((s (boxed "Two")))
  (rpc s "add-endplate-on-edge" "main" 3)
  (let* ((e (car (entries (session-doc s) 'endplate))) (inner (keep (lambda (l) (memq 'track l)) (sk s 'line))))
    (let* ((l (car inner)) (pts (map (lambda (i) (assv i (map cdr (sk s 'point)))) (list (caddr l) (cadddr l))))
           (tip (car (sort pts (lambda (a b) (> (cadr a) (cadr b)))))))
      (rpc s "add-line" (point* (cadr tip) (caddr tip) 0.2) (point* 40.0 (caddr tip) 0.2) #t)
      (rpc s "add-endplate-on-edge" "main" 3)
      (check "a second track at an endplate" (length (args (car (entries (session-doc s) 'endplate)) 'point)) 2)
      (check "leaves the first held in line" (< (sketch-residual (map cdr (sk s 'point)) (sk s 'constraint)) 1e-6) #t))))

;; Corners of a section whose edges no longer close can still go.
(let ((s (boxed "Open")))
  (rpc s "delete-many" (vector (thing "line" (line-at s 0.0 0.0 48.0 0.0))))
  (check "a corner of an open section goes"
         (reply-ok? (rpc s "delete-many" (vector (thing "corner" (at-point s 48.0 24.0))))) #t)
  (check "and is gone" (at-point s 48.0 24.0) #f))

;; Edges deleted together all go.
(let ((s (boxed "Split")))
  (rpc s "add-line" (near-point '(24.0 0.0)) (near-point '(24.0 24.0)) "edge")
  (let ((half (line-at s 0.0 0.0 24.0 0.0)) (divider (line-at s 24.0 0.0 24.0 24.0)))
    (check "a divider and half an edge" (reply-ok? (rpc s "delete-many" (vector (thing "line" divider) (thing "line" half)))) #t)
    (check "both go" (list (line-at s 0.0 0.0 24.0 0.0) (line-at s 24.0 0.0 24.0 24.0) (line-at s 0.0 0.0 48.0 0.0)) '(#f #f #f))
    (check "the other half stays" (and (line-at s 24.0 0.0 48.0 0.0) #t) #t)))

;; Three ends tied in any order.
(let ((s (make-session)))
  (rpc s "new" "Tied")
  (for-each (lambda (y) (rpc s "add-line" (point* 0.0 y) (point* 20.0 (* 2.0 y)) #t)) '(3.0 6.0 9.0))
  (let ((ids (list (at-point s 0.0 9.0) (at-point s 0.0 3.0) (at-point s 0.0 6.0))))
    (check "three points tied, the last first" (reply-ok? (rpc s "tie-points" (list->vector ids))) #t)
    (check "are one" (length (dedupe-values (map caddr (sk s 'line)))) 1))
  (let ((l (car (sk s 'line))))
    (check "a line's two ends are not tied" (reply-error (rpc s "tie-points" (vector (caddr l) (cadddr l))))
           "that would bring the two ends of a line together")))

;; A drawing line bent, and straightened again, keeps its colour and width, and its fill.
(let ((s (make-session)))
  (rpc s "new" "Red")
  (for-each (lambda (a b) (rpc s "add-line" (near-point a) (near-point b) "drawing" "#ff0000" 0.1))
            '((0.0 0.0) (10.0 0.0) (5.0 8.0)) '((10.0 0.0) (5.0 8.0) (0.0 0.0)))
  (rpc s "make-arc" (at-point s 0.0 0.0) (at-point s 10.0 0.0))
  (check "bent, it keeps its colour and width" (cdr (cddddr (cdr (car (sk s 'arc))))) '((colour "#ff0000") (width 0.1)))
  (rpc s "straighten-arc" (cadr (car (sk s 'arc))))
  (check "and straightened" (map (lambda (l) (cdr (cddddr l))) (sk s 'line))
         '(((colour "#ff0000") (width 0.1)) ((colour "#ff0000") (width 0.1)) ((colour "#ff0000") (width 0.1)))))

;; The boundary of a space stays one when split, and joined again.
(let* ((s (make-session)) (marks (lambda (l) (cddddr l))))
  (rpc s "new-venue" "Hall" 480.0 240.0)
  (let ((bottom (car (keep (lambda (l) (let ((ys (map (lambda (i) (caddr (assv i (map cdr (sk s 'point))))) (list (caddr l) (cadddr l)))))
                                         (< (+ (abs (car ys)) (abs (cadr ys))) 0.01)))
                           (sk s 'line)))))
    (rpc s "set-boundary" (vector (thing "line" (cadr bottom))) #t)
    (rpc s "add-line" (point* 240.0 0.0 0.5) (point* 240.0 240.0 0.5) "edge")
    (check "a boundary split is two" (length (keep (lambda (l) (memq 'boundary l)) (sk s 'line))) 2)
    (rpc s "delete-many" (vector (thing "line" (line-at s 240.0 0.0 240.0 240.0))))
    (check "and one again" (length (keep (lambda (l) (memq 'boundary l)) (sk s 'line))) 1)))

;; Constraints go with the line they are about, and grades with their track.
(let ((s (make-session)))
  (rpc s "new" "About")
  (rpc s "add-line" (point* 0.0 0.0) (point* 20.0 0.0) #t)
  (rpc s "add-line" (point* 20.0 0.0 0.2) (point* 40.0 0.0) #t)
  (rpc s "add-line" (point* 40.0 0.0 0.2) (point* 60.0 0.0) #t)
  (rpc s "add-constraint" "grade" (vector (at-point s 20.0 0.0) (at-point s 40.0 0.0)) 1.0)
  (check "a grade set" (length (keep (lambda (c) (eq? (caddr c) 'grade)) (sk s 'constraint))) 1)
  (rpc s "delete-many" (vector (thing "line" (line-at s 20.0 0.0 40.0 0.0))))
  (check "goes with its track" (length (keep (lambda (c) (eq? (caddr c) 'grade)) (sk s 'constraint))) 0))

;; A distance keeps its side when a size is typed.
(let ((s (make-session)))
  (rpc s "new" "Side")
  (rpc s "add-line" (point* 0.0 0.0) (point* 20.0 0.0))
  (rpc s "add-line" (point* 10.0 -5.0) (point* 14.0 -9.0))
  (rpc s "add-constraint" "distance" (vector (at-point s 10.0 -5.0) (at-point s 0.0 0.0) (at-point s 20.0 0.0)))
  (let ((c (car (keep (lambda (c) (eq? (caddr c) 'distance)) (sk s 'constraint)))))
    (check "a size typed" (reply-ok? (rpc s "set-dimension" (cadr c) 6.0)) #t)
    (let* ((now (map cdr (sk s 'point))) (c (car (keep (lambda (c) (eq? (caddr c) 'distance)) (sk s 'constraint)))))
      (check "keeps its side" (list-ref c 6) -6.0))))

;; A constraint of a kind not known is kept and passed over.
(let* ((s (boxed "Later")) (p (temp "later.rjm")))
  (rpc s "add-constraint" "length" (vector (at-point s 0.0 0.0) (at-point s 48.0 0.0)))
  (rpc s "set-driven" (cadr (car (sk s 'constraint))) #t)
  (let ((d (session-doc s)))
    (save-document p (map (lambda (x) (if (and (pair? x) (eq? (car x) 'sketch)) (append x '((constraint 99 curly 1 2 "x"))) x)) d))
    (rpc s "open" p)
    (check "an edit beside it" (reply-ok? (rpc s "add-line" (point* 5.0 5.0) (point* 9.0 9.0))) #t)
    (check "keeps it" (and (member '(constraint 99 curly 1 2 "x") (sk s 'constraint)) #t) #t)))

;; An edge drawn over part of another, either way round, gives no corner twice.
(for-each
 (lambda (from to)
   (let ((s (boxed "Over")))
     (rpc s "add-line" (point* from 0.0 0.2) (point* to 0.0 0.2) "edge")
     (let ((ring (args (car (module-sections (session-doc s))) 'corners)))
       (check "an edge over another" (length ring) (length (dedupe-values ring))))))
 '(36.0 12.0) '(12.0 36.0))

;; An endplate at an open end of sketch track goes with it.
(let ((s (boxed "End")))
  (rpc s "add-line" (point* 10.0 12.0) (point* 30.0 12.0) #t)
  (let ((t (car (keep (lambda (x) (and (pair? x) (eq? (car x) 'straight))) (cdr (car (module-sections (session-doc s))))))))
    (check "an endplate at the end" (reply-ok? (rpc s "add-endplate" (value t 'id) 1)) #t)
    (rpc s "move-point" (at-point s 30.0 12.0) 30.0 8.0 0.0)
    (check "follows it" (args (car (entries (session-doc s) 'endplate)) 'pos) '(30.0 8.0))))

;; Making a turnout's track editable keeps its drawings.
(let* ((m (new-module "Drawn" 48.0 24.0))
       (m1 (replace-entries m 'section
             (lambda (x) (append x (list '(turnout (id 900) (scale N) (title "a") (origin 5.0 12.0) (angle 0.0)
                                            (end (pos 5.0 12.0) (angle 270.0)) (end (pos 11.0 12.0) (angle 90.0))
                                            (geometry (track-line 0.0 0.0 6.0 0.0) (line 0.0 1.0 6.0 1.0))))))))
       (m2 (adopt-track m1))
       (d (mapcat (lambda (x) (entries x 'drawing)) (module-sections m2))))
  (check "a turnout's drawings are kept" (map (lambda (x) (args x 'geometry)) d) '(((line 0.0 1.0 6.0 1.0))))
  (check "and its track is the sketch's" (length (keep (lambda (l) (memq 'track l)) (entries (entry m2 'sketch) 'line))) 1))

;; Track dropped on a placed part's end is joined to it, whichever came first,
;; and what holds a point there is said rather than refused with "no point".
(let* ((part '(object (title "Piece") (scale "N") (end (pos 0.0 0.0) (angle 270.0)) (end (pos 6.0 0.0) (angle 90.0))
                      (path "Normal" 1) (geometry (track-line 0.0 0.0 6.0 0.0))))
       (tried
        (lambda (part-first?)
          (let* ((m (new-module "Joined" 48.0 24.0))
                 (put (lambda (m) (place-object m part 10.0 12.0 0.0)))
                 (lay (lambda (m) (add-line m '(20.0 12.5 0.0) '(30.0 12.0 0.0) #t)))
                 (m1 (if part-first? (lay (put m)) (put (lay m))))
                 (pts (map cdr (entries (entry m1 'sketch) 'point)))
                 (near (lambda (x y) (car (car (keep (lambda (p) (< (+ (abs (- (cadr p) x)) (abs (- (caddr p) y))) 0.01)) pts)))))
                 (m2 (car (move-point-snapped m1 (near 20.0 12.5) 16.02 12.0 0.5)))
                 (items (mapcat (lambda (s) (keep (lambda (x) (and (pair? x) (memq (car x) '(straight turnout)))) (cdr s)))
                                (module-sections m2)))
                 (links (mapcat (lambda (x) (mapcat (lambda (e) (if (entry e 'to) '(1) '())) (entries x 'end))) items))
                 (shared (keep (lambda (id) (memv id (object-point-ids* m2))) (mapcat (lambda (l) (list (caddr l) (cadddr l))) (keep (lambda (l) (memq 'track l)) (entries (entry m2 'sketch) 'line))))))
            (list (length links) (length shared) m2)))))
  (for-each
   (lambda (first?)
     (let ((r (tried first?)))
       (check "track dropped on a part's end" (list (car r) (cadr r)) '(2 1))
       (let* ((m (caddr r)) (o (car (entries (entry m 'sketch) 'object)))
              (l (car (keep (lambda (l) (memq 'track l)) (entries (entry m 'sketch) 'line))))
              (p (car (keep (lambda (i) (memv i (args o 'points))) (list (caddr l) (cadddr l)))))
              (m3 (delete-many m (list (list 'line (cadr l)) (list 'point p)))))
         (check "the track and that point deleted" (length (keep (lambda (l) (memq 'track l)) (entries (entry m3 'sketch) 'line))) 0)
         (check-error "the point alone is the part's" "belongs to placed part" (lambda () (delete-many m3 (list (list 'point p))))))))
   '(#t #f)))

;;; --- layouts, checks and venues: found in review ------------------------------

;; To a tenth, for comparing measured figures.
(define (tenths l) (map (lambda (x) (/ (round (* 10.0 (abs x))) 10.0)) l))
(define (box-module name w h)
  (let ((m (new-module name w h))) m))
(define (placed-all . specs)                    ; (module x y angle) ...
  (foldl (lambda (s sp)
           (let ((r (add-placed s (car sp) (list (cadr sp) (caddr sp)))))
             (if (= (cadddr sp) 0.0) (car r) (rotate-places (car r) (list (cdr r)) (cadddr sp) (list (cadr sp) (caddr sp))))))
         (make-layout "Checked") specs))
(define (told s) (map (lambda (c) (list (car c) (cadr c) (caddr c))) (layout-checks s)))
(define (telling s text) (keep (lambda (c) (substring-index text (caddr c))) (layout-checks s)))
(define (hall name lines . more)                ; a venue of edges, areas found
  (let ((s (make-session)))
    (rpc s "new-venue" name 480.0 240.0)
    (for-each (lambda (l) (apply rpc s "add-line" (append (map (lambda (p) (apply point* p)) l) '("edge")))) lines)
    (session-doc s)))

(let* ((a (box-module "A" 48.0 24.0)) (b (box-module "B" 48.0 24.0))
       (over (lambda (x y) (length (telling (placed-all (list a 0.0 0.0 0.0) (list b x y 0.0)) "Overlaps")))))
  (check "modules on top of each other" (over 0.0 0.0) 1)
  (check "one slid along the other" (map (lambda (x) (over x 0.0)) '(10.0 24.0 40.0 47.0)) '(1 1 1 1))
  (check "side by side they do not overlap" (list (over 48.0 0.0) (over 0.0 24.0) (over 20.0 24.0) (over 47.97 0.0)) '(0 0 0 0))
  (check "a layout named for a venue holds none" (length (told (make-layout "Empty"))) 0))

;; Turned and turned back, everything is where it was.
(let* ((ell (let ((s (make-session)))
              (rpc s "new" "Ell")
              (for-each (lambda (a b) (rpc s "add-line" (near-point a) (near-point b) "edge"))
                        '((0.0 0.0) (60.0 0.0) (60.0 20.0) (20.0 20.0) (20.0 60.0) (0.0 60.0))
                        '((60.0 0.0) (60.0 20.0) (20.0 20.0) (20.0 60.0) (0.0 60.0) (0.0 0.0)))
              (session-doc s)))
       (s (placed-all (list ell 0.0 0.0 0.0) (list (box-module "B" 48.0 24.0) 100.0 30.0 0.0)))
       (at (lambda (s) (map (lambda (p) (args p 'pos)) (entries s 'place))))
       (back (lambda (ids) (rotate-places (rotate-places s ids -15.0) ids 15.0))))
  (check "turned and turned back"
         (tenths (map (lambda (ids) (apply max (map (lambda (p q) (+ (abs (- (car p) (car q))) (abs (- (cadr p) (cadr q))))) (at s) (at (back ids)))))
              '(("Ell") ("Ell" "B"))))
         '(0.0 0.0)))

;; A joint already made is not snapped to.
(let* ((ended (lambda (name) (add-endplate-on-edge (add-endplate-on-edge (new-module name 48.0 24.0) "main" 3) "main" 1)))
       (a (ended "A")) (b (add-endplate-on-edge (new-module "B" 72.0 24.0) "main" 3))
       (s (car (add-placed (car (add-placed (car (add-placed (make-layout "L") a '(0.0 0.0))) a '(48.0 0.0))) b '(51.6 40.0)))))
  (check "two joined" (length (entries s 'connect)) 1)
  (let* ((moved (move-places s '("B") 0.0 -40.0)) (r (snap-places moved '("B") 5.0)))
    (check "one dropped by the joint takes no part in it" (cdr r) #f)))

;; Of the joins in reach, the one turning least is made, though another is
;; nearer; among those turning about as little, the nearest.
(let* ((ended (lambda (name . edges) (foldl (lambda (m e) (add-endplate-on-edge m "main" e)) (new-module name 48.0 24.0) edges)))
       (put (lambda (s m x y) (car (add-placed s m (list x y)))))
       (b (ended "B" 3 1))
       (met (lambda (s reach) (let ((r (snap-places s '("B") reach))) (and (cdr r) (car (cadr (cdr r)))))))
       (turned (lambda (s reach) (abs (wrap (value (car (keep (lambda (p) (equal? (value p 'instance) "B"))
                                                              (entries (car (snap-places s '("B") reach)) 'place))) 'angle)))))
       ;; B's west end is 2 in from F's, which faces the same way, and 6 from A's.
       (s (put (put (put (make-layout "L") (ended "A" 1) 0.0 0.0) (ended "F" 3) 54.0 26.0) b 54.0 0.0))
       (s2 (move-places s '("B") 0.0 24.0)))
  (check "nearer is F" (< (dist '(54.0 36.0) '(54.0 38.0)) (dist '(54.0 36.0) '(48.0 12.0))) #t)
  (check "yet it joins A, which needs no turn" (met s2 30.0) "A")
  (check "and is not turned" (turned s2 30.0) 0.0)
  (check "with only F in reach, it turns to it" (met s2 4.0) "F")
  ;; A little askew to one and square to another farther off: the nearer.
  (let ((s3 (put (rotate-places (put (put (make-layout "L") (ended "A" 1) 0.0 0.0) (ended "C" 1) 0.0 40.0)
                                '("A") 5.0 '(48.0 12.0))
                 b 50.0 0.0)))
    (check "turns about alike go by nearness" (met s3 60.0) "A")))

;; A separable module's group is not taken by another of its name.
(let* ((m (load-document (fixture "separable.rjm"))) (r (add-placed (make-layout "L") m)) (name (cdr r))
       (s (remove-places (car r) (list name))) (r2 (add-placed s m)))
  (check "a second is a module of its own" (length (dedupe-values (map place-group (entries (car r2) 'place)))) 2)
  (check "and the piece left out stays listed" (length (left-out-pieces (car r2))) 1))

;; One even aisle is one, however long; two kinds of trouble at walls are two.
(let ((s (placed-all (list (box-module "A" 96.0 24.0) 0.0 0.0 0.0) (list (box-module "B" 96.0 24.0) 0.0 54.0 0.0))))
  (check "one aisle" (tenths (map car (layout-pinches s))) '(30.0))
  (check "told once" (length (telling s "wide, under")) 1)
  (check "a wider gap counting as no way through"
         (parameterize ((narrowest-way 31.0)) (length (telling s "wide, under"))) 0)
  (check "and back" (length (telling s "wide, under")) 1))

(let* ((v (hall "Hall" '()))
       (b (lambda (i) (box-module (sprintf "M~a" i) 24.0 24.0)))
       (at-wall (lambda (n) (layout-set-venue
                             (apply placed-all (map (lambda (i) (list (b i) (* 60.0 i) 230.0 0.0)) (iota n 0)))
                             v)))
       (levels (lambda (s) (map car (telling s "through a wall")))))
  (check "five through a wall" (levels (at-wall 5)) '(issue issue issue issue issue))
  (check "six are still an issue" (levels (at-wall 6)) '(issue)))

;; Walls that close nothing off.
(let* ((v (hall "Parted" '(((240.0 60.0 0.0) (240.0 180.0 0.0)))))
       (across (layout-set-venue (placed-all (list (box-module "A" 48.0 24.0) 216.0 100.0 0.0)) v))
       (beside (layout-set-venue (placed-all (list (box-module "A" 48.0 24.0) 260.0 100.0 0.0)) v))
       (clear (layout-set-venue (placed-all (list (box-module "A" 48.0 24.0) 300.0 100.0 0.0)) v)))
  (check "through a partition" (map car (telling across "through a wall")) '(issue))
  (check "an aisle beside it" (tenths (map car (layout-pinches beside))) '(20.0))
  (check "none well away" (length (layout-pinches clear)) 0))

;; A corridor round three sides of a hall is a room, a pillar an obstruction.
(let ((v (hall "Round" '(((60.0 0.0 0.5) (60.0 180.0 0.5)) ((60.0 180.0 0.5) (420.0 180.0 0.5)) ((420.0 180.0 0.5) (420.0 0.0 0.5))
                         ((200.0 60.0 0.5) (220.0 60.0 0.5)) ((220.0 60.0 0.5) (220.0 80.0 0.5))
                         ((220.0 80.0 0.5) (200.0 80.0 0.5)) ((200.0 80.0 0.5) (200.0 60.0 0.5))))))
  (check "corridor, hall and pillar" (map caddr (venue-areas v)) '(#f #f #t)))

;; An end edge with a corner along it is as long as it looks.
(let* ((s (make-session)))
  (rpc s "new" "Idle" 48.0 24.0)
  (check "a straight edge with a corner in it is one"
         (length (outline-edges '((0.0 0.0) (48.0 0.0) (48.0 9.0) (48.0 24.0) (0.0 24.0) (0.0 12.0)))) 4)
  (check "wherever the outline starts"
         (length (outline-edges '((0.0 12.0) (0.0 0.0) (48.0 0.0) (48.0 24.0) (0.0 24.0)))) 4)
  (check "a curve keeps its shape"
         (length (outline-edges (map (lambda (i) (let ((t (* i 0.1))) (list (* 20.0 (cos t)) (* 20.0 (sin t))))) (iota 63 0)))) 63))

;; Double track out by one track is told the same either way.
(let* ((tracks (lambda (ys) (map (lambda (y) (list 48.0 y)) ys)))
       (pairs (lambda (a b) (length (keep (lambda (p) (< (caddr p) 1.0)) (pair-tracks (tracks a) (tracks b)))))))
  (check "out by one either way" (list (pairs '(0.0 1.125) '(1.125 2.25)) (pairs '(1.125 2.25) '(0.0 1.125))) '(1 1)))

;; Joints between hooked sections, and two between the same sections.
(let* ((ring (lambda (name pts . more) (append (list 'section (list 'name name) (cons 'outline pts)) more)))
       (joint (lambda (a b . line) (list 'joint (list 'sections a b) (cons 'line line) '(separable #t))))
       (base (keep (lambda (x) (not (and (pair? x) (memq (car x) '(section sketch))))) (new-module "Hooked" 10.0 10.0)))
       (hook (append base
                     (list (ring "hook" '((0.0 0.0) (60.0 0.0) (60.0 60.0) (40.0 60.0) (40.0 10.0) (10.0 10.0) (10.0 20.0) (0.0 20.0)))
                           (ring "tail" '((0.0 20.0) (10.0 20.0) (10.0 40.0) (0.0 40.0)))
                           (joint "hook" "tail" '(0.0 20.0) '(10.0 20.0)))))
       (halves (append base
                       (list (ring "west" '((0.0 0.0) (20.0 0.0) (20.0 10.0) (10.0 10.0) (10.0 30.0) (20.0 30.0) (20.0 40.0) (0.0 40.0)))
                             (ring "east" '((40.0 0.0) (40.0 40.0) (20.0 40.0) (20.0 30.0) (30.0 30.0) (30.0 10.0) (20.0 10.0) (20.0 0.0)))
                             (joint "west" "east" '(20.0 0.0) '(20.0 10.0))
                             (joint "west" "east" '(20.0 30.0) '(20.0 40.0))))))
  (check "a joint's endplates face out of their sections"
         (tenths (map (lambda (e) (value e 'angle)) (cdr (car (joint-plates hook))))) '(0.0 180.0))
  (let ((s (car (add-placed (make-layout "L") hook))))
    (check "so its pieces arrive joined" (length (entries s 'connect)) 1))
  (let ((s (car (add-placed (make-layout "L") halves))))
    (check "two joints between the same two are both joined" (length (entries s 'connect)) 2)
    (check "and the layout is sound" (document-errors s) '())))

;; Turned as it is moved, in one step; and a venue is not a module.
(let ((s (make-session)) (p (temp "hall.rjv")) (q (temp "turned.rjm")))
  (save-document q (new-module "Turned" 48.0 24.0))
  (save-document p (hall "Hall" '()))
  (rpc s "new-layout" "L")
  (rpc s "layout-add" (vector q))
  (let ((was (args (car (entries (session-doc s) 'place)) 'pos)))
    (rpc s "layout-move" (vector "Turned") 10.0 0.0 0.0 15.0 (vector 24.0 12.0))
    (check "moved and turned" (value (car (entries (session-doc s) 'place)) 'angle) 15.0)
    (rpc s "undo")
    (check "in one step" (args (car (entries (session-doc s) 'place)) 'pos) was))
  (check "a venue added as a module" (reply-error (rpc s "layout-add" (vector p)))
         "hall.rjv is a venue; Choose venue puts one under the layout"))


;;; --- drawing, labels, files and the library: found in review ------------------

;; A line made a drawing keeps to itself when the next is drawn in a colour.
(let ((s (make-session)) (looks (lambda (s) (map (lambda (l) (cdr (cddddr l))) (sk s 'line)))))
  (rpc s "new" "Looks")
  (rpc s "add-line" (point* 0.0 0.0) (point* 9.0 0.0))
  (rpc s "set-kinds" (vector (thing "line" 1)) "drawing")
  (rpc s "add-line" (point* 0.0 5.0) (point* 9.0 5.0) "drawing" "#ff0000" 0.125)
  (check "a new line's colour is its own" (looks s) '(() ((colour "#ff0000") (width 0.125))))
  (rpc s "add-line" (point* 0.0 9.0) (point* 9.0 9.0))
  (rpc s "set-kinds" (vector (thing "line" 3)) "drawing" "#00ff00" 0.0625)
  (check "made a drawing, it takes the colour given" (caddr (looks s)) '((colour "#00ff00") (width 0.0625)))
  (rpc s "add-label" "Depot" 3.0 3.0 'null "#0000ff")
  (check "a label takes a colour" (value (car (entries (session-doc s) 'label)) 'colour) "#0000ff"))

;; A straight cannot leave a straight partway, whichever is drawn first; along it, it can.
(let ((s (make-session)))
  (rpc s "new" "Lie")
  (rpc s "add-line" (point* 0.0 0.0) (point* 40.0 0.0) #t)
  (check "a straight off a straight" (reply-error (rpc s "add-line" (point* 20.0 0.0 0.5) (point* 30.0 9.0) #t))
         "A straight can't leave a straight partway along; draw a curve or easement for a turnout")
  (check "leaves nothing" (length (sk s 'line)) 1)
  (check "a curve does" (reply-ok? (rpc s "add-tangent-arc" (point* 20.0 0.0 0.5) (point* 30.0 3.0))) #t))

;; What moves in a drag is told: fills and the marks at ends too.
(let ((s (make-session)))
  (rpc s "new" "Moves")
  (rpc s "add-rectangle" 0.0 0.0 20.0 10.0 "drawing")
  (rpc s "fill-at" 10.0 5.0 "#aabbcc")
  (let ((r (rpc s "preview-point" (at-point s 20.0 10.0) 24.0 13.0 0.0)))
    (check "a drag tells of fills" (length (cdr (assoc "fills" r))) 1)
    (check "and ends" (and (assoc "leads" r) (assoc "openEnds" r) #t) #t)))

;; File names: endings in capitals, and dots that end nothing.
(check "endings" (map path-ending '("a/Yard.RJM" "Yard v1.2" "Yard" "x.xtc" "b.c/Yard")) '("rjm" #f #f "xtc" #f))
(check "a name given an ending" (map (lambda (p) (with-ending p "rjm")) '("Yard v1.2" "Yard" "Yard.RJM")) '("Yard v1.2.rjm" "Yard.rjm" "Yard.RJM"))
(let ((s (make-session)) (p (temp "Yard v1.2")))
  (rpc s "new" "Yard")
  (check "saved under a name with a dot" (reply-ok? (rpc s "save-as" p #t)) #t)
  (check "it has its ending" (file-exists? (string-append p ".rjm")) (string-append p ".rjm")))

;; One bad file in the library is named, and the rest are read.
(let ((d (temp "lib-bad")))
  (create-directory d #t)
  (call-with-output-file (make-pathname d "bad.rjp")
    (lambda (o) (write '(parts (format-version 1) (scale "N") (object (title "Me" 6) (end (pos 0.0 0.0) (angle 0.0)))) o)))
  (call-with-output-file (make-pathname d "GOOD.RJP")
    (lambda (o) (write '(parts (format-version 1) (scale "N") (object (title "Fine") (end (pos 0.0 0.0) (angle 0.0)))) o)))
  (create-directory (make-pathname d "folder.xtp") #t)
  (let-values (((objs problems) (library-catalogue (list d) (list d) "N")))
    (check "the good file is read" (map object-title-text objs) '("Fine"))
    (check "the bad are told by name" (map (lambda (p) (car (string-split p ":"))) problems) '("bad.rjp" "folder.xtp"))
    (check "and why" (substring-index "each a string" (car problems)) (substring-index "each a string" (car problems)))))

;;; --- import and export, the review's findings ------------------------------------

(define (made-from . lines)
  (let ((p (temp "made.xtc"))) (write-lines p lines) (import-doc p)))
(define (round-trip d name)
  (let ((p (temp name))) (export-module-xtc d p) (values (import-doc p) (file-bytes p))))
(define (bare-end? text) (pair? (keep (lambda (l) (equal? (string-split l) '("END"))) (string-split text "\n"))))

;; Every kind of record as XTrackCAD 2 wrote it, before version 9: no
;; elevations in the headers. Heights set on ends follow their label's offsets.
(let* ((lines
        '("#XTrkCad Version: 2.1.1" "VERSION 7" "TITLE1 Seven" "ROOMSIZE 48.0 x 24.0" "SCALE N"
          "LAYERS 0 1 0 1 4 0 0 0 0 \"Main\""
          "CURVE 1 0 0 0 0 N 0 10.000000 10.000000 5.000000 0"
          "\tT 2 15.000000 10.000000 180.000000 1 0.000000 0.000000 1.500000"
          "\tE 10.000000 15.000000 270.000000" "\tEND"
          "STRAIGHT 2 0 0 0 0 N 0" "\tT 1 15.000000 10.000000 0.000000 1 0.000000 0.000000 1.500000"
          "\tE 15.000000 2.000000 180.000000" "\tEND"
          "DRAW 3 0 0 0 3.000000 4.000000 90.000000" "\tL 0 0.000000 0.000000 0.000000 2.000000 0.000000" "\tEND"
          "TABLEEDGE 4 0 0 0 0 0.000000 0.000000 48.000000 0.000000"
          "TEXT 5 0 0 0 0 6.000000 7.000000 \"Yard\" 12"
          "END"))
       (d (apply made-from lines)))
  (check "v7: a curve's radius" (map (lambda (c) (value c 'radius)) (items-of 'curve d)) '(5.0))
  (check "v7: a drawing's place and turn"
         (map (lambda (x) (list (args x 'origin) (value x 'angle)))
              (keep (lambda (x) (equal? (value x 'id) 3)) (items-of 'drawing d)))
         '(((3.0 4.0) 90.0)))
  (check "v7: heights set on ends"
         (mapcat (lambda (x) (map (lambda (e) (args e 'elevation)) (keep (lambda (e) (memq 'set (args e 'elevation))) (entries x 'end))))
                 (append (items-of 'curve d) (items-of 'straight d)))
         '((1.5 set) (1.5 set)))
  (let ((p (temp "v7-same.xtc")))
    (export-module-xtc d p)
    (check "v7: all of it back byte for byte" (file-bytes p) (string-append (string-intersperse lines "\n") "\n")))
  (let-values (((back text) (round-trip d "v7.xti")))
    (check "v7 as .xti: no bare END" (bare-end? text) #f)
    (check "v7 as .xti: the curve" (map (lambda (c) (value c 'radius)) (items-of 'curve back)) '(5.0))
    (check "v7 as .xti: the drawing" (length (items-of 'drawing back)) (length (items-of 'drawing d)))))

;; An index an unrecognized record holds is not given to new track.
(let ((d (made-from "VERSION 12 5.3.0" "TITLE1 N" "SCALE N"
                       "NOTE 14 0 0 0 1.000000 1.000000 0 0 \"hello\"" "END$TRACKS")))
  (check "a note's index is taken" (other-ids d) '(14))
  (check "new track goes past it" (> (value (car (items-of 'cornu (add-flex d '(("x" . 2.0) ("y" . 2.0)) '(("x" . 20.0) ("y" . 6.0))))) 'id) 14) #t))

;; Files that are no layout, or cut short, say so plainly.
(check-error "an empty file" "" (lambda () (made-from "")))
(check "in words" (let ((m (handle-exceptions e (if (rj-error? e) (rj-error-message e) #f) (made-from "") "none")))
                    (and (string? m) (not (substring-index "bad argument" m)))) #t)
(check-error "a turnout cut short" "damaged or cut short"
             (lambda () (made-from "VERSION 12 5.3.0" "SCALE N" "TURNOUT 1 0 0" "\tEND$SEGS" "END$TRACKS")))

;; An owner goes out and comes back as the owner.
(let-values (((back text) (round-trip (set-module-text (new-module "Mine" 48.0 24.0) 'owner "Pat") "owner.xtc")))
  (check "owner comes back" (list (value back 'owner #f) (value back 'subtitle #f)) '("Pat" #f)))

;; A name set to what it was is no change.
(let ((s (make-session)))
  (rpc s "new" "Yard")
  (rpc s "set-text" "name" "Yard")
  (check "the same name is no undo step" (reply-ok? (rpc s "undo")) #f)
  (rpc s "set-text" "name" "Yards")
  (check "another is" (reply-ok? (rpc s "undo")) #t))

;; DXF: small numbers, repeated names.
(check "dxf numbers" (map dxf-number '(0.00005 -0.5 3 0.0 12.25 -0.0000001)) '("0.00005" "-0.5" "3.0" "0.0" "12.25" "0.0"))
(check "dxf file names never meet"
       (map (lambda (p) (pathname-file (cdr p)))
            (dxf-paths '(module (section (name "a/b")) (section (name "a:b")) (section (name "A-B"))) "x.dxf"))
       '("x-a-b" "x-a-b-2" "x-A-B-3"))

;; A line across a section whose ends and middle all lie outside it.
(let* ((m0 (new-module "Cross" 40.0 10.0))
       (m1 (add-line m0 '(8.0 -20.0 0.0) '(29.0 40.0 0.0) 'construction)))
  (check "a line across is in the DXF" (length (dxf-entities (section-dxf m1 "main") "CONSTRUCTION")) 1))

;; A module with no outline is still on the printed sheet, by its track.
(let* ((d (made-from "VERSION 12 5.3.0" "TITLE1 Bare" "SCALE N"
                        "STRAIGHT 1 0 0 0 0 N 0" "\tE4 0.000000 0.000000 270.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000"
                        "\tE4 24.000000 0.000000 90.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000" "\tEND$SEGS" "END$TRACKS"))
       (l (layout-add-module (make-layout "L") d "Bare" 0.0 0.0 0.0))
       (sh (placed-shapes l)))
  (check "a bare module is printed" (map (lambda (x) (list (length (caddr x)) (length (cadddr x)))) sh) '((0 1)))
  (check "on a sheet of its own" (pair? (print-layout l (temp "bare.pdf"))) #t))

;; A joint along an arc follows it, in the module and as an arc in the DXF.
(let* ((m (add-arc (new-module "Curved" 48.0 24.0) '(20.0 0.0 0.5) '(20.0 24.0 0.5) 26.0 12.0 'edge))
       (j (car (entries m 'joint))) (line (args j 'line)))
  (check "two sections along an arc" (length (module-sections m)) 2)
  (check "the joint follows the arc" (> (length line) 4) #t)
  (let* ((a (car (keep edge-arc? (sketch-arcs m))))
         (at (lambda (id) (cdr (assv id (map cdr (entries (entry m 'sketch) 'point))))))
         (r (dist (at (cadr a)) (at (caddr a)))))
    (check "all along it" (keep (lambda (q) (> (abs (- (dist q (at (cadr a))) r)) 1e-6)) line) '()))
  (check "an arc in the DXF" (map (lambda (e) (if (pair? e) (car e) e)) (dxf-entities (section-dxf m "main") "JOINTS")) '("ARC" "TEXT")))

;; A module in HO is written as HO, its fresh track too.
(let* ((d (made-from "VERSION 12 5.3.0" "TITLE1 H" "SCALE HO"
                     "STRAIGHT 1 0 0 0 0 HO 0" "\tE4 0.000000 0.000000 270.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000"
                     "\tE4 24.000000 0.000000 90.000000 0 0.0 0.0 0.0 0.0 0 0 0 0.000000" "\tEND$SEGS" "END$TRACKS"))
       (l (module->xtc (add-flex d '(("x" . 2.0) ("y" . 2.0)) '(("x" . 20.0) ("y" . 6.0))))))
  (check "HO throughout"
         (map (lambda (x) (and (member "HO" (string-split x)) #t))
              (keep (lambda (x) (member (car (append (string-split x) '(""))) '("SCALE" "STRAIGHT" "CORNU"))) l))
         '(#t #t #t)))

;; An open polyline is not closed on import.
(let ((d (made-from "VERSION 12 5.3.0" "TITLE1 P" "SCALE N" "DRAW 1 0 0 0 0 0.000000 0.000000 0 0.000000"
                    "\tY4 0 0.000000 3 2" "\t\t0.000000 0.000000 0" "\t\t4.000000 0.000000 0" "\t\t4.000000 3.000000 0"
                    "\tEND$SEGS" "END$TRACKS")))
  (check "an open polyline is two lines" (map car (args (car (items-of 'drawing d)) 'geometry)) '(line line)))

;; A settings file marked read-only: saving under another name is no help.
(let ((p (settings-path)))
  (write-settings '((name "Pat")))
  (set-file-permissions! p #o444)
  (unless (file-writable? p)            ; root may write anything
    (check-error "read-only settings" "change that first, and the setting again"
                 (lambda () (write-settings '((name "Sam"))))))
  (set-file-permissions! p #o644)
  (write-settings '()))

;; XTrackCAD takes a curve clockwise from its first end to its second, so track
;; drawn either way goes out in that order, in a module and turned in a layout.
(let ((s (make-session)))
  (define (sweeps path)
    ;; Each curve's bearing from its centre at each end: how far clockwise from
    ;; the first to the second, and how the first end faces against its bearing.
    (define (wrap a) (- a (* 360.0 (floor (/ a 360.0)))))
    (let loop ((l (call-with-input-file path read-lines)) (out '()))
      (cond ((null? l) (reverse out))
            ((and (> (string-length (car l)) 6) (string=? (substring (car l) 0 6) "CURVE "))
             (let* ((f (string-split (car l)))
                    (cx (string->number (list-ref f 8))) (cy (string->number (list-ref f 9)))
                    (end (lambda (line)
                           (let* ((g (string-split line))
                                  (g (map string->number (if (string=? (car g) "T4") (cddr g) (cdr g)))))
                             (cons (wrap (/ (* 180.0 (atan (- (car g) cx) (- (cadr g) cy))) 3.141592653589793))
                                   (caddr g)))))
                    (a (end (cadr l))) (b (end (caddr l))))
               (loop (cdddr l)
                     (cons (list (inexact->exact (round (wrap (- (car b) (car a)))))
                                 (inexact->exact (round (wrap (- (cdr a) (car a)))))
                                 (inexact->exact (round (wrap (- (cdr b) (car b))))))
                           out))))
            (else (loop (cdr l) out)))))
  (rpc s "new" "Bends")
  (for-each (lambda (l) (rpc s "add-arc" (near-point (list (car l) (cadr l))) (near-point (list (caddr l) (cadr l)))
                             (/ (+ (car l) (caddr l)) 2.0) (cadddr l) "track"))
            ;; Quarter circles, bulging up and down, each drawn both ways.
            (let ((bulge (* 10.0 (- (sqrt 2.0) 1.0))))
              (list (list 0.0 0.0 20.0 bulge) (list 20.0 30.0 0.0 (+ 30.0 bulge))
                    (list 0.0 60.0 20.0 (- 60.0 bulge)) (list 20.0 90.0 0.0 (- 90.0 bulge)))))
  (rpc s "export-xtc" (temp "bends") #t)
  (let ((want '((90 270 90) (90 270 90) (90 270 90) (90 270 90))))
    (check "curves run clockwise from their first end" (sweeps (temp "bends.xtc")) want)
    (export-layout-xtc (layout-add-module (make-layout "L") (session-doc s) "M" 7.0 -3.0 130.0)
                       (temp "bends-turned.xtc"))
    (check "and turned in a layout" (sweeps (temp "bends-turned.xtc")) want)))

;; Each DRAW holds one shape: of several, XTrackCAD moves only the first. A
;; module's outline, its drawings and fills, and a venue's walls are all so, and
;; no two records share an index.
(let* ((m (fill-at (add-rectangle (new-module "Sheds" 48.0 24.0) 10.0 4.0 14.0 8.0 'drawing "#aa0000") 12.0 6.0 "#c0c0c0"))
       (heads (lambda (lines)
                (keep (lambda (f) (and (> (length f) 7) (string->number (cadr f)) (not (string=? (car f) "LAYERS"))))
                      (keep pair? (map (lambda (l) (if (and (> (string-length l) 0) (char-alphabetic? (string-ref l 0)))
                                                       (string-split l) '()))
                                       lines)))))
       (most (lambda (lines)
               ;; The most shapes any one DRAW holds.
               (let loop ((l lines) (in #f) (n 0) (best 0))
                 (cond ((null? l) best)
                       ((and (> (string-length (car l)) 5) (string=? (substring (car l) 0 5) "DRAW ")) (loop (cdr l) #t 0 best))
                       ((and in (substring-index "END$SEGS" (car l))) (loop (cdr l) #f 0 (max n best)))
                       ((and in (char-alphabetic? (string-ref (car (string-split (car l))) 0))) (loop (cdr l) #t (+ n 1) best))
                       (else (loop (cdr l) in n best))))))
       (distinct? (lambda (lines) (let ((ids (map cadr (heads lines))))
                                    (= (length ids) (length (let loop ((l ids) (out '())) (cond ((null? l) out) ((member (car l) out) (loop (cdr l) out)) (else (loop (cdr l) (cons (car l) out))))))))))
       (alone (module->xtc m))
       (l (layout-add-module (layout-add-module (make-layout "L") m "A" 0.0 0.0 0.0) m "B" 100.0 0.0 30.0))
       (l (layout-set-venue l (load-document (fixture "sample.rjv"))))
       (together (layout->xtc l)))
  (check "a module's drawings hold a shape each" (most alone) 1)
  (check "the outline's four lines, the shed's and its fill" (length (heads alone)) 9)
  (check "its records have an index each" (distinct? alone) #t)
  (check "a layout's drawings hold a shape each" (most together) 1)
  (check "and an index each" (distinct? together) #t))

;;; --- summary --------------------------------------------------------------

(delete-directory temp-dir #t)
(printf "~a passed, ~a failed\n" passes failures)
(exit (if (= failures 0) 0 1))
