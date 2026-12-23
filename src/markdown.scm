;;; markdown.scm - the Markdown the manual is written in, as HTML.
;;;
;;; Only what the manual uses, and nothing raw: HTML in the text is shown
;;; as text. Blocks: headings (# to ####, each given an id from its words,
;;; for links to it), paragraphs, lists (- or *, and 1.), nested by
;;; indenting, quotes (>), fenced code (```), and tables (| a | b |, the
;;; second line dashes). Within them: `code`, **strong**, *emphasis*,
;;; [links](page.md#heading) and ![pictures](images/x.png), and \ before
;;; a mark to keep it. A list with no blank lines between its items is
;;; tight, its items not paragraphs.
;;;
;;; markdown->html takes the text, and procedures that turn a link's target
;;; and a picture's source into what the page uses: as written, unless given.

(module rj-markdown
  (markdown->html markdown-title heading-id)

(import scheme (chicken base) (chicken string))

;; ---------------------------------------------------------------- text

(define (escape s)
  (let ((out (open-output-string)))
    (for-each
     (lambda (c)
       (case c
         ((#\<) (display "&lt;" out))
         ((#\>) (display "&gt;" out))
         ((#\&) (display "&amp;" out))
         ((#\") (display "&quot;" out))
         (else (write-char c out))))
     (string->list s))
    (get-output-string out)))

(define (blank? s)
  (let loop ((i 0))
    (or (= i (string-length s))
        (and (char-whitespace? (string-ref s i)) (loop (+ i 1))))))

(define (indent-of s)
  (let loop ((i 0))
    (if (and (< i (string-length s)) (char=? (string-ref s i) #\space))
        (loop (+ i 1))
        i)))

(define (trim s)
  (let* ((n (string-length s))
         (a (let loop ((i 0))
              (if (and (< i n) (char-whitespace? (string-ref s i))) (loop (+ i 1)) i)))
         (b (let loop ((j n))
              (if (and (> j a) (char-whitespace? (string-ref s (- j 1)))) (loop (- j 1)) j))))
    (substring s a b)))

(define (prefix? p s)
  (and (<= (string-length p) (string-length s))
       (string=? p (substring s 0 (string-length p)))))

(define (drop-indent s n)
  (let ((k (min n (indent-of s))))
    (substring s k (string-length s))))

;; The text of a line split at its line ends, LF or CRLF.
(define (lines-of text)
  (let loop ((i 0) (start 0) (acc '()))
    (cond ((= i (string-length text))
           (reverse (if (< start i) (cons (substring text start i) acc) acc)))
          ((char=? (string-ref text i) #\newline)
           (let ((end (if (and (> i start) (char=? (string-ref text (- i 1)) #\return))
                          (- i 1) i)))
             (loop (+ i 1) (+ i 1) (cons (substring text start end) acc))))
          (else (loop (+ i 1) start acc)))))

;; "Laying track" -> "laying-track": letters and digits kept, lowercased,
;; the rest one dash.
(define (heading-id text)
  (let loop ((cs (string->list (plain text))) (acc '()) (dash #f))
    (cond ((null? cs)
           (list->string (reverse (if (and (pair? acc) (char=? (car acc) #\-)) (cdr acc) acc))))
          ((or (char-alphabetic? (car cs)) (char-numeric? (car cs)))
           (loop (cdr cs) (cons (char-downcase (car cs)) acc) #f))
          ((or dash (null? acc)) (loop (cdr cs) acc dash))
          (else (loop (cdr cs) (cons #\- acc) #t)))))

;; The words of inline text, without its marks: for ids and the title.
(define (plain text)
  (let loop ((cs (string->list text)) (acc '()))
    (cond ((null? cs) (list->string (reverse acc)))
          ((and (char=? (car cs) #\\) (pair? (cdr cs)))
           (loop (cddr cs) (cons (cadr cs) acc)))
          ((memv (car cs) '(#\* #\` #\[ #\] #\!)) (loop (cdr cs) acc))
          (else (loop (cdr cs) (cons (car cs) acc))))))

;; ---------------------------------------------------------------- inline

;; Where the string close next starts in s at or after i, or #f.
(define (find-from s close i)
  (let ((n (string-length s)) (k (string-length close)))
    (let loop ((j i))
      (cond ((> (+ j k) n) #f)
            ((and (char=? (string-ref s j) #\\) (< (+ j 1) n)) (loop (+ j 2)))
            ((string=? (substring s j (+ j k)) close) j)
            (else (loop (+ j 1)))))))

(define (inline s link image)
  (let ((out (open-output-string)) (n (string-length s)))
    (define (at? i p) (and (<= (+ i (string-length p)) n)
                           (string=? (substring s i (+ i (string-length p))) p)))
    ;; [text](target) from i, the [ at i: (text target end) or #f.
    (define (bracket i)
      (let ((close (find-from s "]" (+ i 1))))
        (and close (< (+ close 1) n) (char=? (string-ref s (+ close 1)) #\()
             (let ((paren (find-from s ")" (+ close 2))))
               (and paren
                    (list (substring s (+ i 1) close)
                          (trim (substring s (+ close 2) paren))
                          (+ paren 1)))))))
    (let loop ((i 0))
      (when (< i n)
        (let ((c (string-ref s i)))
          (cond
           ((and (char=? c #\\) (< (+ i 1) n)
                 (memv (string-ref s (+ i 1)) (string->list "\\`*_[]()#+-.!|>")))
            (display (escape (string (string-ref s (+ i 1)))) out)
            (loop (+ i 2)))
           ((char=? c #\`)
            (let ((j (let scan ((j (+ i 1)))
                       (cond ((>= j n) #f)
                             ((char=? (string-ref s j) #\`) j)
                             (else (scan (+ j 1)))))))
              (if j
                  (begin (display "<code>" out)
                         (display (escape (substring s (+ i 1) j)) out)
                         (display "</code>" out)
                         (loop (+ j 1)))
                  (begin (display "`" out) (loop (+ i 1))))))
           ((at? i "**")
            (let ((j (find-from s "**" (+ i 2))))
              (if (and j (> j (+ i 2)))
                  (begin (display "<strong>" out)
                         (display (inline (substring s (+ i 2) j) link image) out)
                         (display "</strong>" out)
                         (loop (+ j 2)))
                  (begin (display "**" out) (loop (+ i 2))))))
           ((and (char=? c #\*) (< (+ i 1) n)
                 (not (char-whitespace? (string-ref s (+ i 1)))))
            (let ((j (find-from s "*" (+ i 1))))
              (if j
                  (begin (display "<em>" out)
                         (display (inline (substring s (+ i 1) j) link image) out)
                         (display "</em>" out)
                         (loop (+ j 1)))
                  (begin (display "*" out) (loop (+ i 1))))))
           ((and (at? i "![") (bracket (+ i 1)))
            => (lambda (b)
                 (display (string-append "<img src=\"" (escape (image (cadr b)))
                                         "\" alt=\"" (escape (car b)) "\">")
                          out)
                 (loop (caddr b))))
           ((and (char=? c #\[) (bracket i))
            => (lambda (b)
                 (display (string-append "<a href=\"" (escape (link (cadr b))) "\">"
                                         (inline (car b) link image) "</a>")
                          out)
                 (loop (caddr b))))
           (else (display (escape (string c)) out) (loop (+ i 1)))))))
    (get-output-string out)))

;; ---------------------------------------------------------------- blocks

(define (heading-level line)
  (let loop ((i 0))
    (cond ((and (< i (string-length line)) (char=? (string-ref line i) #\#)) (loop (+ i 1)))
          ((and (<= 1 i 4) (< i (string-length line)) (char=? (string-ref line i) #\space)) i)
          (else #f))))

;; A list item's marker: (indent width ordered?) or #f. width runs to the
;; item's text.
(define (list-marker line)
  (let* ((k (indent-of line)) (n (string-length line)))
    (cond ((and (< (+ k 1) n) (memv (string-ref line k) '(#\- #\*))
                (char=? (string-ref line (+ k 1)) #\space)
                (not (and (char=? (string-ref line k) #\*) (prefix? "**" (substring line k n)))))
           (list k 2 #f))
          (else
           (let loop ((j k))
             (cond ((and (< j n) (char-numeric? (string-ref line j))) (loop (+ j 1)))
                   ((and (> j k) (< (+ j 1) n) (char=? (string-ref line j) #\.)
                         (char=? (string-ref line (+ j 1)) #\space))
                    (list k (+ (- j k) 2) #t))
                   (else #f)))))))

(define (fence? line) (prefix? "```" (trim line)))
(define (quote? line) (prefix? ">" (trim line)))
(define (table-row? line) (prefix? "|" (trim line)))
(define (rule-row? line)
  (and (table-row? line)
       (let loop ((cs (string->list (trim line))))
         (or (null? cs)
             (and (memv (car cs) '(#\| #\- #\: #\space)) (loop (cdr cs)))))))

;; Where a paragraph stops: a blank line or the start of another block.
(define (starts-block? line)
  (or (blank? line) (heading-level line) (fence? line) (quote? line)
      (list-marker line) (table-row? line)))

;; Whether a line ends the paragraph before it. A number starts a list there
;; only as "1.", as in CommonMark, so a wrapped line such as "11. On a
;; computer", the end of "Windows 11", stays in the paragraph.
(define (interrupts? line)
  (and (starts-block? line)
       (let ((m (list-marker line)))
         (or (not m) (not (caddr m))
             (let ((t (trim line))) (prefix? "1. " t))))))

(define (cells line)
  (let* ((t (trim line))
         (t (if (prefix? "|" t) (substring t 1 (string-length t)) t))
         (t (if (and (> (string-length t) 0)
                     (char=? (string-ref t (- (string-length t) 1)) #\|))
                (substring t 0 (- (string-length t) 1))
                t)))
    ;; Split at | not escaped.
    (let loop ((i 0) (start 0) (acc '()))
      (cond ((= i (string-length t))
             (reverse (cons (trim (substring t start i)) acc)))
            ((and (char=? (string-ref t i) #\\) (< (+ i 1) (string-length t)))
             (loop (+ i 2) start acc))
            ((char=? (string-ref t i) #\|)
             (loop (+ i 1) (+ i 1) (cons (trim (substring t start i)) acc)))
            (else (loop (+ i 1) start acc))))))

(define (blocks lines link image)
  (let ((out (open-output-string)))
    (define (emit . xs) (for-each (lambda (x) (display x out)) xs))
    (let loop ((ls lines))
      (cond
       ((null? ls))
       ((blank? (car ls)) (loop (cdr ls)))
       ((fence? (car ls))
        (let code ((ls (cdr ls)) (acc '()))
          (if (or (null? ls) (fence? (car ls)))
              (begin
                (emit "<pre><code>" (escape (string-intersperse (reverse acc) "\n"))
                      "</code></pre>\n")
                (loop (if (null? ls) ls (cdr ls))))
              (code (cdr ls) (cons (car ls) acc)))))
       ((heading-level (car ls))
        => (lambda (k)
             (let ((text (trim (substring (car ls) k (string-length (car ls))))))
               (emit "<h" k " id=\"" (heading-id text) "\">" (inline text link image)
                     "</h" k ">\n")
               (loop (cdr ls)))))
       ((and (table-row? (car ls)) (pair? (cdr ls)) (rule-row? (cadr ls)))
        (let ((head (cells (car ls))))
          (emit "<table>\n<thead><tr>")
          (for-each (lambda (c) (emit "<th>" (inline c link image) "</th>")) head)
          (emit "</tr></thead>\n<tbody>\n")
          (let rows ((ls (cddr ls)))
            (if (and (pair? ls) (table-row? (car ls)))
                (begin
                  (emit "<tr>")
                  (for-each (lambda (c) (emit "<td>" (inline c link image) "</td>"))
                            (cells (car ls)))
                  (emit "</tr>\n")
                  (rows (cdr ls)))
                (begin (emit "</tbody>\n</table>\n") (loop ls))))))
       ((quote? (car ls))
        (let q ((ls ls) (acc '()))
          (if (and (pair? ls) (quote? (car ls)))
              (let* ((t (trim (car ls)))
                     (t (substring t 1 (string-length t)))
                     (t (if (prefix? " " t) (substring t 1 (string-length t)) t)))
                (q (cdr ls) (cons t acc)))
              (begin
                (emit "<blockquote>\n" (blocks (reverse acc) link image) "</blockquote>\n")
                (loop ls)))))
       ((list-marker (car ls))
        => (lambda (m) (loop (a-list ls m emit link image))))
       (else
        (let para ((ls (cdr ls)) (acc (list (trim (car ls)))))
          (if (or (null? ls) (interrupts? (car ls)))
              (begin
                (emit "<p>" (inline (string-intersperse (reverse acc) "\n") link image)
                      "</p>\n")
                (loop ls))
              (para (cdr ls) (cons (trim (car ls)) acc)))))))
    (get-output-string out)))

;; A list from its first item, marker m: emitted, and the lines after it.
;; An item runs on through lines indented past its marker, and blank lines
;; followed by such; another marker at the list's indent starts the next.
(define (a-list ls m emit link image)
  (let* ((indent (car m)) (ordered (caddr m)) (tight #t))
    (define (item ls width)
      ;; The item's own lines, its text dedented, and the lines after it.
      (let ((first (substring (car ls) (+ indent width) (string-length (car ls)))))
        (let more ((ls (cdr ls)) (acc (list first)))
          (cond ((null? ls) (values (reverse acc) ls))
                ((blank? (car ls))
                 (let ((next (let skip ((l ls)) (if (and (pair? l) (blank? (car l))) (skip (cdr l)) l))))
                   (if (and (pair? next) (> (indent-of (car next)) indent))
                       (begin (set! tight #f) (more (cdr ls) (cons "" acc)))
                       (values (reverse acc) ls))))
                ((> (indent-of (car ls)) indent)
                 (more (cdr ls) (cons (drop-indent (car ls) (+ indent width)) acc)))
                ((starts-block? (car ls)) (values (reverse acc) ls))
                ;; A lazy continuation of the item's paragraph.
                (else (more (cdr ls) (cons (trim (car ls)) acc)))))))
    (let collect ((ls ls) (items '()))
      (let ((mk (and (pair? ls) (list-marker (car ls)))))
        (if (and mk (= (car mk) indent) (eq? (caddr mk) ordered))
            (receive (body rest) (item ls (cadr mk))
              (let ((rest* (let skip ((l rest)) (if (and (pair? l) (blank? (car l))) (skip (cdr l)) l))))
                (if (and (pair? rest*) (not (eq? rest* rest))
                         (let ((m2 (list-marker (car rest*))))
                           (and m2 (= (car m2) indent) (eq? (caddr m2) ordered))))
                    (begin (set! tight #f) (collect rest* (cons body items)))
                    (collect rest (cons body items)))))
            (begin
              (emit (if ordered "<ol>\n" "<ul>\n"))
              (for-each
               (lambda (body)
                 (let ((html (blocks body link image)))
                   (emit "<li>" (if tight (untight html) html) "</li>\n")))
               (reverse items))
              (emit (if ordered "</ol>\n" "</ul>\n"))
              ls))))))

;; An item of a tight list: its paragraphs' marks taken off.
(define (untight html)
  (let* ((s (string-translate* html '(("<p>" . "") ("</p>\n" . "") ("</p>" . ""))))
         (n (string-length s)))
    (if (and (> n 0) (char=? (string-ref s (- n 1)) #\newline)) (substring s 0 (- n 1)) s)))

;; ---------------------------------------------------------------- entry

(define (markdown->html text #!optional (link (lambda (x) x)) (image (lambda (x) x)))
  (blocks (lines-of text) link image))

;; The words of the first heading, or #f.
(define (markdown-title text)
  (let loop ((ls (lines-of text)))
    (cond ((null? ls) #f)
          ((heading-level (car ls))
           => (lambda (k) (plain (trim (substring (car ls) k (string-length (car ls)))))))
          (else (loop (cdr ls))))))

)
