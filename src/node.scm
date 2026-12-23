;;; node.scm - document trees and schema checking.
;;;
;;; A document is a plain, immutable S-expression: (tag entry ...), where an
;;; entry is (key value ...) or a nested node. Updates return a new tree. Because
;;; the tree is the document, entries this version of the program does not know
;;; about simply stay where they are, and an earlier tree is a ready undo state.

(module rj-node
  (node-tag entries entry value args set-entry add-entry remove-entries
   replace-entries keep concat mapcat smallest largest
   validate-node)

(import scheme (chicken base) (chicken format) (chicken string))

(define (keep pred l)
  (cond ((null? l) '())
        ((pred (car l)) (cons (car l) (keep pred (cdr l))))
        (else (keep pred (cdr l)))))

;; Lists joined by a loop, never by (apply append ...): applying to a list of
;; some 34,000, as every pair of 262 pieces of track makes, Chicken collects
;; garbage for ever.
(define (concat ls)
  (let loop ((l ls) (out '()))
    (if (null? l)
        (reverse out)
        (loop (cdr l) (foldl (lambda (out x) (cons x out)) out (car l))))))

(define (mapcat proc . ls) (concat (apply map proc ls)))

;; The least and greatest of a list of numbers, of any length for the same
;; reason.
(define (smallest l) (foldl min (car l) (cdr l)))
(define (largest l) (foldl max (car l) (cdr l)))

(define (entry-of? key x) (and (pair? x) (eq? (car x) key)))

(define (node-tag n) (car n))

(define (entries n key)
  (let loop ((l (cdr n)))
    (cond ((null? l) '())
          ((entry-of? key (car l)) (cons (car l) (loop (cdr l))))
          (else (loop (cdr l))))))

;; The first with this key, or #f: asked for more than anything else.
(define (entry n key)
  (let loop ((l (cdr n)))
    (cond ((null? l) #f)
          ((entry-of? key (car l)) (car l))
          (else (loop (cdr l))))))

(define (args n key)
  (let ((e (entry n key)))
    (if e (cdr e) '())))

(define (value n key #!optional default)
  (let ((a (args n key)))
    (if (pair? a) (car a) default)))

;; Replaces the first entry with this key, or appends one.
(define (set-entry n key . vals)
  (if (entry n key)
      (let loop ((l n) (done #f))
        (cond ((null? l) '())
              ((and (not done) (entry-of? key (car l)))
               (cons (cons key vals) (loop (cdr l) #t)))
              (else (cons (car l) (loop (cdr l) done)))))
      (add-entry n (cons key vals))))

(define (add-entry n e) (append n (list e)))

(define (remove-entries n key)
  (keep (lambda (x) (not (entry-of? key x))) n))

;; Maps proc over entries with this key. A #f result removes the entry.
(define (replace-entries n key proc)
  (let loop ((l n))
    (cond ((null? l) '())
          ((entry-of? key (car l))
           (let ((r (proc (car l))))
             (if r
                 (cons r (loop (cdr l)))
                 (loop (cdr l)))))
          (else (cons (car l) (loop (cdr l)))))))

;;; --- schema ---------------------------------------------------------------
;;;
;;; specs is an alist: tag -> list of (key min max type), where max #f means
;;; unlimited. Only listed keys are checked, and only as far as the type needs:
;;; extra values on an entry are allowed, so that later versions can extend it.

(define (point? x)
  (and (pair? x) (pair? (cdr x)) (null? (cddr x))
       (number? (car x)) (number? (cadr x))))

(define (every? pred l)
  (or (null? l) (and (pred (car l)) (every? pred (cdr l)))))

;; Returns #f if vals suit the type, otherwise a description of what was wanted.
(define (type-problem type vals)
  (let ((one (and (pair? vals) (car vals))))
    (cond
     ((pair? type)                      ; (enum a b ...)
      (and (not (memq one (cdr type)))
           (sprintf "one of ~a" (string-intersperse
                                 (map symbol->string (cdr type)) ", "))))
     (else
      (case type
        ((string) (and (not (string? one)) "a string"))
        ((nonempty-string)
         (and (not (and (string? one) (> (string-length one) 0)))
              "a non-empty string"))
        ((symbol) (and (not (symbol? one)) "a symbol"))
        ((boolean) (and (not (boolean? one)) "#t or #f"))
        ((integer) (and (not (exact-integer? one)) "an integer"))
        ((positive-integer)
         (and (not (and (exact-integer? one) (> one 0)))
              "a positive integer"))
        ((number) (and (not (number? one)) "a number"))
        ((point)
         (and (not (and (>= (length vals) 2)
                        (number? (car vals)) (number? (cadr vals))))
              "two numbers"))
        ((points)
         (and (not (and (pair? vals) (every? point? vals)))
              "a list of (x y) points"))
        ((string-pair)
         (and (not (and (>= (length vals) 2)
                        (string? (car vals)) (string? (cadr vals))))
              "two strings"))
        ((any) #f)
        (else (error "unknown schema type" type)))))))

(define (describe n tag)
  (let ((name (and (pair? n) (value n 'name #f)))
        (id (and (pair? n) (value n 'id #f))))
    (cond ((string? name) (sprintf "~a ~s" tag name))
          (id (sprintf "~a ~a" tag id))
          (else (symbol->string tag)))))

;; Returns a list of messages; empty means the node is valid.
(define (validate-node specs n tag #!optional (path ""))
  (let* ((here (string-append path (if (string=? path "") "" " > ")
                              (describe n tag)))
         (spec (cdr (assq tag specs))))
    (apply
     append
     (map
      (lambda (rule)
        (let* ((key (car rule)) (lo (cadr rule)) (hi (caddr rule))
               (type (cadddr rule))
               (found (entries n key))
               (count (length found)))
          (append
           (cond
            ((< count lo)
             (list (sprintf "~a: needs ~a ~a, found ~a" here
                            (if (and hi (= lo hi)) "exactly" "at least")
                            (sprintf "~a ~a" lo key) count)))
            ((and hi (> count hi))
             (list (sprintf "~a: allows at most ~a ~a, found ~a"
                            here hi key count)))
            (else '()))
           (apply
            append
            (map
             (lambda (e)
               (if (eq? type 'node)
                   (validate-node specs e key here)
                   (let ((p (type-problem type (cdr e))))
                     (if p
                         (list (sprintf "~a: ~a must be ~a" here key p))
                         '()))))
             found)))))
      spec))))

) ; module
