;;; session.scm - one open document, its history, and every command the UI can
;;; send. Pure Scheme, no UI: the webview shell only passes JSON through here, so
;;; all editor behaviour can be tested without a window.
;;;
;;; Documents are immutable, so undo is a list of earlier trees.

(module rj-session
  (make-session session-open! session-dispatch session-doc session-dirty?
   session-view session-recover!)

(import scheme
        (chicken base) (chicken condition) (chicken file) (chicken format) (chicken io)
        (chicken pathname) (chicken platform) (chicken process-context) (chicken sort)
        (chicken string) (chicken file posix) (chicken time) (chicken time posix)
        rj-sexp rj-node rj-geometry rj-cornu rj-sketch rj-model rj-xtc rj-json
        rj-standards rj-edit rj-layout rj-venue rj-print rj-checks rj-xtc-out rj-settings rj-library rj-dxf rj-part rj-version rj-help)

(define-record-type session
  (new-session doc path saved undo redo guess edited sent part)
  session?
  (doc session-doc session-doc-set!)         ; current tree
  (path session-path session-path-set!)      ; native file it came from, or #f
  (saved session-saved session-saved-set!)   ; tree last saved, or #f
  (undo session-undo session-undo-set!)
  (redo session-redo session-redo-set!)
  (guess session-guess session-guess-set!)   ; drag solution, by (id . end)
  (edited session-edited session-edited-set!) ; where Save writes
  (sent session-sent session-sent-set!)       ; layout modules the window has
  (part session-part session-part-set!))      ; where a part is in its parts file

(define (make-session) (new-session #f #f #f '() '() '() #f #f #f))

(define (session-dirty? s)
  (not (eq? (session-doc s) (session-saved s))))

;; The extension each kind of document is saved with.
(define (doc-ext doc)
  (case (car doc) ((layout) "rjl") ((venue) "rjv") ((part) "rjp") (else "rjm")))

;; xtc input has no native path yet; saving derives one in the current directory.
(define (native-path path doc)
  (make-pathname (current-directory) (pathname-file path) (doc-ext doc)))

(define (session-open! s path #!optional (index 0))
  (unless (file-exists? path) (rj-error "no file ~a" path))
  (if (equal? (path-ending path) "rjp")
      (session-open-part! s path index)
      (session-open-document! s path))
  (when (recovered? path) (session-carry-on! s)))

;; A part of a parts file, the index'th in the file. Save puts it back there.
(define (session-open-part! s path index)
  (let-values (((doc place) (part-from-file path index)))
    (start! s doc path)
    (session-saved-set! s doc)
    (session-part-set! s place)))

;; A fresh start on doc, kept at path (#f for none yet).
(define (start! s doc path)
  (session-doc-set! s doc)
  (session-sent-set! s #f)
  (session-path-set! s path)
  (session-saved-set! s #f)
  (session-undo-set! s '())
  (session-redo-set! s '())
  (session-guess-set! s '())
  (session-part-set! s #f)
  (session-edited-set! s (or path (make-pathname (current-directory) (value doc 'name) (doc-ext doc)))))

;; A new part has no parts file yet; Save asks for one.
(define (session-new-part! s name scale)
  (start! s (new-part name scale) #f))

;; A document read from a file, its sections' sides found if it lacks them.
(define (settled doc) (if (memq (car doc) '(module venue)) (settle-sides doc) doc))

(define (session-open-document! s path)
  (session-part-set! s #f)
  (let* ((ext (path-ending path))
         (xtc? (member ext '("xtc" "xti")))
         (doc (if xtc?
                  (let-values (((d r) (import-xtc path))) d)
                  (load-document path)))
         ;; Ends held together by a constraint alone, as older files may
         ;; have, are made one point, so that track meets there.
         (welded (if (and (not xtc?) (memq (car doc) '(module part))) (weld-points doc) doc))
         (doc (if (eq? welded doc) (settled doc) (sync-outlines welded))))
    (session-doc-set! s doc)
    (session-sent-set! s #f)
    (session-path-set! s (if xtc? #f path))
    (session-saved-set! s (if xtc? #f doc))
    (session-undo-set! s '())
    (session-redo-set! s '())
    (session-guess-set! s '())
    (session-edited-set! s (if xtc? (native-path path doc) path))))

;; A new layout has no file yet; saving writes name.rjl in the current directory.
;; A new layout takes who drew it, its paper and its aisles from the settings.
(define (session-new-layout! s name)
  (let* ((st (read-settings))
         (who (setting-value st 'name))
         (paper (setting-value st 'paper))
         (aisle (setting-value st 'aisle)))
    (start! s (set-layout-entry
               (set-layout-entry
                (set-layout-entry (make-layout name) 'drawn-by (and (string? who) (not (string=? who "")) who))
                'paper (and (symbol? paper) (assq paper paper-sizes) (not (eq? paper 'letter)) paper))
               'aisle (and (number? aisle) (> aisle 0) (not (= aisle default-aisle)) (exact->inexact aisle)))
            #f)))

(define (layout? doc) (and (pair? doc) (eq? (car doc) 'layout)))
(define (venue? doc) (and (pair? doc) (eq? (car doc) 'venue)))

;; A new venue has no file yet; saving writes name.rjv in the current directory.
(define (session-new-venue! s name width depth units)
  (start! s (new-venue name width depth units) #f))

;; A new module has no file yet; saving writes name.rjm in the current directory.
;; A new module's owner is the name the settings give.
(define (session-new! s name #!optional width depth)
  (let ((who (setting-value (read-settings) 'name)))
    (start! s (let ((m (new-module name width depth)))
                (if (and (string? who) (not (string=? who ""))) (set-entry m 'owner who) m))
            #f)))

(define (require-doc s)
  (unless (session-doc s) (rj-error "no file is open"))
  (session-doc s))

;; Every edit passes through here: a document that fails validation is refused,
;; so the editor can never hold one that could not be saved.
(define (commit! s new)
  (let ((errors (document-errors new)))
    (unless (null? errors)
      (rj-error "~a" (string-intersperse errors "; ")))
    (when (and (part? new)
               (or (pair? (keep edge-line? (sketch-lines new)))
                   (pair? (keep edge-arc? (sketch-arcs new)))))
      (rj-error "A part has no edges: draw it as track or construction"))
    (session-guess-set! s '())
    ;; What leaves everything as it was, a name typed again say, is no change
    ;; to save or undo.
    (unless (equal? new (session-doc s))
      (session-undo-set! s (cons (session-doc s) (session-undo s)))
      (session-redo-set! s '())
      (session-doc-set! s new))))

(define (undo! s)
  (when (null? (session-undo s)) (rj-error "nothing to undo"))
  (session-redo-set! s (cons (session-doc s) (session-redo s)))
  (session-doc-set! s (car (session-undo s)))
  (session-undo-set! s (cdr (session-undo s)))
  (session-guess-set! s '()))

(define (redo! s)
  (when (null? (session-redo s)) (rj-error "nothing to redo"))
  (session-undo-set! s (cons (session-doc s) (session-undo s)))
  (session-doc-set! s (car (session-redo s)))
  (session-redo-set! s (cdr (session-redo s)))
  (session-guess-set! s '()))

;; Revision rises once per save of a changed file, past the last one saved even
;; where undo went back before it: a layout tells copies apart by it. An import
;; that has never been saved stays at its first revision.
(define (save! s force)
  (if (part? (require-doc s))
      (save-part! s (session-edited s) force)
      (save-document! s force)))

;; Into its parts file, replacing the part it was opened as. The file's other
;; parts stay; the library reads the file afresh.
(define (save-part! s path force)
  (let* ((doc (session-doc s))
         (same-file (equal? path (session-path s)))
         (place (save-part path doc (and same-file (session-part s)) force)))
    (session-part-set! s place)
    (session-path-set! s path)
    (session-edited-set! s path)
    (session-saved-set! s doc)
    (set! library-cache '())))

(define (saved-revision s)
  (let ((d (session-saved s))) (if d (module-revision d) 0)))

;; A module or venue saved to another file, its own still there, is a new one,
;; with its own id, from revision 1, so that a layout never takes the two for
;; each other. What undo and redo go back to is the new one too.
(define (become-copy! s)
  (let* ((id (new-id))
         (copy (lambda (d) (set-entry (set-entry d 'id id) 'revision 1))))
    (session-doc-set! s (copy (session-doc s)))
    (session-undo-set! s (map copy (session-undo s)))
    (session-redo-set! s (map copy (session-redo s)))
    (session-saved-set! s #f)
    (session-path-set! s #f)))

(define (next-revision s doc)
  (if (and (session-path s) (session-dirty? s) (not (layout? doc)))
      (bump-revision (set-entry doc 'revision (max (module-revision doc) (saved-revision s))))
      doc))

(define (save-document! s force)
  (let* ((doc (require-doc s))
         (path (session-edited s))
         (new-file (not (session-path s))))
    (when (and new-file (file-exists? path) (not force))
      (rj-error "exists: ~a" path))
    (let ((out (next-revision s doc)))
      (save-document path out)
      (session-doc-set! s out)
      (session-saved-set! s out)
      (session-path-set! s path))))

;; Save As: path gets .rjm, .rjl, .rjv or .rjp, as the document is, if it has
;; no extension. A file already there is refused unless force says to replace it,
;; or it is the file already open.
(define (save-as! s path force)
  (require-doc s)
  (let* ((ext (doc-ext (session-doc s)))
         (path (file-path (with-ending path ext))))
    (unless (equal? (path-ending path) ext)
      (rj-error (case (car (session-doc s))
                  ((layout) "save as a .rjl layout")
                  ((venue) "save as a .rjv venue")
                  ((part) "save into a .rjp parts file")
                  (else "save as a .rjm module"))))
    (check-folder path)
    (if (part? (session-doc s))
        ;; A part goes into a parts file, beside those already there; only
        ;; another part of the same name there is asked about.
        (save-part! s path force)
        (begin
          (when (and (file-exists? path) (not force) (not (equal? path (session-path s))))
            (rj-error "exists: ~a" path))
          (when (and (memq (car (session-doc s)) '(module venue))
                     (session-path s) (not (equal? path (session-path s)))
                     (file-exists? (session-path s)))
            (become-copy! s))
          (session-edited-set! s path)
          (save! s #t)))))

;;; --- recovery --------------------------------------------------------------
;;;
;;; The window's page can crash, its process being its own. What is open is held
;;; here, so the page is only loaded again. Where that keeps failing the window
;;; closes, and what is unsaved is written to a file of its own, in the
;;; settings folder's "recovered", never over the person's.

(define (recovery-folder) (make-pathname (settings-folder) "recovered"))

(define (recovered? path)
  (let ((tidy (lambda (p) (string-translate (file-path p) "\\" "/"))))
    (equal? (tidy (or (pathname-directory (file-path path)) ""))
            (tidy (recovery-folder)))))

;; Writes what is unsaved, and returns the file, or #f where nothing is. The
;; file keeps the module's id, and says where the module was saved; its
;; revision is the one saving it would have given.
(define (session-recover! s)
  (let ((doc (session-doc s)))
    (and doc (session-dirty? s)
         (let ((path (recovery-path doc)))
           (create-directory (recovery-folder) #t)
           (if (part? doc)
               (save-part path doc #f #f)
               (let ((out (next-revision s doc)))
                 (save-document path (if (session-path s)
                                         (set-entry out 'recovered-from (file-path (session-path s)))
                                         out))))
           (remember! path)
           path))))

;; Named for the document and the time, with only what any system allows in a
;; file's name, and never a name already there.
(define (recovery-path doc)
  (let* ((name (value doc 'name ""))
         (safe (list->string
                (map (lambda (c) (if (or (char<? c #\space) (memv c (string->list "/\\:*?\"<>|"))) #\- c))
                     (string->list (if (string? name) name "")))))
         (stem (string-append (if (string=? safe "") "Unnamed" safe) " "
                              (time->string (seconds->local-time (current-seconds)) "%Y-%m-%d %H%M%S"))))
    (let loop ((n 1))
      (let ((path (make-pathname (recovery-folder)
                                 (if (= n 1) stem (sprintf "~a ~a" stem n))
                                 (doc-ext doc))))
        (if (file-exists? path) (loop (+ n 1)) path)))))

;; A recovered file opened is the document it was, not yet saved: Save offers
;; the place it came from, asking before it replaces what is there.
(define (session-carry-on! s)
  (let* ((doc (session-doc s))
         (from (value doc 'recovered-from #f))
         (name (pathname-file (session-edited s))))
    (session-doc-set! s (remove-entries doc 'recovered-from))
    (session-saved-set! s #f)
    (session-path-set! s #f)
    (session-part-set! s #f)
    (session-edited-set! s (if (string? from) from
                               (make-pathname (current-directory) name (doc-ext doc))))))

;;; --- recent files ----------------------------------------------------------
;;;
;;; The About box: which Railjoiner this is, and the licences of what is
;;; built into it, each in full as they ask.

(define (about-view)
  (list (cons "ok" #t)
        (cons "version" railjoiner-version)
        (cons "commit" railjoiner-commit)
        (cons "text" railjoiner-version-text)
        (cons "notices"
              (list->vector
               (map (lambda (n)
                      (list (cons "name" (car n)) (cons "what" (cadr n))
                            (cons "licence" (caddr n)) (cons "text" (cadddr n))))
                    railjoiner-notices)))))

;;; Help: a page of the manual (src/help.scm), by its file's name, and the
;;; list of pages.

(define (help-view args)
  (let* ((name (if (and (pair? args) (string? (car args))) (car args) "index.md"))
         (page (help-page name)))
    (if page
        (list (cons "ok" #t) (cons "page" name) (cons "title" (car page))
              (cons "html" (cadr page))
              (cons "site" manual-site)
              (cons "pages" (list->vector
                             (map (lambda (p) (list (cons "page" (car p)) (cons "title" (cdr p))))
                                  (help-pages)))))
        (list (cons "ok" #f) (cons "error" (string-append "No page " name " in the manual"))))))

;;; Settings, from the window's Settings: see src/settings.scm.

(define (settings-gap)
  (let ((g (setting-value (read-settings) 'narrowest-gap)))
    (if (and (number? g) (> g 0)) (exact->inexact g) default-narrowest)))

(define (settings-view)
  (let* ((st (read-settings))
         (num (lambda (key default)
                (let ((v (setting-value st key)))
                  (if (and (number? v) (> v 0)) (exact->inexact v) default))))
         (paper (setting-value st 'paper 'letter))
         (strs (lambda (l) (list->vector l)))
         (given (setting-values st 'xtrackcad)))
    (list (cons "ok" #t)
          (cons "settings"
                (list (cons "path" (settings-path))
                      ;; Why the file cannot be read, if it cannot.
                      (cons "problem" (or (settings-problem) #f))
                      (cons "name" (let ((n (setting-value st 'name ""))) (if (string? n) n "")))
                      (cons "aisle" (num 'aisle default-aisle))
                      (cons "defaultAisle" default-aisle)
                      (cons "narrowestGap" (num 'narrowest-gap default-narrowest))
                      (cons "defaultGap" default-narrowest)
                      ;; Track coloured by its grade in the editors, unless
                      ;; turned off.
                      (cons "gradeColours" (not (eq? (setting-value st 'grade-colours #t) #f)))
                      (cons "paper" (symbol->string (if (and (symbol? paper) (assq paper paper-sizes)) paper 'letter)))
                      (cons "papers" (list->vector (map (lambda (p) (list (cons "key" (symbol->string (car p)))
                                                                          (cons "name" (paper-name (car p)))))
                                                        paper-sizes)))
                      (cons "libraryFolder" (library-folder))
                      (cons "library" (strs (setting-values st 'library)))
                      (cons "xtrackcad" (strs given))
                      ;; With none given, where XTrackCAD's files are looked for.
                      (cons "xtrackcadUsual" (strs (if (pair? given) '() (xtrackcad-dirs st))))
                      (cons "missing" (strs (keep (lambda (d) (not (directory-exists? d)))
                                                  (append (setting-values st 'library) given)))))))))

(define (trim-text s)
  (let loop ((a 0) (b (string-length s)))
    (cond ((and (< a b) (char-whitespace? (string-ref s a))) (loop (+ a 1) b))
          ((and (< a b) (char-whitespace? (string-ref s (- b 1)))) (loop a (- b 1)))
          (else (substring s a b)))))

;; A folder as kept: no slash at its end, but for the root.
(define (folder-text d)
  (let ((n (string-length d)))
    (if (and (> n 1) (char=? (string-ref d (- n 1)) #\/)) (folder-text (substring d 0 (- n 1))) d)))

;; set-setting key value: name, aisle and narrowest-gap (inches), paper,
;; grade-colours (#t or #f), and
;; library and xtrackcad (lists of folders). A default, or nothing, takes the
;; entry away. Answers the settings as settings-view does.
(define (set-setting! args)
  (let ((p (settings-problem)))
    (when p (rj-error "Settings are left alone until ~a can be read: ~a" (settings-path) p)))
  (let* ((key (arg args 0)) (v (arg args 1))
         (st (read-settings))
         (number (lambda (what)
                   (unless (and (number? v) (> v 0)) (rj-error "~a needs some width" what))
                   (exact->inexact v)))
         (folders (lambda (k)
                    (unless (or (vector? v) (list? v)) (rj-error "~a takes a list of folders" k))
                    (let ((old (setting-values st k))
                          (new (map (lambda (d)
                                      (unless (and (string? d) (> (string-length d) 0))
                                        (rj-error "a folder is named by its path"))
                                      (folder-text d))
                                    (if (vector? v) (vector->list v) v))))
                      (for-each (lambda (d)
                                  (unless (or (member d old) (directory-exists? d))
                                    (rj-error "there is no folder ~a" d)))
                                new)
                      (let dedupe ((l new) (out '()))
                        (cond ((null? l) (reverse out))
                              ((member (car l) out) (dedupe (cdr l) out))
                              (else (dedupe (cdr l) (cons (car l) out)))))))))
    (write-settings
     (cond ((equal? key "name")
            (unless (string? v) (rj-error "a name is text"))
            (let ((t (trim-text v)))
              (change-setting st 'name (if (string=? t "") '() (list t)))))
           ((equal? key "aisle")
            (let ((w (number "an aisle")))
              (change-setting st 'aisle (if (= w default-aisle) '() (list w)))))
           ((equal? key "narrowest-gap")
            (let ((w (number "a way through")))
              (change-setting st 'narrowest-gap (if (= w default-narrowest) '() (list w)))))
           ((equal? key "paper")
            (let ((p (and (string? v) (string->symbol v))))
              (unless (and p (assq p paper-sizes)) (rj-error "no paper size ~a" v))
              (change-setting st 'paper (if (eq? p 'letter) '() (list p)))))
           ((equal? key "grade-colours")
            (unless (boolean? v) (rj-error "grade colours are on or off"))
            (change-setting st 'grade-colours (if v '() (list #f))))
           ((equal? key "library") (change-setting st 'library (folders 'library)))
           ((equal? key "xtrackcad") (change-setting st 'xtrackcad (folders 'xtrackcad)))
           (else (rj-error "no setting ~a" key))))
    (settings-view)))

;;; The files opened or saved last, newest first, kept in the person's settings
;;; folder (see src/settings.scm) as (recent "path" ...).

(define recent-limit 10)

(define (recent-path) (make-pathname (settings-folder) "recent"))

;; A list that cannot be read is no list, rather than a reason not to start.
(define (recent-files)
  (handle-exceptions e '()
    (let ((d (read-sexp-file (recent-path))))
      (if (and (pair? d) (eq? (car d) 'recent))
          (keep string? (cdr d))
          '()))))

;; Puts path first. Failing to write the list never stops an open or a save.
(define (remember! path)
  (handle-exceptions e #f
    (let ((l (cons path (keep (lambda (p) (not (equal? p path))) (recent-files)))))
      (create-directory (settings-folder) #t)
      (write-sexp-file (recent-path)
                       (cons 'recent (if (> (length l) recent-limit)
                                         (take-first l recent-limit)
                                         l))))))

(define (take-first l n) (if (or (= n 0) (null? l)) '() (cons (car l) (take-first (cdr l) (- n 1)))))

;; The recent files still there, as the startup screen shows them.
(define (recent-view)
  (list (cons "ok" #t)
        (cons "files"
              (list->vector
               (map (lambda (p)
                      (list (cons "path" p)
                            (cons "name" (pathname-strip-directory p))
                            (cons "folder" (or (pathname-directory p) ""))))
                    (keep file-exists? (recent-files)))))))

;;; --- paths, for the file picker ----------------------------------------------

(define openable '("rjm" "rjl" "rjv" "rjp" "xtc" "xti"))

;; ~ is the home folder; anything relative is from the folder the picker starts in.
(define (expand-path p)
  (let ((home (or (home-folder) "")))
    (cond ((string=? p "~") (string-append home "/"))
          ((and (>= (string-length p) 2) (string=? (substring p 0 2) "~/"))
           (string-append home (substring p 1)))
          ((absolute-pathname? p) p)
          (else (make-pathname (current-directory) p)))))

;; A path to open or save to, with . and .. worked out, so that the recent list
;; names each file one way. Completion keeps the text as typed instead.
(define (file-path p) (normalize-pathname (expand-path p)))

;; Where the picker starts: the open file's folder, else the current one,
;; ending in a separator so that typing goes on from it. On Windows it is
;; written with / throughout, which Windows takes, as the window splits
;; paths at /.
(define (start-folder s)
  (let* ((p (session-edited s))
         (d (or (and p (pathname-directory p)) (current-directory)))
         (d (if (eq? (software-type) 'windows) (string-translate d "\\" "/") d)))
    (if (string-suffix? "/" d) d (string-append d "/"))))

(define (string-suffix? suffix s)
  (let ((n (string-length s)) (k (string-length suffix)))
    (and (>= n k) (string=? (substring s (- n k) n) suffix))))

(define (common-prefix a b)
  (let loop ((i 0))
    (if (and (< i (string-length a)) (< i (string-length b))
             (char=? (string-ref a i) (string-ref b i)))
        (loop (+ i 1))
        ;; Never partway through an accented letter's bytes.
        (let back ((i i))
          (if (and (> i 0) (< i (string-length a))
                   (<= #x80 (char->integer (string-ref a i)) #xbf))
              (back (- i 1))
              (substring a 0 i))))))

;; What text typed so far could become: the folders and files that a file
;; picker would offer, folders first and each ending in /, and the text taken as
;; far as all of them agree. Dot files show only once a dot is typed.
(define (complete-path text)
  (let* ((full (expand-path text))
         (dir? (string-suffix? "/" full))
         (dir (if dir? full (or (pathname-directory full) "/")))
         (dir/ (if (string-suffix? "/" dir) dir (string-append dir "/")))
         (stem (if dir? "" (pathname-strip-directory full)))
         (names (if (directory-exists? dir)
                    (handle-exceptions e '() (directory dir #t))
                    '()))
         (fits (keep (lambda (n)
                       (and (>= (string-length n) (string-length stem))
                            (string=? (substring n 0 (string-length stem)) stem)
                            (or (string-prefix-dot? stem) (not (string-prefix-dot? n)))))
                     names))
         (folders (sort (map (lambda (n) (string-append n "/"))
                             (keep (lambda (n) (directory-exists? (string-append dir/ n))) fits))
                        string<?))
         (files (sort (keep (lambda (n) (and (not (directory-exists? (string-append dir/ n)))
                                             (member (path-ending n) openable)))
                            fits)
                      string<?))
         (all (append folders files))
         ;; Typed text stays as typed; only what follows the stem is added.
         (head (substring text 0 (- (string-length text) (string-length stem)))))
    (list (cons "ok" #t)
          (cons "folder" dir/)
          (cons "entries" (list->vector all))
          (cons "completion"
                (string-append head (if (null? all) stem (foldl common-prefix (car all) (cdr all))))))))

(define (string-prefix-dot? s) (and (> (string-length s) 0) (char=? (string-ref s 0) #\.)))

;;; --- view -----------------------------------------------------------------

(define (flat-points pts)
  (list->vector
   (mapcat (lambda (p) (list (car p) (cadr p))) pts)))

(define (sections-view m)
  (list->vector
   (map (lambda (sec)
          (list (cons "name" (value sec 'name))
                (cons "open" (and (entry sec 'open) #t))
                (cons "corners" (list->vector (args sec 'corners)))
                (cons "outline" (flat-points (args sec 'outline)))
                ;; Loops of edges inside it, holes in the benchwork.
                (cons "holes" (list->vector
                               (map (lambda (h) (list (cons "corners" (list->vector (args h 'corners)))
                                                      (cons "outline" (flat-points (args h 'outline)))))
                                    (entries sec 'hole))))))
        (module-sections m))))

;; The sketch as the UI sees it. Works on a module that has no sketch yet.
(define (sketch-view m)
  (let* ((sum (sketch-summary m))
         (m1 (car sum)) (points (cadr sum)) (cs (caddr sum))
         (a (cadddr sum))
         (solid (cdr (assq 'determined a)))
         (open (open-edges m1))
         (hidden (object-hidden-ids m1))
         (rings (keep pair? (map (lambda (sec) (args sec 'corners))
                                 (module-sections m1)))))
    (list
     (cons "dof" (cdr (assq 'dof a)))
     (cons "points"
           (list->vector
            (map (lambda (p)
                   (list (cons "id" (car p)) (cons "x" (cadr p))
                         (cons "y" (caddr p))
                         (cons "solid" (and (memv (car p) solid) #t))
                   ;; An object's origin and handles: held by it, never shown.
                   (cons "hidden" (and (memv (car p) hidden) #t))))
                 points)))
     (cons "rings" (list->vector (map list->vector rings)))
     (cons "objects"
           (list->vector
            (map (lambda (o) (list (cons "id" (object-id o))
                                   (cons "ends" (list->vector (map car (object-end-points o))))))
                 (sketch-objects m1))))
     ;; Track pieces, by their ends, for grades; and where heights are set,
     ;; the height found at every point of track.
     (cons "pieces"
           (list->vector
            (map (lambda (p) (list (cons "tag" (symbol->string (car p))) (cons "id" (cadr p))
                                   (cons "a" (caddr p)) (cons "b" (cadddr p))
                                   (cons "length" (list-ref p 4))))
                 (track-piece-ends m1))))
     (cons "heights"
           (if (or (venue? m1) (null? (keep (lambda (c) (and (known-constraint? c)
                                                              (height-kind? (constraint-kind c))))
                                            cs)))
               (vector)
               (list->vector
                (map (lambda (h) (list (cons "pt" (car h)) (cons "h" (cdr h))))
                     (track-heights m1)))))
     (cons "leads"
           (leads-view m1))
     (cons "lines"
           (list->vector
            (map (lambda (l)
                   (list (cons "id" (car l)) (cons "a" (cadr l))
                         (cons "b" (caddr l)) (cons "track" (track-line? l))
                         (cons "kind" (symbol->string (line-kind l)))
                         (cons "boundary" (boundary-line? l))
                         (cons "colour" (if (drawing-line? l) (or (shape-colour-of (cdddr l)) "#404040") 'null))
                         (cons "width" (or (and (drawing-line? l) (shape-width-of (cdddr l))) 0))
                         (cons "open" (and (member (cons 'line (car l)) open) #t))))
                 (sketch-lines m1))))
     (cons "arcs"
           (list->vector
            (map (lambda (a)
                   (list (cons "id" (car a)) (cons "c" (cadr a))
                         (cons "a" (caddr a)) (cons "b" (cadddr a))
                         (cons "track" (track-arc? a))
                         (cons "kind" (symbol->string (arc-kind a)))
                         (cons "boundary" (boundary-arc? a))
                         (cons "colour" (if (drawing-arc? a) (or (shape-colour-of (cddddr a)) "#404040") 'null))
                         (cons "width" (or (and (drawing-arc? a) (shape-width-of (cddddr a))) 0))
                         (cons "open" (and (member (cons 'arc (car a)) open) #t))))
                 (sketch-arcs m1))))
     ;; Circles: centre c, through point p.
     (cons "circles"
           (list->vector
            (map (lambda (c)
                   (list (cons "id" (car c)) (cons "c" (cadr c)) (cons "p" (caddr c))
                         (cons "kind" (symbol->string (circle-kind c)))
                         (cons "colour" (if (drawing-circle? c) (or (shape-colour-of (cdddr c)) "#404040") 'null))
                         (cons "width" (or (and (drawing-circle? c) (shape-width-of (cdddr c))) 0))))
                 (sketch-circles m1))))
     ;; Areas filled, each following the drawing lines round it; outline
     ;; null where they no longer close it.
     (cons "fills"
           (fills-view m1))
     (cons "constraints"
           (list->vector
            (map (lambda (c)
                   (let ((known (known-constraint? c)))
                     (list (cons "id" (constraint-id c))
                           (cons "kind" (symbol->string (constraint-kind c)))
                           (cons "points"
                                 (if known
                                     (list->vector (constraint-points c))
                                     (vector)))
                           (cons "value"
                                 (if (and known
                                          (dimension-kind? (constraint-kind c)))
                                     (constraint-value c)
                                     'null))
                           (cons "driven" (driven? c))
                           (cons "shown"
                                 (if (and known (eq? (constraint-kind c) 'angle))
                                     (angle-shown m1 c)
                                     'null)))))
                 cs))))))

(define (joints-view m)
  (list->vector
   (map (lambda (j)
          (let ((l (args j 'line)))
            (append
             (list (cons "a" (car (args j 'sections)))
                   (cons "b" (cadr (args j 'sections)))
                   (cons "separable" (eq? (value j 'separable #f) #t)))
             (if (and (list? l) (>= (length l) 2))
                 (list (cons "line" (list->vector (concat l))))
                 '()))))
        (entries m 'joint))))

(define (all-items m)
  (concat
         (map (lambda (sec)
                (keep (lambda (x) (and (pair? x) (entry* x 'id))) (cdr sec)))
              (module-sections m))))

(define (entry* x key) (and (list? x) (entry x key)))

(define (polys-view items)
  (list->vector
   (concat
          (map (lambda (item)
                 (map (lambda (p)
                        (list (cons "k" (symbol->string (car p)))
                              (cons "id" (cadr p))
                              (cons "sk" (if (entry* item 'sketch)
                                             (symbol->string (car (args item 'sketch)))
                                             'null))
                              (cons "p" (flat-points (cdddr p)))
                              ;; A library shape's colour, and whether filled.
                              (cons "col" (if (caddr p) (car (caddr p)) 'null))
                              (cons "fill" (and (caddr p) (cadr (caddr p)) #t))
                              ;; Its width in inches, drawn to scale, or 0.
                              (cons "w" (or (and (caddr p) (pair? (cddr (caddr p))) (caddr (caddr p))) 0))
                              ;; What it is, and a curve's centre, so that
                              ;; scale track can be drawn truly round.
                              (cons "item" (symbol->string (car item)))
                              ;; The sketch entry's id, which the parts of a
                              ;; track cut at a joint share.
                              (cons "skid" (if (and (entry* item 'sketch) (pair? (cdr (args item 'sketch))))
                                               (cadr (args item 'sketch))
                                               'null))
                              (cons "c" (if (and (eq? (car item) 'curve)
                                                 (pair? (args item 'center)))
                                            (list->vector (args item 'center))
                                            'null))))
                      ;; Imported turnouts and Bezier track have curves the
                      ;; UI cannot redraw from a centre, so they come finely.
                      (if (memq (car item) '(turnout bezier))
                          (parameterize ((chord-degrees 1.0) (bezier-steps 64))
                            (item-polylines item #t))
                          (item-polylines item #t))))
               items))))

;; Track dimensions in inches at the module's scale: gauge, and rail head, tie
;; length, width and spacing from typical North American practice.
(define (track-scale-view m)
  (let ((r (scale-ratio m)))
    (list (cons "gauge" (scale-gauge m))
          (cons "rail" (/ 3.0 r))
          (cons "tieLength" (/ 102.0 r))
          (cons "tieWidth" (/ 9.0 r))
          (cons "tieSpacing" (/ 19.5 r))
          ;; Frog and guard rail flangeways are what models are built to,
          ;; not scaled down: about NMRA's figures.
          (cons "flangeway" (flangeway m))
          ;; Guard and wing rails after NMRA RP-13.5 to 13.8, their N scale
          ;; figures in scale inches (HO's come out close): a guard rail's
          ;; parallel part, for frogs #4 to #7 and from #8, and how far it
          ;; runs past the frog point; wing rails past the point for frogs
          ;; #4 to #10; and the flare at their ends.
          (cons "guard" (/ 50.0 r))
          (cons "guardLong" (/ 70.0 r))
          (cons "guardPast" (/ 5.0 r))
          (cons "wings" (list->vector (map (lambda (w) (/ w r)) '(40.0 45.0 50.0 55.0 65.0 72.5 80.0))))
          (cons "flare" (/ 30.0 r)))))

(define (flangeway m)
  (let ((s (value m 'scale "N")))
    (cond ((member s '("N" "n")) 0.035)
          ((member s '("HO" "ho" "OO" "oo")) 0.050)
          (else (* 0.08 (scale-gauge m))))))

(define (texts-view items)
  (list->vector
   (concat
          (map (lambda (item)
                 (map (lambda (t)
                        (list (cons "x" (car t)) (cons "y" (cadr t))
                              (cons "s" (caddr t)) (cons "t" (cadddr t))
                              (cons "a" (list-ref t 4))))
                      ;; The labels' own text is drawn from the labels.
                      (if (drawing-item? item) '() (item-texts item))))
               items))))

(define (plates-view m)
  (list->vector
   (map (lambda (e)
          (list (cons "name" (value e 'name))
                (cons "section" (value e 'section))
                (cons "x" (car (args e 'pos)))
                (cons "y" (cadr (args e 'pos)))
                (cons "angle" (value e 'angle))
                (cons "proposed" (and (entry e 'proposed) #t))
                (cons "tracks"
                      (list->vector (map cadr (entries e 'track))))
                (cons "edge" (plate-edge m e))
                (cons "inSketch" (and (entry e 'point) #t))
                (cons "atMiddle" (plate-midpoint? m e))
                (cons "offset" (let ((c (plate-offset-of m e)))
                                 (if c
                                     (list (cons "id" (constraint-id c))
                                           (cons "value" (constraint-value c)))
                                     #f)))))
        (module-endplates m))))

;; The outline edge an endplate stands on, as x0 y0 x1 y1, or #f if it stands
;; on none.
(define (plate-edge m e)
  (let* ((f (keep (lambda (s) (equal? (value s 'name) (value e 'section)))
                  (module-sections m)))
         (o (if (pair? f) (section-polygon (entry m 'sketch) (car f)) '()))
         (pos (args e 'pos))
         (edge (and (>= (length o) 2) (nearest-edge o pos))))
    (if (and edge (< (segment-distance pos (car edge) (cadr edge)) 0.25))
        (list->vector (append (car edge) (cadr edge)))
        #f)))

(define (ends-view m)
  (list->vector
   (map (lambda (o)
          (list (cons "id" (car o)) (cons "end" (cadr o))
                (cons "x" (car (caddr o))) (cons "y" (cadr (caddr o)))
                (cons "angle" (cadddr o))
                (cons "radius" (end-radius m (car o) (cadr o)))
                (cons "kind" (symbol->string (list-ref o 4)))
                (cons "sk" (and (entry (find-track m (car o)) 'sketch) #t))))
        (open-ends m))))

;; Signed as set-cornu-end takes it: positive curves left, looking out.
(define (end-radius m id index)
  (let* ((e (list-ref (entries (find-track m id) 'end) index))
         (r (value e 'radius 0.0)))
    (if (= r 0.0)
        0
        (let* ((p (args e 'pos)) (c (args e 'center))
               (h (end-travel e))
               (cross (- (* (car h) (- (cadr c) (cadr p)))
                         (* (cadr h) (- (car c) (car p))))))
          (if (< cross 0.0) (- r) r)))))

;; Turnouts and crossings found in the track, for the driven labels.
(define (junctions-view m)
  (let ((overs (track-crossovers m)))
  (list->vector
   (map (lambda (j)
          (if (eq? (car j) 'turnout)
              (list (cons "kind" "turnout")
                    (cons "px" (car (cadr j))) (cons "py" (cadr (cadr j)))
                    (cons "x" (car (caddr j))) (cons "y" (cadr (caddr j)))
                    (cons "angle" (cadddr j)) (cons "number" (list-ref j 4)))
              (let ((over (find-crossover overs (cadr j))))
                (list (cons "kind" "crossing")
                      (cons "x" (car (cadr j))) (cons "y" (cadr (cadr j)))
                      (cons "angle" (caddr j))
                      ;; Track passing over track: railhead over railhead,
                      ;; and which piece is on top, by its sketch entry.
                      (cons "over" (if over (cadr over) #f))
                      (cons "upper" (let ((p (and over (list-ref over 5))))
                                      (if (and p (memq (cadr p) '(line arc cornu object)))
                                          (list (cons "tag" (symbol->string (cadr p)))
                                                (cons "id" (caddr p)))
                                          #f)))))))
        (track-junctions m)))))

(define (find-crossover overs at)
  (let loop ((l overs))
    (cond ((null? l) #f)
          ((< (dist (car (car l)) at) 1e-6) (car l))
          (else (loop (cdr l))))))

;; The clearance NMRA asks under a bridge, from the railhead below to the
;; bridge's underside: RP-7.1's H for N scale, Modern era (23 ft).
(define overhead-clearance 1.73)

(define (keep-true f l) (keep (lambda (x) x) (map f l)))

(define (round-in v) (/ (round (* 100.0 v)) 100.0))

;; Track passing over track with less room below than NMRA asks, the bridge
;; taken as deep as the module says, or where the upper track is a placed
;; part that says how deep it is, as deep as that.
(define (clearance-issues m)
  (if (or (venue? m) (not (entry m 'sketch)))
      '()
      (keep-true
       (lambda (o)
         (let* ((own (crossover-part-depth m o))
                (depth (or own (bridge-depth m)))
                (under (- (cadr o) depth)))
           (and (< under (- overhead-clearance 1e-6))
                (list 'issue "Clearance"
                      (sprintf "Track passes over track here with ~a in below the bridge; NMRA asks for ~a in (rails ~a in apart, the bridge taken as ~a in deep~a)"
                               (round-in (max 0.0 under)) overhead-clearance (round-in (cadr o)) (round-in depth)
                               (if own ", as its part says" ""))
                      (list (cons 'points (list (car o))))))))
       (track-crossovers m))))

;; The bridge depth a placed part carrying the upper track gives, or #f.
(define (crossover-part-depth m o)
  (let ((p (list-ref o 5)))
    (and (object-piece? p)
         (let ((v (value (find-object m (caddr p)) 'bridge-depth #f)))
           (and (number? v) (>= v 0) (exact->inexact v))))))

(define (issues-view m)
  (list->vector
   (map (lambda (i)
          (list (cons "level" (symbol->string (car i)))
                (cons "where" (cadr i))
                (cons "text" (caddr i))
                (cons "marks" (marks-view (if (> (length i) 3)
                                              (cadddr i)
                                              (marks-of-place m (cadr i)))))))
        (append (edge-issues m) (height-issues m) (clearance-issues m)
                (if (or (venue? m) (part? m)) '() (module-issues m))))))

;; Heights and grades set that cannot all hold, marked at their points.
(define (height-issues m)
  (let ((ids (if (venue? m) '() (height-conflicts m))))
    (if (null? ids)
        '()
        (let* ((pts (if (entry m 'sketch) (entries (entry m 'sketch) 'point) '()))
               (cs (keep (lambda (c) (memv (constraint-id c) ids))
                         (entries (entry m 'sketch) 'constraint)))
               (at (mapcat (lambda (c)
                                  (mapcat (lambda (p)
                                                 (let ((f (assv p (map cdr pts))))
                                                   (if f (list (cdr f)) '())))
                                               (constraint-points c)))
                                cs)))
          (list (list 'note "Heights"
                      (if (= (length cs) 1)
                          "A height or grade set cannot be met with the others"
                          (sprintf "~a heights and grades set cannot all be met" (length cs)))
                      (list (cons 'points at))))))))

;; Where an issue is, for the window to show it: an alist of (lines ids),
;; (arcs ids), (tracks ids), (plates names), (sections names) and
;; (points (x y) ...). The edge checks say exactly; the standards checks name
;; a place, which is found here.
(define (marks-of-place m where)
  (let ((after (lambda (prefix)
                 (and (>= (string-length where) (string-length prefix))
                      (string=? (substring where 0 (string-length prefix)) prefix)
                      (substring where (string-length prefix))))))
    (cond ((after "Endplate ") => (lambda (name) (list (list 'plates name))))
          ((after "Track ") => (lambda (id) (let ((n (string->number id)))
                                              (if n (list (list 'tracks n)) '()))))
          ((pair? (keep (lambda (s) (equal? (value s 'name) where)) (module-sections m)))
           (list (list 'sections where)))
          (else '()))))

(define (marks-view marks)
  (map (lambda (k)
         (cons (symbol->string (car k))
               (list->vector
                (if (eq? (car k) 'points)
                    (map list->vector (cdr k))
                    (cdr k)))))
       marks))

;; Joins the lists f makes of each of l.

;; Edges as (tag . id) to marks.
(define (edge-marks edges)
  (let ((of (lambda (tag) (map cdr (keep (lambda (e) (eq? (car e) tag)) edges)))))
    (list (cons 'lines (of 'line)) (cons 'arcs (of 'arc)))))

;; Benchwork still being drawn: worth noticing, nothing more.
(define (edge-issues m)
  (let ((open (open-edges m))
        (crossings (crossing-edges m)))
    (append
     ;; One with no edges at all is noted by the standards checks already.
     (map (lambda (s) (list 'note (value s 'name) "Its edges no longer close a loop"
                            (list (list 'sections (value s 'name)))))
          (keep (lambda (s) (and (entry s 'open) (pair? (args s 'corners))))
                (module-sections m)))
     (if (pair? open)
         (list (list 'note "Edges"
                     (if (= (length open) 1)
                         "One edge does not close off an area"
                         (sprintf "~a edges do not close off an area" (length open)))
                     (edge-marks open)))
         '())
     (if (pair? crossings)
         (list (list 'note "Edges"
                     (if (= (length crossings) 1)
                         "Two edges cross with no corner where they meet"
                         (sprintf "~a places where edges cross with no corner" (length crossings)))
                     (append (edge-marks (mapcat (lambda (c) (list (car c) (cadr c))) crossings))
                             (list (cons 'points (map caddr crossings))))))
         '())
     (let ((doubled (doubled-lines m)))
       (if (null? doubled)
           '()
           (list (list 'note "Sketch"
                       (if (null? (cdr doubled))
                           (let ((d (car doubled)))
                             (sprintf "~a ~a and ~a lie on top of each other"
                                      (if (eq? (car d) 'line) "Lines" "Arcs")
                                      (cadr d) (caddr d)))
                           (sprintf "~a pairs of lines or arcs lie on top of each other"
                                    (length doubled)))
                       (edge-marks (mapcat (lambda (d) (list (cons (car d) (cadr d))
                                                             (cons (car d) (caddr d))))
                                           doubled))))))
     (let ((broken (keep (lambda (f) (not (caddr f))) (fill-shapes m))))
       (if (null? broken)
           '()
           (list (list 'note "Drawing"
                       (if (null? (cdr broken))
                           "A filled area is no longer closed off by drawing lines"
                           (sprintf "~a filled areas are no longer closed off by drawing lines" (length broken)))
                       '()))))
     (let ((stacked (stacked-tracks m)))
       (if (pair? stacked)
           (list (list 'note "Track"
                       (if (= (length stacked) 1)
                           "Two tracks lie on top of each other"
                           (sprintf "~a pairs of tracks lie on top of each other" (length stacked)))
                       (list (cons 'tracks (mapcat (lambda (x) (list (car x) (cadr x))) stacked))
                             (cons 'points (map caddr stacked)))))
           '())))))

(define (session-view s)
  (let ((d (require-doc s)))
    (cond ((layout? d) (layout-view s))
          ((venue? d) (venue-view s))
          ((part? d) (part-view s))
          (else (module-view s)))))

;;; --- parts ------------------------------------------------------------------

(define (part-ends-view ends)
  (list->vector
   (map (lambda (e) (list (cons "x" (car (car e))) (cons "y" (cadr (car e)))
                          (cons "angle" (cadr e))))
        ends)))

;; The open ends of sketch track, by point, and the heading out of each.
(define (leads-view m)
  (list->vector
   (map (lambda (l) (list (cons "pt" (car l)) (cons "angle" (cadr l)))) (track-leads m))))

(define (fills-view m)
  (list->vector
   (map (lambda (f)
          (list (cons "id" (car f)) (cons "colour" (cadr f))
                (cons "outline" (if (caddr f) (flat-points (caddr f)) 'null))))
        (fill-shapes m))))

;; Shaped as a module's view, so that the drawing and its tools serve both; a
;; part has no edges, sections or endplates. Its ends and routes are found
;; from its track, as the object it is saved as has them.
(define (part-view s)
  (let* ((p (ensure-sketch (session-doc s)))
         (items (all-items p))
         (ends (part-ends p))
         (routes (part-routes p)))
    (list
     (cons "kind" "part")
     (cons "name" (value p 'name))
     (cons "maker" (value p 'maker ""))
     (cons "number" (value p 'number ""))
     ;; How deep it is under its railhead, if it is a bridge.
     (cons "bridgeDepth" (let ((v (value p 'bridge-depth #f))) (if (number? v) v 'null)))
     (cons "group" (value p 'group ""))
     (cons "scale" (value p 'scale))
     (cons "file" (if (session-path s) (pathname-strip-directory (session-path s)) ""))
     (cons "path" (or (session-edited s) ""))
     (cons "dirty" (session-dirty? s))
     (cons "onDisk" (and (session-path s) #t))
     (cons "canUndo" (pair? (session-undo s)))
     (cons "canRedo" (pair? (session-redo s)))
     (cons "sections" (vector))
     (cons "joints" (vector))
     (cons "sketch" (sketch-view p))
     (cons "polys" (polys-view items))
     (cons "texts" (texts-view items))
     (cons "endplates" (vector))
     (cons "openEnds" (ends-view p))
     (cons "junctions" (junctions-view p))
     (cons "trackScale" (track-scale-view p))
     (cons "labels" (labels-view p))
     (cons "partEnds" (part-ends-view ends))
     (cons "routes"
           (list->vector
            (map (lambda (r name) (list (cons "name" name) (cons "from" (car r)) (cons "to" (cadr r))
                                   (cons "tracks" (list->vector
                                                   (map (lambda (i) (value (list-ref (part-track p) i) 'id))
                                                        (cddr r))))))
                 routes (part-route-names p))))
     (cons "issues" (issues-view p)))))

(define (part-track p)
  (keep (lambda (x) (and (pair? x) (memq (car x) '(straight curve cornu)) (entry x 'sketch)))
        (cdar (entries p 'section))))

;; Commands only a part has, or #f if op is not one.
(define (part-command! s op args)
  (cond
   ((string=? op "new-part")
    (session-new-part! s (arg args 0) (if (> (length args) 1) (arg args 1) "N"))
    #t)
   ((string=? op "set-part-text")
    (let ((d (require-doc s)))
      (unless (part? d) (rj-error "that needs a part"))
      (commit! s (set-part-text d (string->symbol (arg args 0)) (arg args 1))))
    #t)
   ;; A part's bridge depth: a number, or #f for a part that is no bridge.
   ((string=? op "set-part-bridge-depth")
    (let ((d (require-doc s)) (v (arg args 0)))
      (unless (part? d) (rj-error "that needs a part"))
      (commit! s (set-bridge-depth d (and (number? v) v))))
    #t)
   (else #f)))

;; The parts in a parts file, for choosing one to open.
(define (parts-in path)
  (list (cons "ok" #t)
        (cons "parts"
              (list->vector
               (map (lambda (x)
                      (list (cons "title" (string-intersperse (keep (lambda (t) (not (string=? t ""))) (car x)) " "))
                            (cons "group" (or (cadr x) ""))))
                    (parts-file-titles (file-path path)))))))

;;; --- venues ---------------------------------------------------------------

;; Shaped as a module's view, so that the drawing and its tools serve both; a
;; venue has no track, endplates or standard. Its areas are its sections.
(define (venue-view s)
  (let ((v (ensure-sketch (session-doc s))))
    (list
     (cons "kind" "venue")
     (cons "id" (value v 'id))
     (cons "name" (value v 'name))
     (cons "units" (symbol->string (value v 'display-units 'feet)))
     (cons "revision" (value v 'revision))
     (cons "path" (or (session-edited s) ""))
     (cons "dirty" (session-dirty? s))
     (cons "onDisk" (and (session-path s) #t))
     (cons "canUndo" (pair? (session-undo s)))
     (cons "canRedo" (pair? (session-redo s)))
     (cons "sections" (sections-view v))
     (cons "areas" (areas-view v))
     (cons "labels" (labels-view v))
     (cons "joints" (vector))
     (cons "sketch" (sketch-view v))
     (cons "polys" (vector))
     (cons "texts" (vector))
     (cons "endplates" (vector))
     (cons "openEnds" (vector))
     (cons "junctions" (vector))
     (cons "trackScale" (track-scale-view v))
     (cons "issues" (issues-view v)))))

(define (areas-view v)
  (list->vector
   (map (lambda (a)
          (list (cons "name" (car a))
                (cons "outline" (flat-points (cadr a)))
                (cons "obstruction" (and (caddr a) #t))))
        (venue-areas v))))

(define (labels-view v)
  (list->vector
   (map (lambda (lab)
          (list (cons "text" (value lab 'text))
                (cons "x" (car (args lab 'pos)))
                (cons "y" (cadr (args lab 'pos)))
                (cons "size" (value lab 'size default-label-size))
                (cons "angle" (value lab 'angle 0.0))
                (cons "colour" (value lab 'colour 'null))))
        (venue-labels v))))

(define (require-venue s)
  (let ((d (require-doc s)))
    (unless (venue? d) (rj-error "that needs a venue"))
    d))

;; Labels are a venue's, and a module's or part's drawing too, mirrored with
;; the rest of it.
;; A venue's labels are a foot high to start; a module's or part's an inch.
(define (label-size d) (if (venue? d) default-label-size 1.0))

(define (require-labelled s)
  (let ((d (require-doc s)))
    (when (layout? d) (rj-error "a layout has no labels of its own"))
    d))
(define (commit-labels! s d)
  (commit! s (if (venue? d) d (sync-outlines d))))

;; Commands only a venue has, or #f if op is not one.
(define (venue-command! s op args)
  (let ((v (lambda () (require-venue s)))
        (l (lambda () (require-labelled s))))
    (cond
     ((string=? op "set-venue-name")
      (when (string=? (arg args 0) "") (rj-error "a venue needs a name"))
      (commit! s (set-entry (v) 'name (arg args 0))) #t)
     ((string=? op "set-venue-units")
      (commit! s (set-display-units (v) (string->symbol (arg args 0)))) #t)
     ((string=? op "add-label")
      ;; Its size, else the usual; and, but in a venue, its colour.
      (let* ((d (add-label (l) (arg args 0) (inexact (arg args 1)) (inexact (arg args 2))
                           (if (and (> (length args) 3) (number? (arg args 3))) (inexact (arg args 3)) (label-size (l)))))
             (colour (and (> (length args) 4) (string? (arg args 4)) (arg args 4))))
        (commit-labels! s (if colour (set-colour d (list (list 'label (- (length (entries d 'label)) 1))) colour) d)))
      #t)
     ((string=? op "move-label")
      (commit-labels! s (move-label (l) (arg args 0) (inexact (arg args 1)) (inexact (arg args 2)))) #t)
     ((string=? op "set-label-text")
      (commit-labels! s (set-label-text (l) (arg args 0) (arg args 1))) #t)
     ((string=? op "set-label-size")
      (commit-labels! s (set-label-size (l) (arg args 0) (inexact (arg args 1)))) #t)
     ((string=? op "delete-label")
      (commit-labels! s (delete-label (l) (arg args 0))) #t)
     ;; Labels numbered, turned by degrees anticlockwise, or moved.
     ((string=? op "rotate-labels")
      (commit! s (rotate-labels (l) (as-list (arg args 0)) (inexact (arg args 1)))) #t)
     ;; Moved, and by M turned on the way too, as one step.
     ((string=? op "move-labels")
      (let* ((ids (as-list (arg args 0)))
             (d (move-labels (l) ids (inexact (arg args 1)) (inexact (arg args 2))))
             (turn (if (> (length args) 3) (inexact (arg args 3)) 0.0)))
        (commit! s (if (= turn 0.0) d (rotate-labels d ids turn))))
      #t)
     (else #f))))

;;; --- layouts --------------------------------------------------------------

;; Each embedded module once, in its own coordinates, and each place as a
;; transform of one, so a drag moves a few numbers rather than every line.
(define (layout-view s)
  (let ((l (session-doc s)))
    (list
     (cons "kind" "layout")
     (cons "name" (value l 'name ""))
     (cons "path" (or (session-edited s) ""))
     (cons "dirty" (session-dirty? s))
     (cons "onDisk" (and (session-path s) #t))
     (cons "canUndo" (pair? (session-undo s)))
     (cons "canRedo" (pair? (session-redo s)))
     ;; Sent only when they change, as adding or removing does, since a large
     ;; layout's modules take longer to send than everything else.
;; Each module placed whole, and each piece placed, under its place-key.
     (cons "modules" (let* ((shown (shown-modules l))
                            (keys (map car shown)))
                       (if (equal? keys (session-sent s))
                           'null
                           (begin (session-sent-set! s keys)
                                  (list->vector (map (lambda (k) (embedded-view (cdr k) (car k)))
                                                     shown))))))
     (cons "places"
           (list->vector
            (map (lambda (p)
                   (list (cons "instance" (value p 'instance))
                         (cons "key" (place-key p))
                         (cons "group" (place-group p))
                         (cons "x" (car (args p 'pos)))
                         (cons "y" (cadr (args p 'pos)))
                         (cons "angle" (value p 'angle))))
                 (layout-places l))))
     (cons "connections"
           (list->vector
            (map (lambda (c) (list->vector (append (args c 'from) (args c 'to))))
                 (layout-connections l))))
     ;; Pieces of separable modules taken out, which can be brought back.
     (cons "leftOut"
           (list->vector
            (concat
                   (map (lambda (g)
                          (map (lambda (piece) (list (cons "group" (car g)) (cons "sections" (list->vector piece))))
                               (caddr g)))
                        (left-out-pieces l)))))
     (cons "venue" (let ((v (layout-venue l))) (if v (venue-drawing v) 'null)))
     (cons "drawnBy" (value l 'drawn-by ""))
     (cons "paper" (symbol->string (value l 'paper 'letter)))
     (cons "printCrop" (eq? (value l 'print-crop #f) #t))
     (cons "papers" (list->vector (map (lambda (p) (list (cons "key" (symbol->string (car p)))
                                                          (cons "name" (cadddr p))))
                                       paper-sizes)))
     (cons "aisle" (layout-aisle l))
     (cons "units" (symbol->string (layout-units l)))
     (cons "checks" (layout-checks-view l))
     (cons "pinches" (list->vector
                      (map (lambda (p) (list->vector (append (cadr p) (caddr p) (list (car p)))))
                           (layout-pinches l))))
     (cons "figures" (list->vector (map list->vector (layout-figures l))))
     (cons "inventory" (list->vector
                        (map (lambda (o)
                               (list (cons "owner" (car o))
                                     (cons "modules" (list->vector (map list->vector (cdr o))))))
                             (layout-inventory l))))
     (cons "block" (let ((b (data-block l (layout-date s))))
                     (list (cons "title" (car b))
                           (cons "rows" (list->vector (map list->vector (cdr b))))))))))

;; A layout's checks as the window takes them: marks as plain lists.
(define (layout-checks-view l)
  (list->vector
   (map (lambda (i)
          (list (cons "level" (symbol->string (car i)))
                (cons "where" (cadr i))
                (cons "text" (caddr i))
                (cons "marks"
                      (map (lambda (k)
                             (cons (symbol->string (car k))
                                   (list->vector
                                    (map (lambda (x)
                                           (cond ((not (pair? x)) x)
                                                 ((eq? (car k) 'polys) (flat-points x))
                                                 (else (list->vector x))))
                                         (cdr k)))))
                           (cadddr i)))))
        (layout-checks l))))

;; The date a layout shows: its file's, or today's while it has changes not
;; yet saved, as 2026-12-16.
(define (layout-date s)
  (let* ((path (session-path s))
         (t (seconds->local-time
             (if (and path (not (session-dirty? s)) (file-exists? path))
                 (file-modification-time path)
                 (current-seconds)))))
    (sprintf "~a-~a-~a" (+ 1900 (vector-ref t 5))
             (two (+ 1 (vector-ref t 4))) (two (vector-ref t 3)))))

(define (two n) (if (< n 10) (sprintf "0~a" n) (number->string n)))

;; A layout entry set, or removed when val is #f. A new one goes after the name,
;; and after drawn-by, paper and aisle, in that order, where it reads best.
(define (set-layout-entry l key val)
  (cond ((not val) (remove-entries l key))
        ((entry l key) (set-entry l key val))
        (else
         (let* ((before (let loop ((k '(name drawn-by paper print-crop aisle)))
                          (if (eq? (car k) key) '() (cons (car k) (loop (cdr k))))))
                (head? (lambda (x) (and (pair? x) (memq (car x) before))))
                (last (let loop ((n (cdr l)) (i 1) (at 1))
                        (cond ((null? n) at)
                              ((head? (car n)) (loop (cdr n) (+ i 1) (+ i 1)))
                              (else (loop (cdr n) (+ i 1) at))))))
           (let loop ((n l) (i 0))
             (if (= i last)
                 (cons (list key val) n)
                 (cons (car n) (loop (cdr n) (+ i 1)))))))))

;; What a layout shows of its venue: its areas filled, walls and other lines,
;; and labels.
(define (venue-drawing v)
  (list (cons "name" (value v 'name))
        (cons "units" (symbol->string (value v 'display-units 'feet)))
        (cons "areas" (areas-view v))
        (cons "strokes" (list->vector
                         (map (lambda (k)
                                (list (cons "kind" (symbol->string (car k)))
                                      (cons "p" (flat-points (cadr k)))))
                              (venue-strokes v))))
        (cons "labels" (labels-view v))))

(define (module-key id revision) (sprintf "~a/~a" id revision))

;; (key . module) for every module and piece the places show, each once.
(define (shown-modules l)
  (let loop ((ps (layout-places l)) (out '()))
    (if (null? ps)
        (reverse out)
        (let ((k (place-key (car ps))) (m (placed-module l (car ps))))
          (loop (cdr ps) (if (or (not m) (assoc k out)) out (cons (cons k m) out)))))))

(define (embedded-view m #!optional key)
  (let ((sk (entry m 'sketch)))
    (list
     (cons "key" (or key (module-key (module-id m) (module-revision m))))
     (cons "name" (or (module-name m) ""))
     (cons "owner" (value m 'owner ""))
     (cons "mss" (let ((v (value m 'mss #f))) (if v (symbol->string v) "")))
     (cons "power" (eq? (value m 'needs-power #f) #t))
     (cons "sections"
           (list->vector
            (map (lambda (sec)
                   (list (cons "name" (value sec 'name))
                         (cons "outline" (flat-points (section-polygon sk sec)))
                         (cons "holes" (list->vector (map flat-points (section-holes sk sec))))))
                 (module-sections m))))
     (cons "tracks"
           (list->vector
            (mapcat (lambda (item)
                       (map (lambda (p) (flat-points (cddr p)))
                            (keep (lambda (p) (eq? (car p) 't)) (item-polylines item))))
                     (all-items m))))
     ;; Structures, such as buildings, placed here or in XTrackCAD from a
     ;; library, in their colours: what a layout shows of a module besides
     ;; its track. A drawing that names its part is one, and so are the
     ;; drawings of a part placed with track, a bridge's girders say.
     (cons "structures"
           (list->vector
            (mapcat (lambda (item)
                       (map (lambda (p)
                              (list (cons "p" (flat-points (cdddr p)))
                                    (cons "col" (if (caddr p) (car (caddr p)) 'null))
                                    (cons "fill" (and (caddr p) (cadr (caddr p)) #t))
                                    (cons "w" (or (and (caddr p) (pair? (cddr (caddr p))) (caddr (caddr p))) 0))))
                            (shown-shapes item)))
                     (all-items m))))
     ;; Labels, placed in the module, with their height in inches.
     (cons "labels"
           (list->vector
            (map (lambda (l)
                   (list (cons "x" (car (args l 'pos))) (cons "y" (cadr (args l 'pos)))
                         (cons "size" (value l 'size 1.0)) (cons "text" (value l 'text ""))
                         (cons "angle" (value l 'angle 0.0)) (cons "colour" (value l 'colour 'null))))
                 (entries m 'label))))
     (cons "plates"
           (list->vector
            (map (lambda (e)
                   (list (cons "name" (value e 'name))
                         (cons "x" (car (args e 'pos)))
                         (cons "y" (cadr (args e 'pos)))
                         (cons "angle" (value e 'angle))
                         (cons "tracks" (flat-points (plate-track-points m e)))))
                 (module-endplates m)))))))


;; The modules in these files and folders. A folder gives its module files, not
;; those of folders within it.
(define (modules-from paths)
  (mapcat
   (lambda (p)
     (let ((p (file-path p)))
       (cond ((directory-exists? p)
              (mapcat (lambda (f) (modules-from (list (make-pathname p f))))
                       (sort (keep (lambda (f) (member (path-ending f) '("rjm" "xtc" "xti")))
                                   (directory p))
                             string<?)))
             ((not (file-exists? p)) (rj-error "no file ~a" p))
             (else
              (let ((doc (if (member (path-ending p) '("xtc" "xti"))
                             (let-values (((d r) (import-xtc p))) d)
                             (load-document p))))
                (cond ((layout? doc) (layout-modules doc))
                      ((venue? doc)
                       (rj-error "~a is a venue; Choose venue puts one under the layout" (pathname-strip-directory p)))
                      ((part? doc) (rj-error "~a holds a part, which goes on a module" (pathname-strip-directory p)))
                      (else (list (settled doc)))))))))
   paths))

(define (require-layout s)
  (let ((d (require-doc s)))
    (unless (layout? d) (rj-error "that needs a layout"))
    d))

;; Commands on a layout, or #f if op is not one.
(define (layout-command! s op args)
  (let ((l (lambda () (require-layout s))))
    (cond
     ((string=? op "layout-add")
      (let ((mods (modules-from (as-list (arg args 0)))))
        (when (null? mods) (rj-error "no modules there"))
        ;; Answers the names of those given an id of their own, being
        ;; different from a module there with the same one.
        (let loop ((d (l)) (ms mods) (alike '()))
          (if (null? ms)
              (begin (commit! s d) (reverse alike))
              (loop (car (add-placed d (car ms))) (cdr ms)
                    (if (eq? (layout-admit d (car ms)) (car ms)) alike (cons (module-name (car ms)) alike)))))))
     ((string=? op "layout-move")
      (let* ((ids (as-list (arg args 0)))
             ;; Turned on the way, clockwise about a point, in the same step.
             (turned (if (> (length args) 5)
                         (rotate-places (l) ids (inexact (arg args 4)) (map inexact (as-list (arg args 5))))
                         (l)))
             (moved (move-places turned ids (inexact (arg args 1)) (inexact (arg args 2))))
             (reach (if (> (length args) 3) (inexact (arg args 3)) 0.0)))
        (commit! s (if (> reach 0.0) (car (snap-places moved ids reach)) moved))
        #t))
     ((string=? op "layout-rotate")
      (commit! s (rotate-places (l) (as-list (arg args 0)) (inexact (arg args 1))))
      #t)
     ((string=? op "layout-remove")
      (commit! s (remove-places (l) (as-list (arg args 0))))
      #t)
     ;; A left-out piece of a separable module, placed again joined to the
     ;; rest of it; answers its instance.
     ((string=? op "layout-restore-piece")
      (let ((r (restore-piece (l) (arg args 0) (as-list (arg args 1)))))
        (commit! s (car r))
        (cdr r)))
     ;; A venue's file, or "" for none. The layout keeps a copy.
     ((string=? op "layout-venue")
      (let ((p (arg args 0)))
        (if (string=? p "")
            (commit! s (layout-set-venue (l) #f))
            (let ((doc (load-document (file-path p))))
              (unless (venue? doc) (rj-error "~a is not a venue" p))
              (commit! s (layout-set-venue (l) doc)))))
      #t)
     ((string=? op "set-drawn-by")
      (let ((t (arg args 0)))
        (commit! s (set-layout-entry (l) 'drawn-by (if (string=? t "") #f t))))
      #t)
     ((string=? op "set-paper")
      (let ((p (string->symbol (arg args 0))))
        (unless (assq p paper-sizes) (rj-error "no paper size ~a" (arg args 0)))
        (commit! s (set-layout-entry (l) 'paper (if (eq? p 'letter) #f p))))
      #t)
     ;; Printed with just the modules, or the whole room (the default).
     ((string=? op "set-print-crop")
      (commit! s (set-layout-entry (l) 'print-crop (and (eq? (arg args 0) #t) #t)))
      #t)
     ;; Inches; the default width takes the entry away.
     ((string=? op "set-aisle")
      (let ((w (inexact (arg args 0))))
        (unless (> w 0.0) (rj-error "an aisle needs some width"))
        (commit! s (set-layout-entry (l) 'aisle (if (= w default-aisle) #f w))))
      #t)
     ((string=? op "set-layout-name")
      (when (string=? (arg args 0) "") (rj-error "a layout needs a name"))
      (commit! s (set-entry (l) 'name (arg args 0)))
      #t)
     (else #f))))

(define (module-view s)
  ;; Viewing gives an older module a sketch for display; only an edit keeps it.
  (let* ((m (ensure-sketch (require-doc s)))
         (items (all-items m)))
    (list
     (cons "kind" "module")
     (cons "id" (module-id m))
     (cons "name" (module-name m))
     (cons "owner" (value m 'owner ""))
     (cons "subtitle" (value m 'subtitle ""))
     (cons "scale" (value m 'scale ""))
     (cons "standard" (symbol->string (value m 'standard)))
     (cons "mss" (let ((v (value m 'mss #f)))
                   (if v (symbol->string v) "")))
     (cons "power" (eq? (value m 'needs-power #f) #t))
     (cons "bridgeDepth" (bridge-depth m))
     (cons "bridgeDepthSet" (number? (value m 'bridge-depth #f)))
     (cons "revision" (module-revision m))
     (cons "path" (or (session-edited s) ""))
     (cons "dirty" (session-dirty? s))
     (cons "onDisk" (and (session-path s) #t))
     (cons "canUndo" (pair? (session-undo s)))
     (cons "canRedo" (pair? (session-redo s)))
     (cons "sections" (sections-view m))
     (cons "joints" (joints-view m))
     (cons "sketch" (sketch-view m))
     (cons "polys" (polys-view items))
     (cons "texts" (texts-view items))
     (cons "endplates" (plates-view m))
     (cons "openEnds" (ends-view m))
     (cons "importedTrack" (length (imported-track m)))
     (cons "junctions" (junctions-view m))
     (cons "trackScale" (track-scale-view m))
     (cons "labels" (labels-view m))
     (cons "issues" (issues-view m)))))

;; A JSON array as a list, however it arrived.
(define (as-list v) (if (vector? v) (vector->list v) v))

;;; --- the library ----------------------------------------------------------
;;;
;;; Objects read from Railjoiner's parts files and XTrackCAD's parameter files,
;;; in the open module's scale, from the folders the settings give. They are
;;; read once per scale and set of folders and kept, as reading them all takes
;;; a moment; parts files that could not be read are told in the panel.

(define library-cache '())

(define (library-dirs)
  (let ((st (read-settings))) (list (parts-dirs st) (xtrackcad-dirs st))))

(define (library-entry s)
  (let* ((key (cons (value (require-doc s) 'scale "N") (library-dirs)))
         (c (assoc key library-cache)))
    (or c
        (let-values (((objs problems) (library-catalogue (cadr key) (caddr key) (car key))))
          (let ((e (list key (list->vector objs) problems)))
            (set! library-cache (cons e library-cache))
            e)))))

(define (library-for s) (cadr (library-entry s)))

(define (library-object s i)
  (let ((v (library-for s)))
    (unless (and (exact-integer? i) (>= i 0) (< i (vector-length v)))
      (rj-error "no library object ~a" i))
    (vector-ref v i)))

(define (library-view s)
  (let ((v (library-for s)))
    (list (cons "ok" #t)
          (cons "dirs" (list->vector (concat (library-dirs))))
          (cons "problems" (list->vector (caddr (library-entry s))))
          (cons "objects"
                (list->vector
                 (let loop ((i 0) (out '()))
                   (if (= i (vector-length v))
                       (reverse out)
                       (let* ((o (vector-ref v i)) (t (args o 'title)))
                         (loop (+ i 1)
                               (cons (list (cons "i" i)
                                           (cons "maker" (if (pair? t) (car t) ""))
                                           (cons "name" (if (> (length t) 1) (cadr t) ""))
                                           (cons "part" (if (> (length t) 2) (caddr t) ""))
                                           (cons "library" (value o 'library ""))
                                           (cons "collection" (value o 'collection ""))
                                           (cons "group" (value o 'group ""))
                                           (cons "kind" (symbol->string (value o 'kind 'track)))
                                           (cons "from" (value o 'from ""))
                                           (cons "ends" (length (entries o 'end))))
                                     out))))))))))

;; An object's shapes and ends in its own coordinates, for showing it under
;; the pointer before it is placed.
(define (library-shapes s req)
  (let* ((o (library-object s (arg req 0)))
         (item (append (list 'turnout (list 'id 0) (list 'origin 0.0 0.0) (list 'angle 0.0))
                       (cdr o))))
    (list (cons "ok" #t)
          (cons "lines"
                (list->vector
                 (map (lambda (p) (list (cons "k" (symbol->string (car p)))
                                        (cons "p" (flat-points (cdddr p)))
                                        (cons "col" (if (caddr p) (car (caddr p)) 'null))
                                        (cons "fill" (and (caddr p) (cadr (caddr p)) #t))))
                      (parameterize ((chord-degrees 1.0)) (item-polylines item #t)))))
          (cons "ends"
                (list->vector
                 (map (lambda (e) (list (cons "x" (car (args e 'pos))) (cons "y" (cadr (args e 'pos)))
                                        (cons "angle" (value e 'angle))))
                      (entries o 'end)))))))

;;; --- commands -------------------------------------------------------------

;; What kind a line or arc is drawn as: an argument "construction", "track" or
;; "edge", or #t for track; missing or #f is construction.
(define (draw-kind args i)
  (if (> (length args) i)
      (let ((v (arg args i)))
        (cond ((eq? v #t) 'track)
              ((string? v) (string->symbol v))
              (else 'construction)))
      'construction))

(define (arg args i)
  (unless (< i (length args)) (rj-error "missing argument ~a" i))
  (list-ref args i))

(define (inexact a) (exact->inexact a))

;; Drawing lines and arcs just made, those m has and was had not, or given as
;; things ((line n) ...), take the colour given as argument i, if any, and the
;; width given as argument i + 1, unless they have a colour already.
(define (coloured was m args i #!optional things)
  (let* ((new? (lambda (tag id there)
                 (if things (member (list tag id) things) (not (assv id there)))))
         (fresh (append (map (lambda (l) (list 'line (car l)))
                             (keep (lambda (l) (and (drawing-line? l) (not (shape-colour-of (cdddr l)))
                                                    (new? 'line (car l) (sketch-lines (ensure-sketch was)))))
                                   (sketch-lines m)))
                        (map (lambda (a) (list 'arc (car a)))
                             (keep (lambda (a) (and (drawing-arc? a) (not (shape-colour-of (cddddr a)))
                                                    (new? 'arc (car a) (sketch-arcs (ensure-sketch was)))))
                                   (sketch-arcs m)))))
         (colour (and (> (length args) i) (string? (arg args i)) (arg args i)))
         (width (width-arg args (+ i 1)))
         (m1 (if (and colour (pair? fresh)) (set-colour m fresh colour) m)))
    (if (and width (> width 0) (pair? fresh)) (set-width m1 fresh width) m1)))

(define (width-arg args i)
  (and (> (length args) i) (number? (arg args i)) (inexact (arg args i))))
(define (things-of a)
  (map (lambda (o) (list (string->symbol (flex-get o "tag")) (flex-get o "id"))) (as-list a)))

;; Drag preview: no document change, and no new undo state.
(define (preview s args)
  (let* ((id (arg args 0)) (end (arg args 1))
         (x (inexact (arg args 2))) (y (inexact (arg args 3)))
         (key (cons id end))
         (old (assoc key (session-guess s)))
         (sol (cornu-end-solve (require-doc s) id end x y (and old (cdr old)))))
    (if sol
        (begin
          (session-guess-set! s (list (cons key sol)))
          (list (cons "ok" #t)
                (cons "p" (flat-points
                           (map (lambda (p) (list (car p) (cdr p)))
                                (cornu-polyline sol 96))))
                (cons "length" (cornu-solution-length sol))
                (cons "minRadius" (cornu-solution-min-radius sol))))
        (list (cons "ok" #f) (cons "error" "no easement fits there")))))

;; Previews of new flex track. Both ends arrive as objects from the UI.
(define (flex-preview s args)
  (let ((m (ensure-sketch (require-doc s))) (a (arg args 0)) (b (arg args 1)))
    (if (legacy-flex? m a b)
        (item-flex-preview m a b)
        (let* ((m1 (add-cornu-track m (flex-place m a) (flex-place m b)))
               (item (car (reverse (keep (lambda (t) (eq? (car t) 'cornu))
                                         (new-track m m1)))))
               (pts (item-geometry-points item)))
          (list (cons "ok" #t)
                (cons "p" (flat-points pts))
                (cons "length" (polyline-length pts))
                (cons "minRadius" (or (geometry-min-radius item) 'null)))))))

;; Track items in m1 that m did not have.
(define (new-track m m1)
  (let ((old (map (lambda (t) (value t 'id)) (all-items m))))
    (keep (lambda (t) (not (memv (value t 'id) old))) (all-items m1))))

(define (polyline-length pts)
  (if (or (null? pts) (null? (cdr pts)))
      0.0
      (+ (dist (car pts) (cadr pts)) (polyline-length (cdr pts)))))

(define (item-flex-preview m a b)
  (let ((r (flex-solve m a b)))
    (if r
        (list (cons "ok" #t)
              (cons "p" (flat-points
                         (map (lambda (p) (list (car p) (cdr p)))
                              (cornu-polyline (car r) 96))))
              (cons "length" (cornu-solution-length (car r)))
              (cons "minRadius" (cornu-solution-min-radius (car r))))
        (list (cons "ok" #f) (cons "error" "no easement fits there")))))

;; Where the whole sketch goes while one point is dragged. Nothing is committed.
;; tol is the snapping reach in inches, and 0 turns snapping off.
(define (corner-preview s args)
  (let* ((m (ensure-sketch (require-doc s)))
         (id (arg args 0)) (x (inexact (arg args 1))) (y (inexact (arg args 2)))
         (tol (optional-tol args 3))
         (snap (find-snap m x y tol id (anchors-of m id)))
         (pts (dragged-points m id (if snap (snap-x snap) x)
                              (if snap (snap-y snap) y))))
    (if pts
        (append (list (cons "ok" #t)
                      (cons "points" (flat-ids pts))
                      (cons "snap" (snap-view snap)))
                (moved-view m pts))
        (list (cons "ok" #f)))))

;; Objects dragged by their bodies: where every point would go, and what
;; moves with them, as for a point's drag.
(define (objects-preview s args)
  (let* ((m (ensure-sketch (require-doc s)))
         (m1 (let-values (((pivot joins) (snap-args args 4)))
               (move-objects m (as-list (arg args 0)) (inexact (arg args 1))
                             (inexact (arg args 2))
                             (if (> (length args) 3) (inexact (arg args 3)) 0.0)
                             pivot '())))
         (pts (map cdr (entries (entry m1 'sketch) 'point))))
    (append (list (cons "ok" #t) (cons "points" (flat-ids pts)))
            (moved-view m1 pts))))

;; Points moved together by M: where every point would go, and what moves
;; with them; not ok where the sketch cannot follow.
(define (points-preview s args)
  (let* ((m (ensure-sketch (require-doc s)))
         (ids (as-list (arg args 0)))
         (cornus (if (> (length args) 3) (as-list (arg args 3)) '()))
         (turn (if (> (length args) 4) (inexact (arg args 4)) 0.0))
         (pivot (and (> (length args) 5) (pair? (as-list (arg args 5)))
                     (map inexact (as-list (arg args 5)))))
         (m1 (handle-exceptions e #f
               (move-points m ids (inexact (arg args 1)) (inexact (arg args 2)) cornus turn pivot))))
    (let* ((r (turned-or-not m m1 ids (inexact (arg args 1)) (inexact (arg args 2)) cornus turn))
           (m2 (car r)))
      (if m2
          (let ((pts (map cdr (entries (entry m2 'sketch) 'point))))
            (append (list (cons "ok" #t) (cons "points" (flat-ids pts))
                          (cons "turned" (if (cdr r) turn 0.0))
                          ;; Not turned as asked: what holds it, in words.
                          (cons "held" (if (cdr r) 'null (holders-text (turn-holders m ids)))))
                    (moved-view m2 pts)))
          (list (cons "ok" #f) (cons "held" (if (= turn 0.0) 'null (holders-text (turn-holders m ids)))))))))

;; Points turned as asked, or where something holds them from turning, moved
;; unturned instead, keeping their shape: a line held level would otherwise
;; be shortened toward where the turn put its ends. (sketch . turned?).
(define (turned-or-not m m1 ids dx dy cornus turn)
  (cond ((= turn 0.0) (cons m1 #t))
        ((and m1 (let ((t (points-turned m m1 ids))) (or (not t) (< (abs (- t turn)) 0.5))))
         (cons m1 #t))
        (else (cons (handle-exceptions e #f (move-points m ids dx dy cornus)) #f))))

;; "Held from turning by 2 horizontal constraints and a fixed point".
(define (holders-text hs)
  (if (null? hs)
      "The sketch will not let it turn"
      (let ((words (map (lambda (h)
                          (let ((n (cdr h)) (k (car h)))
                            (case k
                              ((fixed) (if (= n 1) "a fixed point" (sprintf "~a fixed points" n)))
                              ((horizontal vertical)
                               (if (= n 1) (sprintf "a ~a constraint" k) (sprintf "~a ~a constraints" n k)))
                              (else (if (= n 1) (sprintf "a ~a to what is not moving" k)
                                        (sprintf "~a ~as to what is not moving" n k))))))
                        hs)))
        (string-append "Held from turning by "
                       (if (null? (cdr words))
                           (car words)
                           (string-append (string-intersperse (reverse (cdr (reverse words))) ", ")
                                          " and " (car (reverse words))))))))

;; A snapped drag's pivot, [x, y] or null, and its joins, [[end, point] ...],
;; from args i and i+1.
(define (snap-args args i)
  (values (and (> (length args) i) (pair? (as-list (arg args i)))
               (map inexact (as-list (arg args i))))
          (if (> (length args) (+ i 1))
              (map (lambda (j) (let ((l (as-list j))) (cons (car l) (cadr l))))
                   (as-list (arg args (+ i 1))))
              '())))

;; What else moves with a drag: the track drawn in the sketch, endplates, fills,
;; and the marks at open ends of track and at a part's ends.
(define (moved-view m pts)
  (let ((m1 (with-points m pts)))
    (list (cons "polys" (polys-view (keep (lambda (x) (entry* x 'sketch)) (all-items m1))))
          (cons "endplates" (plates-view m1))
          (cons "junctions" (junctions-view m1))
          (cons "fills" (fills-view m1))
          (cons "leads" (leads-view m1))
          (cons "openEnds" (ends-view m1))
          (cons "partEnds" (if (part? m1) (part-ends-view (part-ends m1)) 'null)))))

(define (optional-tol args i)
  (if (> (length args) i) (inexact (arg args i)) 0.0))

(define (snap-view snap)
  (if snap
      (list (cons "kind" (symbol->string (snap-kind snap)))
            (cons "x" (snap-x snap))
            (cons "y" (snap-y snap)))
      'null))

;; What the cursor would land on, for a point that does not exist yet. from is
;; where the line being drawn starts, or null.
(define (snap-preview s args)
  (let* ((m (ensure-sketch (require-doc s)))
         (from (and (> (length args) 3) (pair? (arg args 3)) (arg args 3)))
         (anchors (if from
                      (list (list #f (inexact (flex-get from "x"))
                                  (inexact (flex-get from "y"))))
                      '())))
    (list (cons "ok" #t)
          (cons "snap" (snap-view (find-snap m (inexact (arg args 0))
                                             (inexact (arg args 1))
                                             (inexact (arg args 2)) #f anchors))))))

(define (flex-get spec key)
  (let ((p (assoc key spec)))
    (unless p (rj-error "missing ~a" key))
    (cdr p)))

(define (line-end spec)
  (map (lambda (k) (inexact (flex-get spec k))) '("x" "y" "tol")))

;; Adds a dimension at its present size; one the sketch already settles comes
;; in driven, and the note says so.
(define (add-dimension! s args)
  (let* ((kind (string->symbol (arg args 0)))
         (r (add-dimension (require-doc s) kind (arg args 1))))
    (commit! s (car r))
    (list (cons "ok" #t)
          (cons "view" (session-view s))
          (cons "driven" (cdr r))
          (cons "note"
                (if (cdr r)
                    "The sketch already sets that, so it measures it instead; shown in parentheses"
                    "")))))

;; Commits a dragged point, then reports any part of the snap the sketch refused,
;; so that the person hears why a relationship did not stick.
(define (drop-point! s args)
  (let* ((r (move-point-snapped (require-doc s) (arg args 0)
                                (inexact (arg args 1)) (inexact (arg args 2))
                                (optional-tol args 3)))
         (refused (caddr r)))
    (commit! s (car r))
    (list (cons "ok" #t)
          (cons "view" (session-view s))
          (cons "note"
                (if (pair? refused)
                    (sprintf "Moved, but not tied: the sketch would not take ~a"
                             (string-intersperse
                              (map symbol->string refused) ", "))
                    "")))))

(define (flat-ids pts)
  (list->vector (concat pts)))

;; Pulling an arc by its middle moves its centre, keeping its ends. "ends" gives
;; the arc's ends in order, which swap when it is pulled past its chord.
(define (arc-preview s args)
  (let* ((m (ensure-sketch (require-doc s)))
         (id (arg args 0))
         (c (arc-pull m id (inexact (arg args 1)) (inexact (arg args 2))))
         (pts (and c (dragged-points (car c) (cadr c) (caddr c) (cadddr c)))))
    (if pts
        (let ((arc (assv id (sketch-arcs (car c)))))
          (append (list (cons "ok" #t) (cons "points" (flat-ids pts))
                        (cons "ends" (vector (caddr arc) (cadddr arc))))
                  (moved-view (car c) pts)))
        (list (cons "ok" #f)))))

(define (run-command! s op args)
  (let ((m (lambda () (require-doc s))))
    (cond
     ((string=? op "open")
      (let ((path (file-path (arg args 0))))
        (session-open! s path (if (> (length args) 1) (arg args 1) 0))
        (remember! path)))
     ((part-command! s op args))
     ;; A blank module, or given a size, a rectangle that size.
     ((string=? op "new")
      (when (string=? (arg args 0) "") (rj-error "a module needs a name"))
      (if (< (length args) 3)
          (session-new! s (arg args 0))
          (let ((w (inexact (arg args 1))) (d (inexact (arg args 2))))
            (unless (and (> w 0.0) (> d 0.0))
              (rj-error "a module needs a positive size"))
            (session-new! s (arg args 0) w d))))
     ((string=? op "new-layout")
      (when (string=? (arg args 0) "") (rj-error "a layout needs a name"))
      (session-new-layout! s (arg args 0)))
     ((string=? op "new-venue")
      (let ((w (inexact (arg args 1))) (d (inexact (arg args 2))))
        (unless (and (> w 0.0) (> d 0.0))
          (rj-error "a venue needs a positive size"))
        (when (string=? (arg args 0) "") (rj-error "a venue needs a name"))
        (session-new-venue! s (arg args 0) w d
                            (if (> (length args) 3) (string->symbol (arg args 3)) 'feet))))
     ((layout-command! s op args))
     ((venue-command! s op args))
     ((string=? op "undo") (undo! s))
     ((string=? op "redo") (redo! s))
     ((string=? op "save")
      (save! s (and (pair? args) (car args)))
      (remember! (session-path s)))
     ((string=? op "save-as")
      (save-as! s (arg args 0) (and (> (length args) 1) (arg args 1)))
      (remember! (session-path s)))
     ((string=? op "set-text")
      (commit! s (set-module-text (m) (string->symbol (arg args 0)) (arg args 1))))
     ((string=? op "set-mss")
      (let ((v (arg args 0)))
        (commit! s (set-mss (m) (if (string=? v "") #f (string->symbol v))))))
     ((string=? op "set-separable")
      (commit! s (set-separable (m) (arg args 0) (arg args 1) (arg args 2))))
     ((string=? op "set-needs-power")
      (commit! s (set-needs-power (m) (arg args 0))))
     ((string=? op "set-bridge-depth")
      (commit! s (set-bridge-depth (m) (let ((v (arg args 0))) (and (number? v) v)))))
     ((string=? op "confirm-endplate")
      (commit! s (confirm-endplate (m) (arg args 0))))
     ((string=? op "confirm-all") (commit! s (confirm-all-endplates (m))))
     ((string=? op "rename-endplate")
      (commit! s (rename-endplate (m) (arg args 0) (arg args 1))))
     ((string=? op "rename-section")
      (commit! s (rename-section (m) (arg args 0) (arg args 1))))
     ((string=? op "delete-endplate")
      (commit! s (delete-endplate (m) (arg args 0))))
     ((string=? op "add-endplate")
      (commit! s (add-endplate-at (m) (arg args 0) (arg args 1))))
     ((string=? op "endplate-offset")
      (commit! s (set-endplate-offset (m) (arg args 0)
                                      (string->symbol (arg args 1)))))
     ((string=? op "add-endplate-on-edge")
      (commit! s (add-endplate-on-edge
                  (m) (arg args 0) (arg args 1)
                  (and (= (length args) 4)
                       (list (inexact (arg args 2)) (inexact (arg args 3)))))))
     ((string=? op "add-flex")
      (commit! s (add-flex (m) (arg args 0) (arg args 1))))
     ((string=? op "delete-track")
      (commit! s (delete-track (m) (arg args 0))))
     ((string=? op "set-cornu-end")
      (commit! s (set-cornu-end (m) (arg args 0) (arg args 1)
                                (inexact (arg args 2)) (inexact (arg args 3)))))
     ((string=? op "move-corner")
      (commit! s (move-outline-vertex (m) (arg args 0) (arg args 1)
                                      (inexact (arg args 2))
                                      (inexact (arg args 3)))))
     ((string=? op "insert-corner")
      (commit! s (insert-outline-vertex (m) (arg args 0) (arg args 1)
                                        (inexact (arg args 2))
                                        (inexact (arg args 3)))))
     ((string=? op "delete-corner")
      (commit! s (delete-outline-vertex (m) (arg args 0) (arg args 1))))
     ((string=? op "add-line")
      (commit! s (coloured (m) (add-line (m) (line-end (arg args 0)) (line-end (arg args 1))
                                     (draw-kind args 2))
                           args 3)))
     ((string=? op "add-rectangle")
      (commit! s (add-rectangle (m) (inexact (arg args 0)) (inexact (arg args 1))
                                (inexact (arg args 2)) (inexact (arg args 3))
                                (draw-kind args 4)
                                (and (> (length args) 5) (string? (arg args 5)) (arg args 5))
                                (width-arg args 6)
                                (if (> (length args) 7) (inexact (arg args 7)) 0.0)
                                (if (> (length args) 8) (inexact (arg args 8)) 0.0))))
     ;; A circle: centre and a point on it, each as a line's end; kind,
     ;; colour and width.
     ((string=? op "add-circle")
      (commit! s (add-circle (m) (line-end (arg args 0)) (line-end (arg args 1)) (draw-kind args 2)
                             (and (> (length args) 3) (string? (arg args 3)) (arg args 3))
                             (width-arg args 4))))
     ((string=? op "set-width")
      (commit! s (set-width (m) (things-of (arg args 0)) (inexact (arg args 1)))))
     ((string=? op "set-colour")
      (commit! s (set-colour (m)
                             (map (lambda (o) (list (string->symbol (flex-get o "tag"))
                                                    (flex-get o "id")))
                                  (as-list (arg args 0)))
                             (arg args 1))))
     ((string=? op "fill-at")
      (commit! s (fill-at (m) (inexact (arg args 0)) (inexact (arg args 1)) (arg args 2))))
     ((string=? op "add-tangent-arc")
      (commit! s (add-tangent-arc (m) (line-end (arg args 0)) (line-end (arg args 1)))))
     ((string=? op "set-kinds")
      ;; Made drawing, they take the colour and width given, if any.
      (let ((things (things-of (arg args 0))))
        (commit! s (coloured (m) (set-kinds (m) things (string->symbol (arg args 1))) args 2 things))))
     ;; Edges as the boundary of the space (true) or as walls (false).
     ((string=? op "set-boundary")
      (commit! s (set-boundary (m)
                               (map (lambda (o) (list (string->symbol (flex-get o "tag"))
                                                      (flex-get o "id")))
                                    (arg args 0))
                               (arg args 1))))
     ((string=? op "set-track")
      (commit! s (set-track (m) (string->symbol (arg args 0)) (arg args 1)
                            (eq? (arg args 2) #t))))
     ((string=? op "delete-line") (commit! s (delete-line (m) (arg args 0))))
     ((string=? op "place-object")
      (commit! s (place-object (m) (library-object s (arg args 0))
                               (inexact (arg args 1)) (inexact (arg args 2)) (inexact (arg args 3))
                               (if (> (length args) 4)
                                   (map (lambda (j) (let ((l (as-list j))) (cons (car l) (cadr l))))
                                        (as-list (arg args 4)))
                                   '()))))
     ((string=? op "move-object")
      (commit! s (move-object (m) (arg args 0) (inexact (arg args 1)) (inexact (arg args 2))
                              (inexact (arg args 3)))))
     ((string=? op "move-objects")
      (commit! s (let-values (((pivot joins) (snap-args args 4)))
                   (move-objects (m) (as-list (arg args 0)) (inexact (arg args 1))
                                 (inexact (arg args 2)) (inexact (arg args 3)) pivot joins))))
     ;; Points, and Cornu easements' ends, moved together by M.
     ((string=? op "move-points")
      (let* ((dx (inexact (arg args 1))) (dy (inexact (arg args 2)))
             (turn (if (> (length args) 5) (inexact (arg args 5)) 0.0))
             (pivot (and (> (length args) 6) (pair? (as-list (arg args 6)))
                         (map inexact (as-list (arg args 6)))))
             (ids (as-list (arg args 0)))
             (cornus (if (> (length args) 3) (as-list (arg args 3)) '()))
             (r (turned-or-not (m) (handle-exceptions e #f (move-points (m) ids dx dy cornus turn pivot))
                               ids dx dy cornus turn))
             (d (or (car r) (move-points (m) ids dx dy cornus)))
             (turn (if (cdr r) turn 0.0))
             (labels (if (> (length args) 4) (as-list (arg args 4)) '())))
        ;; Labels moved with them, in the same step; turned with them too,
        ;; each about the pivot and on itself, its angle counted anticlockwise.
        (commit! s (cond ((null? labels) d)
                         ((or (= turn 0.0) (not pivot)) (move-labels d labels dx dy))
                         (else
                          (let ((places (label-places d)))
                            (rotate-labels
                             (foldl (lambda (d i)
                                      (let* ((pl (list-ref places i))
                                             (w (world pivot turn (list (- (cadr pl) (car pivot))
                                                                        (- (caddr pl) (cadr pivot))))))
                                        (move-labels d (list i) (- (+ (car w) dx) (cadr pl))
                                                     (- (+ (cadr w) dy) (caddr pl)))))
                                    d labels)
                             labels (- turn))))))))
     ((string=? op "delete-many")
      (commit! s (delete-many
                  (m) (map (lambda (o) (list (string->symbol (flex-get o "kind"))
                                             (flex-get o "key")))
                           (arg args 0)))))
     ((string=? op "add-arc")
      (commit! s (let* ((kind (draw-kind args 4))
                        (m1 (add-arc (m) (line-end (arg args 0)) (line-end (arg args 1))
                                     (inexact (arg args 2)) (inexact (arg args 3))
                                     kind)))
                   (if (eq? kind 'track)
                       (set-track m1 'arc (largest (map car (sketch-arcs m1))) #t)
                       (coloured (m) m1 args 5)))))
     ((string=? op "make-arc")
      (commit! s (make-arc (m) (arg args 0) (arg args 1))))
     ((string=? op "delete-arc") (commit! s (delete-arc (m) (arg args 0))))
     ((string=? op "straighten-arc") (commit! s (straighten-arc (m) (arg args 0))))
     ((string=? op "move-arc")
      (let* ((m1 (ensure-sketch (m)))
             (c (arc-pull m1 (arg args 0) (inexact (arg args 1))
                          (inexact (arg args 2)))))
        (unless c (rj-error "that is too nearly straight to say which way it bends"))
        (commit! s (move-sketch-point (car c) (cadr c) (caddr c) (cadddr c)))))
     ((string=? op "add-constraint")
      (commit! s (add-constraint (m) (string->symbol (arg args 0)) (arg args 1)
                                 (and (> (length args) 2)
                                      (number? (arg args 2))
                                      (inexact (arg args 2))))))
     ((string=? op "set-driven")
      (commit! s (set-driven (m) (arg args 0) (eq? (arg args 1) #t))))
     ((string=? op "tie-points")
      (commit! s (tie-points (m) (arg args 0))))
     ((string=? op "delete-constraint")
      (commit! s (delete-constraint (m) (arg args 0))))
     ((string=? op "set-dimension")
      (commit! s (set-dimension (m) (arg args 0) (inexact (arg args 1)))))
     ((string=? op "adopt-track")
      (commit! s (adopt-track (m))))
     ((string=? op "move-cornu-end")
      (let* ((id (arg args 0)) (end (arg args 1))
             (old (assoc (cons id end) (session-guess s))))
        (commit! s (move-cornu-end (m) id end
                                   (inexact (arg args 2)) (inexact (arg args 3))
                                   (and old (cdr old))))))
     (else (rj-error "unknown command ~a" op)))))

(define (error-text e)
  (if (rj-error? e)
      (rj-error-message e)
      (let ((m ((condition-property-accessor 'exn 'message "internal error") e)))
        (sprintf "internal error: ~a" m))))

;; What uses a point, for the side panel to say why it is there.
(define (point-uses-view s args)
  (list (cons "ok" #t)
        (cons "uses"
              (list->vector
               (map (lambda (u)
                      (append
                       (list (cons "what" (symbol->string (car u))))
                       (case (car u)
                         ((section endplate) (list (cons "name" (cadr u))))
                         ((cornu) (list (cons "id" (cadr u))))
                         ((line constraint) (list (cons "id" (cadr u))
                                                  (cons "kind" (symbol->string (caddr u)))))
                         ((arc) (list (cons "id" (cadr u))
                                      (cons "kind" (symbol->string (caddr u)))
                                      (cons "role" (symbol->string (cadddr u)))))
                         (else '()))))
                    (point-uses (require-doc s) (arg args 0)))))))

;; Where an export or print is to go: a file already there is refused unless
;; force says to replace it, and its folder must be there.
(define (check-place path force)
  (when (and (file-exists? path) (not force)) (rj-error "exists: ~a" path))
  (check-folder path))
(define (check-folder path)
  (let ((folder (pathname-directory path)))
    (when (and folder (not (directory-exists? folder))) (rj-error "there is no folder ~a" folder))))

;; A PDF of the layout on one sheet. Like Save As, a file already there is
;; refused unless force says to replace it. Answers where, and the scale used.
(define (print-pdf! s args)
  (let* ((l (require-layout s))
         (given (arg args 0))
         (path (file-path (with-ending given "pdf")))
         (force (and (> (length args) 1) (eq? (arg args 1) #t))))
    (unless (equal? (path-ending path) "pdf") (rj-error "print to a .pdf file"))
    (check-place path force)
    (let ((r (print-layout l path #:paper (value l 'paper 'letter) #:date (layout-date s)
                           #:crop (eq? (value l 'print-crop #f) #t))))
      (list (cons "ok" #t) (cons "path" path) (cons "scale" (car r)) (cons "landscape" (cadr r))))))

;; A layout as an XTrackCAD file, each module on a layer of its own, or a
;; module as an .xtc or, for XTrackCAD's Import Module, an .xti.
(define (export-xtc! s args)
  (let* ((d (require-doc s))
         (kind (car d))
         (given (arg args 0))
         (path (file-path (with-ending given "xtc")))
         (force (and (> (length args) 1) (eq? (arg args 1) #t))))
    (unless (memq kind '(module layout)) (rj-error "only modules and layouts go to XTrackCAD"))
    (unless (member (path-ending path) (if (eq? kind 'layout) '("xtc") '("xtc" "xti")))
      (rj-error (if (eq? kind 'layout) "export to an .xtc file" "export to an .xtc or .xti file")))
    (check-place path force)
    (if (eq? kind 'layout)
        (begin
          (export-layout-xtc d path)
          (list (cons "ok" #t) (cons "path" path)
                (cons "modules" (length (unique (map place-group (layout-places d)))))
                ;; Notes and such that a module brought from XTrackCAD, which a
                ;; layout does not carry.
                (cons "left" (apply + (map (lambda (m) (length (entries m 'xtc-other))) (layout-modules d))))))
        (begin
          (export-module-xtc d path)
          (list (cons "ok" #t) (cons "path" path))))))

;; A picture of the document, drawn by the window and sent as base64 PNG:
;; any document goes, as the window draws them all.
(define (export-png! s args)
  (let* ((d (require-doc s))
         (given (arg args 0))
         (path (file-path (with-ending given "png")))
         (force (and (> (length args) 1) (eq? (arg args 1) #t)))
         (data (and (> (length args) 2) (arg args 2))))
    (unless (equal? (path-ending path) "png") (rj-error "export to a .png file"))
    (unless (string? data) (rj-error "there is no picture to write"))
    (check-place path force)
    (let ((bytes (base64-decode data)))
      (unless (and (> (string-length bytes) 8) (string=? (substring bytes 1 4) "PNG"))
        (rj-error "the picture is not a PNG"))
      (write-text-file path bytes)
      (list (cons "ok" #t) (cons "path" path)))))

;; Base64 as RFC 4648 has it, padding and line breaks allowed.
(define (base64-decode text)
  (define (within? lo c hi) (and (char<=? lo c) (char<=? c hi)))
  (let ((out (open-output-string)))
    (let loop ((i 0) (acc 0) (bits 0))
      (if (= i (string-length text))
          (get-output-string out)
          (let* ((c (string-ref text i))
                 (v (cond ((within? #\A c #\Z) (- (char->integer c) 65))
                          ((within? #\a c #\z) (+ 26 (- (char->integer c) 97)))
                          ((within? #\0 c #\9) (+ 52 (- (char->integer c) 48)))
                          ((char=? c #\+) 62)
                          ((char=? c #\/) 63)
                          ((memv c '(#\= #\newline #\return #\space)) #f)
                          (else (rj-error "the picture is not base64")))))
            (if (not v)
                (loop (+ i 1) acc bits)
                (let ((acc (+ (* acc 64) v)) (bits (+ bits 6)))
                  (if (>= bits 8)
                      (let* ((bits (- bits 8)) (q (expt 2 bits)))
                        (write-char (integer->char (quotient acc q)) out)
                        (loop (+ i 1) (remainder acc q) bits))
                      (loop (+ i 1) acc bits)))))))))

;; A module as DXF, one file per section for building: path itself for a
;; module of one section, else path's name with each section's after it.
;; Easements are SPLINE entities in an R2000 file unless splines is #f,
;; when the file is R12 and they are polylines.
(define (export-dxf! s args)
  (let* ((d (require-doc s))
         (given (arg args 0))
         (path (file-path (with-ending given "dxf")))
         (force (and (> (length args) 1) (eq? (arg args 1) #t)))
         (splines (not (and (> (length args) 2) (eq? (arg args 2) #f)))))
    (unless (eq? (car d) 'module) (rj-error "only a module goes to DXF, a file for each section"))
    (unless (equal? (path-ending path) "dxf") (rj-error "export to a .dxf file"))
    (check-folder path)
    (let* ((targets (map cdr (dxf-paths d path)))
           (there (keep file-exists? targets)))
      (when (and (pair? there) (not force))
        (rj-error "exists: ~a" (if (null? (cdr there))
                                   (car there)
                                   (sprintf "~a and ~a more" (car there) (- (length there) 1)))))
      (let ((written (export-module-dxf d path splines)))
        (list (cons "ok" #t) (cons "path" path)
              (cons "files" (list->vector written))
              (cons "open" (list->vector (open-sections d))))))))

(define (unique l)
  (let loop ((l l) (out '()))
    (cond ((null? l) (reverse out))
          ((member (car l) out) (loop (cdr l) out))
          (else (loop (cdr l) (cons (car l) out))))))

;; Takes a JSON array [command, argument ...] and returns a JSON reply. Errors
;; become replies, and the session goes back to how it was before the command,
;; so that the window, which has no new view, still shows what is open: a file
;; that opens but cannot be shown is not left open behind the old one.
(define (session-dispatch s request)
  (let ((before (session-state s)))
    (handle-exceptions e
      (begin
        (session-restore! s before)
        (json-write (list (cons "ok" #f) (cons "error" (error-text e)))))
      (json-write (session-answer s request)))))

(define (session-state s)
  (map (lambda (get) (get s))
       (list session-doc session-path session-saved session-undo session-redo
             session-guess session-edited session-sent session-part)))

(define (session-restore! s state)
  (for-each (lambda (put v) (put s v))
            (list session-doc-set! session-path-set! session-saved-set! session-undo-set! session-redo-set!
                  session-guess-set! session-edited-set! session-sent-set! session-part-set!)
            state))

(define (session-answer s request)
     (let* ((req (json-read request))
            (op (car req)) (args (cdr req)))
      (parameterize ((narrowest-way (settings-gap)))
       (cond
        ((string=? op "about") (about-view))
        ((string=? op "help") (help-view args))
        ((string=? op "settings") (settings-view))
        ((string=? op "set-setting") (set-setting! args))
        ((string=? op "preview-cornu") (preview s args))
        ((string=? op "preview-flex") (flex-preview s args))
        ((string=? op "preview-point") (corner-preview s args))
        ((string=? op "preview-objects") (objects-preview s args))
        ((string=? op "preview-points") (points-preview s args))
        ((string=? op "point-uses") (point-uses-view s args))
        ((string=? op "preview-arc") (arc-preview s args))
        ((string=? op "snap") (snap-preview s args))
        ((string=? op "move-point") (drop-point! s args))
        ((string=? op "add-dimension") (add-dimension! s args))
        ((string=? op "complete") (complete-path (arg args 0)))
        ((string=? op "recent") (recent-view))
        ((string=? op "parts-in") (parts-in (arg args 0)))
        ((string=? op "print-pdf") (print-pdf! s args))
        ((string=? op "export-xtc") (export-xtc! s args))
        ((string=? op "export-dxf") (export-dxf! s args))
        ((string=? op "export-png") (export-png! s args))
        ((string=? op "library") (library-view s))
        ((string=? op "library-shapes") (library-shapes s args))
        ((string=? op "start-folder")
         (list (cons "ok" #t) (cons "folder" (start-folder s))))
        ((string=? op "layout-add")
         (let ((alike (run-command! s op args)))
           (list (cons "ok" #t) (cons "alike" (list->vector alike)) (cons "view" (session-view s)))))
        ((string=? op "layout-restore-piece")
         (let ((inst (run-command! s op args)))
           (list (cons "ok" #t) (cons "instance" inst) (cons "view" (session-view s)))))
        ((string=? op "view")
         (session-sent-set! s #f)
         (list (cons "ok" #t)
               (cons "view" (if (session-doc s) (session-view s) 'null))))
        (else
         (run-command! s op args)
         (list (cons "ok" #t) (cons "view" (session-view s))))))))

) ; module
