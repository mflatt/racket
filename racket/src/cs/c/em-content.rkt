#lang racket/base
(require racket/cmdline
         racket/file
         file/sha1)

;; Assembles a directory of files to embed as "/racket" in an
;; Emscripten build, which includes boot files, collections, and any
;; installed packages. To limit the size of the result, a module's
;; source is omitted when its compiled form is included.
;;
;; Also writes a manifest with the hash of every file, so that a build
;; can detect whether the content has changed.

(define collects-dir #f)
(define share-dir #f)
(define compiled-root #f)
(define boot-files '())

(define-values (dest-dir manifest-file)
  (command-line
   #:once-each
   [("--collects") dir "Main collections directory"
    (set! collects-dir (path->complete-path dir))]
   [("--share") dir "Directory with \"pkgs\" and info-domain cache"
    (set! share-dir (path->complete-path dir))]
   [("--compiled") dir "Compiled-file root for the target machine"
    (set! compiled-root (path->complete-path dir))]
   #:multi
   [("++boot") src name "Add boot file <src> as <name>"
    (set! boot-files (cons (cons src name) boot-files))]
   #:args (dest-dir manifest-file)
   (values dest-dir manifest-file)))

(define manifest '()) ; list of (cons string string)

(define (install src . dest-elems)
  (define rel-dest (apply build-path dest-elems))
  (define dest (build-path dest-dir rel-dest))
  (make-parent-directory* dest)
  (copy-file src dest #t)
  (set! manifest (cons (cons (path->string rel-dest)
                             (call-with-input-file* src sha1))
                       manifest)))

(define (skip-directory? name)
  (or (member (path->string name) '("compiled" "scribblings"))
      (regexp-match? #rx"^[.]" (path->string name))))

(define (skip-file? name)
  (regexp-match? #rx"(?:^[.])|(?:~$)|(?:[.]scrbl$)" (path->string name)))

(define (install-tree src-dir dest-rel)
  (define compiled-dir (build-path (reroot-path src-dir compiled-root) "compiled"))
  (for ([name (in-list (directory-list src-dir))])
    (define src (build-path src-dir name))
    (cond
      [(directory-exists? src)
       (unless (skip-directory? name)
         (install-tree src (build-path dest-rel name)))]
      [(skip-file? name) (void)]
      [else
       (define zo-name (path-add-extension name #".zo"))
       (define zo (build-path compiled-dir zo-name))
       (if (file-exists? zo)
           (install zo dest-rel "compiled" zo-name)
           (install src dest-rel name))])))

(delete-directory/files dest-dir #:must-exist? #f)

(for ([p (in-list boot-files)])
  (install (car p) "lib" (cdr p)))

(install-tree collects-dir "collects")

(for ([name (in-list '("info-cache.rktd" "links.rktd"))])
  (define src (build-path share-dir name))
  (when (file-exists? src)
    (install src "share" name)))
(let ([pkgs-dir (build-path share-dir "pkgs")])
  (when (directory-exists? pkgs-dir)
    (install-tree pkgs-dir (build-path "share" "pkgs"))))

(let ([config (build-path dest-dir "etc" "config.rktd")])
  (make-parent-directory* config)
  (write-to-file (hash 'installation-name "wasm"
                       'interactive-file 'racket/interactive)
                 config))

(call-with-output-file*
 manifest-file
 #:exists 'truncate
 (lambda (o)
   (for ([p (in-list (sort manifest string<? #:key car))])
     (fprintf o "~a ~a\n" (cdr p) (car p)))))
