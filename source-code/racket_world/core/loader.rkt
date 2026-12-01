#lang racket/base
;; core/loader: what a person drops into ~/racket_world.d. One file is one
;; app (or look); nothing needs building or installing.
;;
;;   apps/        apps           styles/ palettes/ wallpapers/    looks
;;   services/    code that keeps state, loaded before the apps
;;   init.rkt     loaded last
;;
;; A file is a module (#lang racket_world, or any #lang that requires
;; racket_world), whose names are its own; or plain forms, which are
;; evaluated at "/", where its names are the world's.
;;
;; The folders are watched: a file added, changed or removed takes effect
;; within about a second.

(require racket/list racket/path racket/file racket/runtime-path
         syntax/modread
         "base.rkt" "theme.rkt" "world.rkt" "apps.rkt" "windows.rkt")
(provide load-user-files! watch-user-files! scan-user-files! reload! load-app-file!
         user-folders ensure-user-folders! loaded-files (struct-out loaded)
         file-of-app add-user-folder! extra-folders on-load-event!
         collection-links-setup!)

(define folder-names '("services" "styles" "palettes" "wallpapers" "apps"))
(define *extra* '())                   ; folders the command line named
(define (extra-folders) *extra*)
(define (add-user-folder! d) (set! *extra* (append *extra* (list (simple-form-path d)))))

(define (user-folders)
  (append (for/list ([n (in-list folder-names)]) (build-path (world-home) n))
          *extra*))
(define (ensure-user-folders!)
  (for ([n (in-list folder-names)])
    (make-directory* (build-path (world-home) n))))

;; So that (require racket_world) and #lang racket_world work in a file
;; anywhere, with nothing installed.
(define-runtime-path project-dir "..")
(define (collection-links-setup!)
  (define links (current-library-collection-links))
  (define dir (simple-form-path project-dir))
  (unless (ormap hash? links)
    (current-library-collection-links
     (cons (hash 'racket_world (list dir)) links))))

;; -------------------------------------------------------------- what is loaded

(struct loaded (path stamp error apps looks) #:mutable)
(define *loaded* (make-hash))          ; path -> loaded
(define (loaded-files) (sort (hash-values *loaded*) string<?
                             #:key (lambda (l) (path->string (loaded-path l)))))
(define (file-of-app name) (app-source name))

(define *hooks* '())                   ; (kind path message)
(define (on-load-event! p) (set! *hooks* (cons p *hooks*)))
(define (tell kind path [msg #f])
  (for ([p (in-list *hooks*)]) (p kind path msg)))

(define (stamp-of path)
  (with-handlers ([exn:fail? (lambda (e) #f)])
    (list (file-or-directory-modify-seconds path) (file-size path))))

(define (app-file? p)
  (define name (path->string (file-name-from-path p)))
  (and (regexp-match? #rx"[.](rkt|ss|scm)$" name)
       (not (regexp-match? #rx"^[.#]" name))
       (file-exists? p)))

(define (files-of dir)
  (if (directory-exists? dir)
      (sort (filter app-file? (directory-list dir #:build? #t)) path<?)
      '()))
(define (init-file) (build-path (world-home) "init.rkt"))
(define (all-files)
  (append (append-map files-of (user-folders))
          (if (file-exists? (init-file)) (list (init-file)) '())))

;; --------------------------------------------------------------------- loading

(define (module-file? path)
  (call-with-input-file path
    (lambda (in)
      (let skip ()
        (define l (read-line in))
        (cond [(eof-object? l) #f]
              [(regexp-match? #px"^\\s*(;.*)?$" l) (skip)]
              [else (regexp-match? #px"^\\s*(#lang|#!|\\(module)\\b|^\\s*#lang" l)])))))

(define (load-module! path)
  (define name (make-resolved-module-path path))
  (define stx
    (parameterize ([read-accept-reader #t] [read-accept-lang #t]
                   [read-accept-compiled #f] [current-load-relative-directory (path-only path)])
      (call-with-input-file path
        (lambda (in)
          (port-count-lines! in)
          (with-module-reading-parameterization
            (lambda () (check-module-form (read-syntax path in)
                                          (object-name-of path) path)))))))
  (parameterize ([current-module-declare-name name]
                 [current-load-relative-directory (path-only path)]
                 ;; so that it can be declared again when the file changes
                 [compile-enforce-module-constants #f])
    (eval stx))
  (dynamic-require path #f)
  ;; what it provides is the world's too
  (namespace-require path))
(define (object-name-of path)
  (string->symbol (path->string (path-replace-extension (file-name-from-path path) #""))))

(define (load-forms! path)
  (call-with-input-file path
    (lambda (in)
      (port-count-lines! in)
      (parameterize ([current-load-relative-directory (path-only path)])
        (let loop ()
          (define stx (read-syntax path in))
          (unless (eof-object? stx)
            (eval (namespace-syntax-introduce stx))
            (loop)))))))

;; Loads one file, remembering what it registers. Returns #t if it loaded.
(define (load-app-file! path0)
  (define path (simple-form-path path0))
  (define before-looks (list (styles) (palettes) (wallpapers)))
  (define err
    (with-handlers ([exn:break? (lambda (e) (raise e))]
                    [void (lambda (e) e)])
      (parameterize ([current-namespace (world-namespace)]
                     [current-app-source path])
        (if (module-file? path) (load-module! path) (load-forms! path)))
      #f))
  (world-changed!)
  (define now-apps (filter (lambda (a) (equal? (app-source a) path)) (apps)))
  (define old (hash-ref *loaded* path #f))
  (define new-looks
    (append (for/list ([n (remove* (car before-looks) (styles))]) (cons 'style n))
            (for/list ([n (remove* (cadr before-looks) (palettes))]) (cons 'palette n))
            (for/list ([n (remove* (caddr before-looks) (wallpapers))]) (cons 'wallpaper n))))
  (hash-set! *loaded* path
             (loaded path (stamp-of path) err now-apps
                     (remove-duplicates (append new-looks (if old (loaded-looks old) '())))))
  (when err
    (report-error! (path->string (file-name-from-path path)) err))
  (not err))

(define (unload! path)
  (define l (hash-ref *loaded* path #f))
  (when l
    (for ([a (in-list (loaded-apps l))] #:when (equal? (app-source a) path))
      (unregister-app! a))
    (for ([k (in-list (loaded-looks l))])
      (unless (and (eq? (car k) 'style) (eq? (cdr k) (current-style)))
        (unregister-look! (car k) (cdr k))))
    (hash-remove! *loaded* path)))

(define (load-user-files!)
  (for ([p (in-list (all-files))]) (load-app-file! p)))

;; Loads what is new or changed, unloads what is gone.
(define (scan-user-files!)
  (define files (map simple-form-path (all-files)))
  (for ([p (in-list (hash-keys *loaded*))] #:unless (member p files))
    (unload! p)
    (tell 'removed p))
  (for ([p (in-list files)])
    (define l (hash-ref *loaded* p #f))
    (define s (stamp-of p))
    (when (and s (or (not l) (not (equal? s (loaded-stamp l)))))
      (define ok? (load-app-file! p))
      (tell (cond [(not ok?) 'failed] [l 'changed] [else 'added]) p)
      (invalidate-all!))))

(define watching #f)
(define (watch-user-files! [ms 1000])
  (define (tick)
    (with-handlers ([exn:fail? (lambda (e) (report-error! 'watch e))])
      (scan-user-files!))
    (set! watching (after ms tick)))
  (unless watching (tick)))

;; Loads every file of the person's again. Windows already open keep the code
;; they were opened with.
(define (reload!)
  (for ([l (in-list (loaded-files))]) (set-loaded-stamp! l #f))
  (scan-user-files!)
  (invalidate-all!)
  (length (loaded-files)))
