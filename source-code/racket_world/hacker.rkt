#lang racket/base
;; The hacker edition, ./desktop --hacker: the world's own modules are loaded
;; from source with nothing in them constant, so that a REPL in a module,
;; (repl "core/windows.rkt"), can redefine any of its names, internals too, and
;; every caller sees the change. It starts more slowly.

(require racket/runtime-path racket/path racket/string)
(define-runtime-path here ".")
(define dir (path->string (path->directory-path (simple-form-path here))))

(define usual (current-load/use-compiled))
(current-load/use-compiled
 (lambda (path name)
   (cond
     [(not (string-prefix? (path->string (simple-form-path path)) dir)) (usual path name)]
     ;; a submodule that would be loaded alone from compiled code: there is none
     [(and (pair? name) (not (car name))) (void)]
     [else
      (parameterize ([compile-enforce-module-constants #f]
                     [current-load-relative-directory (path-only path)])
        ((current-load) path name))])))

(putenv "RACKET_WORLD_HACKER" "1")
(define target (build-path dir "desktop.rkt"))
(dynamic-require target #f)
(dynamic-require `(submod ,target main) #f)
