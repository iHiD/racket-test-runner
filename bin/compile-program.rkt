#lang racket/base
;; Compiles main.rkt as `raco make main.rkt` does, and on the way runs each
;; pass in bin/pass-*.rkt over main.rkt's fully expanded module. Racket has no
;; hook that is called on each line of compiled code, so a feature that needs
;; one rewrites the program instead.
;;
;; A pass module provides:
;; - `pass`, which takes main.rkt's fully expanded module and returns it rewritten,
;; - `runtime-file`, the name of the module in bin/ that the rewritten code
;;   requires, which is copied into the program's folder, so the program needs
;;   nothing outside its folder. If bin/compiled has the module compiled (the
;;   Dockerfile compiles bin/ with raco make), that is copied too, so the build
;;   doesn't compile it again,
;; - and, if it wants, `compile-failed`, which is called with the exception if
;;   main.rkt doesn't compile.
;;
;; Usage, in the program's folder: racket compile-program.rkt
(require compiler/cm
         racket/file
         racket/list
         racket/runtime-path)

(define-runtime-path bin ".")

(define main (path->complete-path "main.rkt"))

(define pass-files
  (sort (for/list ([file (in-list (directory-list bin))]
                   #:when (regexp-match? #rx"^pass-.*\\.rkt$" (path->string file)))
          (build-path bin file))
        string<? #:key path->string))

(define passes (for/list ([file (in-list pass-files)]) (dynamic-require file 'pass)))
(define failure-hooks
  (filter values (for/list ([file (in-list pass-files)])
                   (dynamic-require file 'compile-failed (lambda () #f)))))

(for ([file (in-list pass-files)])
  (define runtime (dynamic-require file 'runtime-file))
  (copy-file (build-path bin runtime) runtime #t)
  (define compiled (for/list ([extension (in-list '(#".zo" #".dep"))])
                     (path-add-extension (path-replace-extension runtime #"_rkt") extension)))
  (when (for/and ([file (in-list compiled)]) (file-exists? (build-path bin "compiled" file)))
    (make-directory* "compiled")
    (for ([file (in-list compiled)])
      (copy-file (build-path bin "compiled" file) (build-path "compiled" file) #t))))

(define (from-main? stx)
  (and (syntax? stx) (equal? (syntax-source stx) main)))

(define compile-original (current-compile))

(with-handlers ([exn:fail? (lambda (exn)
                             (for ([hook (in-list failure-hooks)]) (hook exn))
                             (raise exn))])
  (parameterize ([current-compile
                  (lambda (stx immediate?)
                    (if (from-main? stx)
                        (compile-original (for/fold ([stx (expand-syntax stx)]) ([pass (in-list passes)])
                                            (pass stx main))
                                          immediate?)
                        (compile-original stx immediate?)))])
    (managed-compile-zo main)))
