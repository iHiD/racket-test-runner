#lang racket/base
;; What the passes in bin/pass-*.rkt share for reading and rebuilding main.rkt's
;; fully expanded module.
(require racket/list)
(provide line-of student-name? disarm rebuild module-context with-module-body)

(define inspector (variable-reference->module-declaration-inspector (#%variable-reference)))

;; A macro's expansion is armed, so it has to be disarmed to be taken apart,
;; and rearmed when it is put back together.
(define (disarm stx) (syntax-disarm stx inspector))
(define (rebuild old new) (syntax-rearm (datum->syntax old new old old) old))

;; The line of a piece of main.rkt, counted from 1, or #f. A macro's expansion
;; often has no place of its own, and then the line is that of the macro's use,
;; which the expander records in the 'origin property.
(define (line-of stx main)
  (cond
    [(not (syntax? stx)) #f]
    [(and (equal? (syntax-source stx) main) (syntax-line stx))]
    [else
     (let loop ([origin (syntax-property stx 'origin)])
       (cond
         [(identifier? origin) (and (equal? (syntax-source origin) main) (syntax-line origin))]
         [(pair? origin) (or (loop (car origin)) (loop (cdr origin)))]
         [else #f]))]))

;; Each name written in main.rkt. A binding with any other name was made by a
;; macro, such as the loop that `for` makes.
(define names-cache (make-hash))
(define (student-name? id main)
  (define names
    (hash-ref! names-cache main
               (lambda ()
                 (define names (make-hasheq))
                 (define (collect datum)
                   (cond
                     [(symbol? datum) (hash-set! names datum #t)]
                     [(pair? datum) (collect (car datum)) (collect (cdr datum))]
                     [(vector? datum) (for ([item (in-vector datum)]) (collect item))]))
                 (with-handlers ([exn:fail? void])
                   (parameterize ([read-accept-reader #t] [read-accept-lang #t])
                     (call-with-input-file main (lambda (port) (collect (read port))))))
                 names)))
  (hash-ref names (syntax-e id) #f))

;; A piece of the module body that came from main.rkt as written, such as the
;; string in (require "maze.rkt"), so that a name made with its context is seen
;; by the whole module.
(define (module-context forms main)
  (define (require? form)
    (syntax-case form () [(head . _) (and (identifier? #'head) (eq? (syntax-e #'head) '#%require))] [_ #f]))
  (or (for/or ([form (in-list (append (filter require? forms) (filter (lambda (form) (not (require? form))) forms)))])
        (let find ([stx form])
          (define e (syntax-e stx))
          (cond
            [(and (syntax-original? stx) (equal? (syntax-source stx) main)
                  (or (string? e) (symbol? e)))
             stx]
            [(pair? e) (or (find (car e)) (let rest ([d (cdr e)])
                                            (cond [(syntax? d) (find d)]
                                                  [(pair? d) (or (find (car d)) (rest (cdr d)))]
                                                  [else #f])))]
            [else #f])))
      (car forms)))

;; Calls `rewrite` with the forms of the module body and the context to make
;; names with, and puts the forms it returns back in the module.
(define (with-module-body module-stx rewrite)
  (define stx (disarm module-stx))
  (syntax-case stx ()
    [(mod name lang body)
     (let ([mb (disarm #'body)])
       (syntax-case mb ()
         [(module-begin form ...)
          (let ([forms (syntax->list #'(form ...))])
            (rebuild stx (list #'mod #'name #'lang
                               (rebuild mb (cons #'module-begin (rewrite forms))))))]))]))
