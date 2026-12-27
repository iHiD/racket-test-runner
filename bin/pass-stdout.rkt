#lang racket/base
;; The pass that makes each print in main.rkt send its text with its line. It
;; turns a call such as (display x) on line 5 into (worlds-on-line 5 display x),
;; and a print passed as a value into (worlds-on-line-procedure 5 display). The
;; module starts with a call to worlds-stdout-start!. bin/compile-program.rkt
;; runs this pass, and the procedures are in bin/worlds-stdout.rkt.
(require syntax/kerncase
         "rewrite-common.rkt"
         (for-template racket/base))
(provide pass runtime-file)

(define runtime-file "worlds-stdout.rkt")

(define printing-names
  '(display displayln write writeln print println printf fprintf newline write-string
    write-char write-bytes pretty-print pretty-display pretty-write))

(define (pass module-stx main)
  (with-module-body
   module-stx
   (lambda (forms)
     (define context (module-context forms main))
     (define (runtime name) (datum->syntax context name))

     ;; One of Racket's own prints, and not a function of the student's with the same name.
     (define (printer? stx)
       (and (identifier? stx)
            (memq (syntax-e stx) printing-names)
            (let ([binding (identifier-binding stx)])
              (and (list? binding)
                   (let-values ([(path base) (module-path-index-split (car binding))])
                     (or path base))))))

     (define (walk stx)
       (define d (disarm stx))
       (define (again new) (rebuild d new))
       (define (walk-all stx) (map walk (syntax->list stx)))
       (kernel-syntax-case d #f
         [(#%plain-app print arg ...)
          (and (printer? #'print) (line-of d main))
          (again (list* (car (syntax-e d)) (runtime 'worlds-on-line) #`'#,(line-of d main) #'print
                        (walk-all #'(arg ...))))]
         [(#%plain-app . parts) (again (cons (car (syntax-e d)) (walk-all #'parts)))]
         [(#%plain-lambda formals . body) (again (list* (car (syntax-e d)) #'formals (walk-all #'body)))]
         [(case-lambda [formals . body] ...)
          (again (cons (car (syntax-e d))
                       (for/list ([formals (in-list (syntax->list #'(formals ...)))]
                                  [body (in-list (syntax->list #'(body ...)))])
                         (list* formals (walk-all body)))))]
         [(if test then else) (again (cons (car (syntax-e d)) (walk-all #'(test then else))))]
         [(begin . forms) (again (cons (car (syntax-e d)) (walk-all #'forms)))]
         [(begin0 . forms) (again (cons (car (syntax-e d)) (walk-all #'forms)))]
         [(let-values ([ids rhs] ...) . body)
          (again (list* (car (syntax-e d))
                        (for/list ([ids (in-list (syntax->list #'(ids ...)))] [rhs (in-list (walk-all #'(rhs ...)))])
                          (list ids rhs))
                        (walk-all #'body)))]
         [(letrec-values ([ids rhs] ...) . body)
          (again (list* (car (syntax-e d))
                        (for/list ([ids (in-list (syntax->list #'(ids ...)))] [rhs (in-list (walk-all #'(rhs ...)))])
                          (list ids rhs))
                        (walk-all #'body)))]
         [(set! id value) (again (list (car (syntax-e d)) #'id (walk #'value)))]
         [(with-continuation-mark . parts) (again (cons (car (syntax-e d)) (walk-all #'parts)))]
         [(#%expression e) (again (list (car (syntax-e d)) (walk #'e)))]
         [id
          (and (printer? d) (line-of d main))
          #`(#%plain-app #,(runtime 'worlds-on-line-procedure) '#,(line-of d main) #,d)]
         [_ stx]))

     ;; The line of an expression at the top of the module, inside any `begin`
     ;; or continuation mark that another pass put around it.
     (define (value-line stx)
       (or (line-of stx main)
           (kernel-syntax-case (disarm stx) #f
             [(begin form ... last) (value-line #'last)]
             [(with-continuation-mark key value body) (value-line #'body)]
             [_ #f])))

     (define (module-level form)
       (define d (disarm form))
       (kernel-syntax-case d #f
         [(define-values ids value) (rebuild d (list (car (syntax-e d)) #'ids (walk #'value)))]
         [(define-syntaxes . _) form]
         [(#%require . _) form]
         [(#%provide . _) form]
         [(#%declare . _) form]
         [(begin-for-syntax . _) form]
         [(module . _) form]
         [(module* . _) form]
         [(begin . forms) (rebuild d (cons (car (syntax-e d)) (map module-level (syntax->list #'forms))))]
         ;; `#lang racket` prints the value of each expression at the top of the module.
         [(#%plain-app cwv (#%plain-lambda () value) print)
          (and (identifier? #'print) (eq? (syntax-e #'print) 'print-values) (value-line #'value))
          (rebuild d (list (car (syntax-e d)) #'cwv (walk (caddr (syntax->list d)))
                           #`(#%plain-app #,(runtime 'worlds-on-line-procedure) '#,(value-line #'value) print)))]
         [_ (walk form)]))

     (list* (datum->syntax context `(#%require ,runtime-file))
            #`(#%plain-app #,(runtime 'worlds-stdout-start!))
            (map module-level forms)))))
