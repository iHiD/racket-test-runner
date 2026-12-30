#lang racket/base
;; The pass that lets an error say where in main.rkt it happened. Racket's own
;; list of the places that are running names functions more often than lines,
;; so this puts a continuation mark with its line and column on each form that
;; runs as a step of its own, and one with the function's name on each
;; function's body. The module starts with a call to
;; worlds-errors-start!, which sends an error that nothing catches as data.
;; bin/compile-program.rkt runs this pass, and calls compile-failed if main.rkt
;; doesn't compile. The procedures are in bin/worlds-errors.rkt.
(require racket/string
         syntax/kerncase
         "rewrite-common.rkt"
         (for-template racket/base))
(provide pass runtime-file compile-failed)

(define runtime-file "worlds-errors.rkt")

(define (pass module-stx main)
  (with-module-body
   module-stx
   (lambda (forms)
     (define context (module-context forms main))
     (define (runtime name) (datum->syntax context name))
     (define key (runtime 'worlds-error-place))
     (define function-key (runtime 'worlds-error-function))

     (define (mark stx function)
       (define line (line-of stx main))
       (if line
           #`(with-continuation-mark #,key (vector '#,line '#,(column-of stx)) #,(walk stx function))
           (walk stx function)))

     (define (function-body name body)
       (list #`(with-continuation-mark #,function-key '#,name (let-values () #,@(marks-of body name)))))
     (define (marks-of forms function) (map (lambda (form) (mark form function)) (syntax->list forms)))

     (define (column-of stx)
       (and (equal? (syntax-source stx) main) (syntax-column stx) (add1 (syntax-column stx))))

     (define (name-of id lambda-stx)
       (cond
         [id (symbol->string (syntax-e id))]
         [(syntax-property lambda-stx 'inferred-name)
          => (lambda (name) (if (symbol? name) (symbol->string name) ""))]
         [else ""]))

     (define (walk stx function [name #f])
       (define d (disarm stx))
       (define (again new) (rebuild d new))
       (define (marks forms function) (map (lambda (form) (mark form function)) (syntax->list forms)))
       (define (walk-all forms) (map (lambda (form) (walk form function)) (syntax->list forms)))
       (define (clauses ids-list rhs-list)
         (for/list ([ids (in-list (syntax->list ids-list))] [rhs (in-list (syntax->list rhs-list))])
           (define ids* (syntax->list ids))
           (list ids (if (= (length ids*) 1) (walk rhs function (car ids*)) (mark rhs function)))))
       (kernel-syntax-case d #f
         [(#%plain-lambda formals . body)
          (again (list* (car (syntax-e d)) #'formals (function-body (name-of name d) #'body)))]
         [(case-lambda [formals . body] ...)
          (again (cons (car (syntax-e d))
                       (for/list ([formals (in-list (syntax->list #'(formals ...)))]
                                  [body (in-list (syntax->list #'(body ...)))])
                         (list* formals (function-body (name-of name d) body)))))]
         [(if test then else)
          (again (list (car (syntax-e d)) (walk #'test function) (mark #'then function) (mark #'else function)))]
         [(begin . forms) (again (cons (car (syntax-e d)) (marks #'forms function)))]
         [(begin0 . forms) (again (cons (car (syntax-e d)) (marks #'forms function)))]
         [(let-values ([ids rhs] ...) . body)
          (again (list* (car (syntax-e d)) (clauses #'(ids ...) #'(rhs ...)) (marks #'body function)))]
         [(letrec-values ([ids rhs] ...) . body)
          (again (list* (car (syntax-e d)) (clauses #'(ids ...) #'(rhs ...)) (marks #'body function)))]
         [(set! id value) (again (list (car (syntax-e d)) #'id (walk #'value function)))]
         [(with-continuation-mark . parts) (again (cons (car (syntax-e d)) (walk-all #'parts)))]
         [(#%plain-app . parts) (again (cons (car (syntax-e d)) (walk-all #'parts)))]
         [(#%expression e) (again (list (car (syntax-e d)) (walk #'e function)))]
         [_ stx]))

     (define (module-level form)
       (define d (disarm form))
       (kernel-syntax-case d #f
         [(define-values (id ...) value)
          (let ([ids (syntax->list #'(id ...))])
            (rebuild d (list (car (syntax-e d)) #'(id ...)
                             (if (= (length ids) 1)
                                 (let ([walked (walk #'value "" (car ids))])
                                   (if (line-of d main)
                                       #`(with-continuation-mark #,key (vector '#,(line-of d main) '#,(column-of d)) #,walked)
                                       walked))
                                 (mark #'value "")))))]
         [(define-syntaxes . _) form]
         [(#%require . _) form]
         [(#%provide . _) form]
         [(#%declare . _) form]
         [(begin-for-syntax . _) form]
         [(module . _) form]
         [(module* . _) form]
         ;; `#lang racket` prints the value of each expression at the top of the module,
         ;; from a function of its own that is no function of the student's.
         [(#%plain-app cwv (#%plain-lambda () . body) print)
          (and (identifier? #'print) (eq? (syntax-e #'print) 'print-values))
          (let* ([thunk (disarm (caddr (syntax->list d)))]
                 [parts (syntax->list thunk)])
            (rebuild d (list (car (syntax-e d)) #'cwv
                             (rebuild thunk (list* (car parts) (cadr parts) (marks-of #'body "")))
                             #'print)))]
         [_ (mark form "")]))

     (list* (datum->syntax context `(#%require ,runtime-file))
            #`(#%plain-app #,(runtime 'worlds-errors-start!))
            (map module-level forms)))))

(define (escape text)
  (string-replace (string-replace (string-replace (string-replace text "\\" "\\\\") "\t" "\\t") "\n" "\\n") "\r" "\\r"))

;; Sends the error that stopped main.rkt compiling. Racket's message starts
;; with the place, as in "main.rkt:4:1: walk: unbound identifier".
(define (compile-failed exn)
  (define path (getenv "INTEROP_CALLS"))
  (when path
    (define place
      (for/first ([where (in-list (if (exn:srclocs? exn) ((exn:srclocs-accessor exn) exn) '()))]
                  #:when (and (srcloc-line where) (path? (srcloc-source where))
                              (regexp-match? #rx"main\\.rkt$" (path->string (srcloc-source where)))))
        where))
    (define type (symbol->string (vector-ref (struct->vector exn) 0)))
    (define message (regexp-replace #rx"^[^ ]*main\\.rkt:[0-9]+:[0-9]+: " (exn-message exn) ""))
    (define kind (if (or (exn:fail:syntax? exn) (exn:fail:read? exn)) "syntax" "compile"))
    (call-with-output-file path #:exists 'append
      (lambda (calls)
        (write-string
         (string-join
          (append (list "@error_raised" kind (if place (number->string (srcloc-line place)) "")
                        (regexp-replace #rx"^struct:" type "") (escape message))
                  (if place
                      (list "file" "main.rkt" "start_column" (number->string (add1 (srcloc-column place))))
                      '())
                  (list "raw" (escape (exn-message exn))))
          "\t")
         calls)
        (newline calls)))))
