#lang racket/base
;; The pass that makes main.rkt send each line that starts and each variable
;; that a line sets, as it runs. bin/compile-program.rkt runs it, and the
;; rewritten code calls the procedures in bin/worlds-line-trace.rkt.
(require racket/list
         syntax/kerncase
         "rewrite-common.rkt"
         (for-template racket/base))
(provide pass runtime-file)

(define runtime-file "worlds-line-trace.rkt")

(define (pass module-stx main)
  (with-module-body
   module-stx
   (lambda (forms)
     (define context (module-context forms main))
     (define (runtime name) (datum->syntax context name))
     (define (line stx) (line-of stx main))

     (define (started n) #`(#%plain-app #,(runtime 'worlds-line-started) '#,n))
     (define (entered n) #`(#%plain-app #,(runtime 'worlds-line-started) '#,n '#t))
     (define (changed n id value)
       #`(#%plain-app #,(runtime 'worlds-variable-changed) '#,n '#,(syntax-e id) #,value))

     ;; A conditional's line is its test's, and a `let` with no bindings has
     ;; the line of its first form, because `cond` and `when` make these with
     ;; the line of the `cond`.
     (define (step-line stx before)
       (kernel-syntax-case (disarm stx) #f
         [(if test then else) (or (line #'test) (line stx) before)]
         [(begin first . _) (step-line #'first before)]
         [(let-values () first . _) (step-line #'first before)]
         ;; A continuation mark, such as one that another pass put around a form, adds no step.
         [(with-continuation-mark key value body) (step-line #'body before)]
         ;; `#lang racket` prints the value of each expression at the top of the module.
         [(#%plain-app cwv (#%plain-lambda () first) print)
          (and (identifier? #'print) (eq? (syntax-e #'print) 'print-values))
          (step-line #'first before)]
         [_ (or (line stx) before)]))

     ;; A form that runs as a step of its own starts its line, unless the step
     ;; before it was on the same line.
     (define (step stx before)
       (define n (step-line stx #f))
       (if (and n (not (eqv? n before)))
           #`(begin #,(started n) #,(walk stx n))
           (walk stx before)))

     (define (steps forms before)
       (let loop ([forms forms] [before before])
         (if (null? forms)
             '()
             (cons (step (car forms) before)
                   (loop (cdr forms) (step-line (car forms) before))))))

     ;; A value that is sent against its line as it is bound. A function is no
     ;; value the student set, and it is left alone, so it keeps its name.
     (define (function? stx)
       (kernel-syntax-case (disarm stx) #f
         [(#%plain-lambda . _) #t]
         [(case-lambda . _) #t]
         [(with-continuation-mark key value body) (function? #'body)]
         [_ #f]))
     (define (bound n ids value)
       (define named (filter (lambda (id) (student-name? id main)) ids))
       (cond
         [(or (not n) (null? named) (function? value)) value]
         [(= (length ids) 1)
          (with-syntax ([(v) (generate-temporaries '(v))])
            #`(let-values ([(v) #,value]) #,(changed n (car ids) #'v) v))]
         [else
          (with-syntax ([(v ...) (generate-temporaries ids)])
            #`(let-values ([(v ...) #,value])
                #,@(for/list ([id (in-list ids)] [v (in-list (syntax->list #'(v ...)))]
                              #:when (student-name? id main))
                     (changed n id v))
                (values v ...)))]))

     (define (formals-ids formals)
       (let loop ([f (syntax-e formals)])
         (cond
           [(null? f) '()]
           [(identifier? f) (list f)]
           [(syntax? f) (loop (syntax-e f))]
           [(pair? f) (append (loop (car f)) (loop (cdr f)))]
           [else '()])))

     ;; Each time a function is called, its line starts, then its parameters
     ;; are sent against that line.
     (define (function-body n formals body)
       (define ids (filter (lambda (id) (student-name? id main)) (formals-ids formals)))
       (if n
           (append (list (entered n))
                   (for/list ([id (in-list ids)]) (changed n id id))
                   (steps body n))
           (steps body #f)))

     (define (bindings clauses before)
       (let loop ([clauses clauses] [before before])
         (if (null? clauses)
             (values '() before)
             (syntax-case (car clauses) ()
               [[(id ...) rhs]
                (let ([n (step-line #'rhs before)])
                  (define-values (rest after) (loop (cdr clauses) n))
                  (values (cons #`[(id ...) #,(bound n (syntax->list #'(id ...)) (step #'rhs before))] rest)
                          after))]))))

     (define (walk stx current)
       (define d (disarm stx))
       (define (again new) (rebuild d new))
       (kernel-syntax-case d #f
         [(#%plain-lambda formals . body)
          (again (list* (car (syntax-e d)) #'formals (function-body (line d) #'formals (syntax->list #'body))))]
         [(case-lambda [formals . body] ...)
          (again (cons (car (syntax-e d))
                       (for/list ([formals (in-list (syntax->list #'(formals ...)))]
                                  [body (in-list (syntax->list #'(body ...)))])
                         (list* formals (function-body (line d) formals (syntax->list body))))))]
         [(if test then else)
          (let ([after (or (line #'test) current)])
            (again (list (car (syntax-e d)) (walk #'test current) (step #'then after) (step #'else after))))]
         [(begin form ...)
          (again (cons (car (syntax-e d)) (steps (syntax->list #'(form ...)) current)))]
         [(begin0 form ...)
          (again (cons (car (syntax-e d)) (steps (syntax->list #'(form ...)) current)))]
         [(let-values (clause ...) . body)
          (let-values ([(clauses after) (bindings (syntax->list #'(clause ...)) current)])
            (again (list* (car (syntax-e d)) clauses (steps (syntax->list #'body) after))))]
         [(letrec-values (clause ...) . body)
          (let-values ([(clauses after) (bindings (syntax->list #'(clause ...)) current)])
            (again (list* (car (syntax-e d)) clauses (steps (syntax->list #'body) after))))]
         [(set! id value)
          (let ([n (or (line d) current)])
            (if (and n (student-name? #'id main))
                #`(begin #,(again (list (car (syntax-e d)) #'id (walk #'value current)))
                         #,(changed n #'id #'id))
                (again (list (car (syntax-e d)) #'id (walk #'value current)))))]
         [(with-continuation-mark key value body)
          (again (list (car (syntax-e d)) (walk #'key current) (walk #'value current) (walk #'body current)))]
         [(#%plain-app cwv (#%plain-lambda () . body) print)
          (and (identifier? #'print) (eq? (syntax-e #'print) 'print-values))
          (let* ([thunk (disarm (caddr (syntax->list d)))]
                 [parts (syntax->list thunk)])
            (again (list (car (syntax-e d)) #'cwv
                         (rebuild thunk (list* (car parts) (cadr parts) (steps (syntax->list #'body) current)))
                         #'print)))]
         [(#%plain-app . parts)
          (again (cons (car (syntax-e d)) (for/list ([part (in-list (syntax->list #'parts))]) (walk part current))))]
         [(#%expression e)
          (again (list (car (syntax-e d)) (walk #'e current)))]
         [_ stx]))

     (define last-line #f)
     (define (module-level form)
       (define d (disarm form))
       (kernel-syntax-case d #f
         [(define-values (id ...) value)
          (let* ([n (step-line #'value (line d))]
                 [defined (rebuild d (list (car (syntax-e d)) #'(id ...)
                                           (bound n (syntax->list #'(id ...)) (walk #'value n))))])
            (begin0
              (if (and n (not (eqv? n last-line)))
                  (list (started n) defined)
                  (list defined))
              (set! last-line (or n last-line))))]
         [(define-syntaxes . _) (list form)]
         [(#%require . _) (list form)]
         [(#%provide . _) (list form)]
         [(#%declare . _) (list form)]
         [(begin-for-syntax . _) (list form)]
         [(module . _) (list form)]
         [(module* . _) (list form)]
         [_
          (let ([n (step-line form #f)])
            (begin0
              (list (step form last-line))
              (set! last-line (or n last-line))))]))

     (cons (datum->syntax context `(#%require ,runtime-file))
           (append-map module-level forms)))))
