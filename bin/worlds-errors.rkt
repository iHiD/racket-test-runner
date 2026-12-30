#lang racket/base
;; The key that bin/pass-errors.rkt marks each step of main.rkt with, and what
;; sends an error that nothing catches to the calls pipe. bin/compile-program.rkt
;; copies this file into the program's folder.
(require racket/string)
(provide worlds-error-place worlds-error-function worlds-errors-start!)

(define worlds-error-place (make-continuation-mark-key 'worlds-error-place))
(define worlds-error-function (make-continuation-mark-key 'worlds-error-function))

;; The innermost place in each function that was running, innermost first, as
;; a line, a column and the function's name. Each function's body has a mark
;; with its name, outside the marks of its steps.
(define (places-in marks)
  (let loop ([frames (continuation-mark-set->list* marks (list worlds-error-place worlds-error-function))]
             [place #f])
    (cond
      [(null? frames) (if place (list (vector (vector-ref place 0) (vector-ref place 1) "")) '())]
      [else
       (define frame (car frames))
       (define place* (or place (vector-ref frame 0)))
       (define function (vector-ref frame 1))
       (if function
           (append (if place* (list (vector (vector-ref place* 0) (vector-ref place* 1) function)) '())
                   (loop (cdr frames) #f))
           (loop (cdr frames) place*))])))

(define (escape text)
  (string-replace (string-replace (string-replace (string-replace text "\\" "\\\\") "\t" "\\t") "\n" "\\n") "\r" "\\r"))

(define (send calls fields)
  (write-string (string-join (map escape fields) "\t") calls)
  (newline calls)
  (flush-output calls))

(define (type-of value)
  (cond
    [(struct? value) (regexp-replace #rx"^struct:" (symbol->string (vector-ref (struct->vector value) 0)) "")]
    [(exn? value) (regexp-replace #rx"^struct:" (symbol->string (vector-ref (struct->vector value) 0)) "")]
    [else ""]))

;; Racket calls the error display handler for an error that nothing catches.
;; This one sends @error_raised, then one @error_frame_added for each marked
;; place, innermost first, then prints the error as Racket does.
(define (worlds-errors-start!)
  (define path (getenv "INTEROP_CALLS"))
  (when path
    (define display-error (error-display-handler))
    (error-display-handler
     (lambda (message value)
       (define printed
         (let ([port (open-output-string)])
           (parameterize ([current-error-port port]) (display-error message value))
           (get-output-string port)))
       (with-handlers ([(lambda (e) #t) void])
         (define places
           (places-in (if (exn? value) (exn-continuation-marks value) (current-continuation-marks))))
         (define innermost (and (pair? places) (car places)))
         (call-with-output-file path #:exists 'append
           (lambda (calls)
             (send calls
                   (append (list "@error_raised" "runtime"
                                 (if innermost (number->string (vector-ref innermost 0)) "")
                                 (if (exn? value) (type-of value) "")
                                 (if (exn? value) (exn-message value) message))
                           (if innermost (list "file" "main.rkt") '())
                           (if (and innermost (vector-ref innermost 1))
                               (list "start_column" (number->string (vector-ref innermost 1)))
                               '())
                           ;; The places in Racket's message are named from the program's folder.
                           (list "raw" (string-trim (string-replace printed (path->string (current-directory)) "")
                                                    #:left? #f))))
             (for ([place (in-list places)])
               (send calls (list "@error_frame_added" (number->string (vector-ref place 0)) "main.rkt"
                                 (vector-ref place 2)))))))
       (write-string printed (current-error-port))))))
