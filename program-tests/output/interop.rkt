#lang racket/base
(provide exec-interop)

;; The exit handler is read here, before the student's code runs, so the student's code can't replace it.
(define stop (exit-handler))
(define lock (make-semaphore 1))

(define (pipe variable open)
  (define path (getenv variable))
  (unless path
    (eprintf "INTEROP_CALLS and INTEROP_REPLIES must name the two pipes.\n")
    (stop 1))
  (open path))

(define calls (pipe "INTEROP_CALLS" (lambda (path) (open-output-file path #:exists 'append))))
(define replies (pipe "INTEROP_REPLIES" open-input-file))

(define (text value)
  (cond
    [(string? value) value]
    [(boolean? value) (if value "true" "false")]
    [else (format "~a" value)]))

;; Sends a call with the line of the student's code that made it, and returns the reply's value.
(define (exec-interop name line . args)
  (call-with-semaphore
   lock
   (lambda ()
     (write-string (text name) calls)
     (for-each (lambda (part) (write-string "\t" calls) (write-string (text part) calls))
               (cons line args))
     (newline calls)
     (flush-output calls)
     (define reply (read-line replies))
     (define parts (if (string? reply) (regexp-match #rx"^([^\t]*)\t?(.*)$" reply) '("" "" "")))
     (case (cadr parts)
       [("ok") (caddr parts)]
       [("done") (stop 0)]
       [else (stop 1)]))))

(void (exec-interop "program_started" 0))
