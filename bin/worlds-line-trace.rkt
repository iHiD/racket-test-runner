#lang racket/base
;; The procedures that main.rkt calls as it runs, once bin/pass-lines.rkt has
;; rewritten it. bin/compile-program.rkt copies this file into the program's
;; folder.
(require racket/string)
(provide worlds-line-started worlds-variable-changed)

(define line-limit 10000)
(define value-limit 100)

(define calls
  (let ([path (getenv "INTEROP_CALLS")])
    (and path (open-output-file path #:exists 'append))))

(define lines 0)
(define last-line #f)
(define last-change #f)
(define stopped (not calls))

(define (escape text)
  (string-replace (string-replace (string-replace (string-replace text "\\" "\\\\") "\t" "\\t") "\n" "\\n") "\r" "\\r"))

(define (send . fields)
  (write-string (string-join fields "\t") calls)
  (newline calls)
  (flush-output calls))

;; Sends that a line is about to run. A function's first line is sent each time
;; the function is called, unless it is already the last line sent. Every call
;; counts towards the limit, so a loop written on one line stops too.
(define (worlds-line-started line [entering #f])
  (unless stopped
    (set! lines (add1 lines))
    (cond
      [(> lines line-limit)
       (set! stopped #t)
       (send "@lines_stopped" (number->string line))]
      [(not (and entering (eqv? line last-line)))
       (set! last-line line)
       (set! last-change #f)
       (send "@line_started" (number->string line))])))

(define (text value)
  (define printed (let ([port (open-output-string)]) (print value port) (get-output-string port)))
  (if (> (string-length printed) value-limit) (substring printed 0 value-limit) printed))

;; Sends that a line gave a variable this value. Procedures are left out,
;; because they are definitions, and the student didn't set them as values. A
;; macro such as `for` can bind the same variable twice in a row, and the
;; second is left out.
(define (worlds-variable-changed line name value)
  (unless (or stopped (procedure? value))
    (define change (list line name (text value)))
    (unless (equal? change last-change)
      (set! last-change change)
      (send "@variable_changed" (number->string line) (escape (symbol->string name)) (escape (caddr change))))))
