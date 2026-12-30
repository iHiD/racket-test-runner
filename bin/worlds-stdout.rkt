#lang racket/base
;; The procedures that main.rkt calls, once bin/pass-stdout.rkt has rewritten
;; it, so that each print reaches the calls pipe as @stdout_written with the
;; line of main.rkt that printed it. bin/compile-program.rkt copies this file
;; into the program's folder.
(require racket/string)
(provide worlds-stdout-start! worlds-on-line worlds-on-line-procedure)

(define calls
  (let ([path (getenv "INTEROP_CALLS")])
    (and path (open-output-file path #:exists 'append))))

(define (escape text)
  (string-replace (string-replace (string-replace (string-replace text "\\" "\\\\") "\t" "\\t") "\n" "\\n") "\r" "\\r"))

(define (send line bytes)
  (unless (zero? (bytes-length bytes))
    (write-string (string-append "@stdout_written\t" line "\t" (escape (bytes->string/utf-8 bytes #\?)) "\n") calls)
    (flush-output calls)))

;; What the print that is running has written so far.
(define written (make-parameter #f))

;; Something written that no print the pass saw made, such as by a library,
;; names the innermost place in main.rkt that Racket knows, or no line.
(define (line-on-stack)
  (or (for/or ([place (in-list (continuation-mark-set->context (current-continuation-marks)))])
        (define where (cdr place))
        (and where
             (path? (srcloc-source where))
             (equal? (path->string (file-name-from-path* (srcloc-source where))) "main.rkt")
             (srcloc-line where)
             (number->string (srcloc-line where))))
      ""))

(define (file-name-from-path* path)
  (let-values ([(base name dir?) (split-path path)]) name))

;; Puts a port in place of the program's output that sends what is written to
;; it as @stdout_written. main.rkt calls this before its first form.
(define (worlds-stdout-start!)
  (when calls
    (current-output-port
     (make-output-port
      'stdout
      always-evt
      (lambda (bytes start end non-block? breakable?)
        (define piece (subbytes bytes start end))
        (define so-far (written))
        (if so-far
            (set-box! so-far (cons piece (unbox so-far)))
            (send (line-on-stack) piece))
        (- end start))
      void))))

;; Runs a print, such as display, and sends what it wrote as one event, with
;; its line.
(define (worlds-on-line line print . args)
  (if (or (not calls) (written))
      (apply print args)
      (let ([so-far (box '())])
        (dynamic-wind
         void
         (lambda () (parameterize ([written so-far]) (apply print args)))
         (lambda ()
           (send (number->string line) (apply bytes-append (reverse (unbox so-far))))
           (set-box! so-far '()))))))

;; A print passed as a value, as in (for-each displayln items).
(define (worlds-on-line-procedure line print)
  (lambda args (apply worlds-on-line line print args)))
