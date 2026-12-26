#lang racket/base
(require (for-syntax racket/base) "interop.rkt")
(provide move turn-left turn-right can-move? can-turn-left? can-turn-right?)

;; Each function is a macro, so that a call carries the line of the code that makes it.
;; The name on its own is a function, so it can be passed as a value.
(define-syntax-rule (define-world-function name (arg ...) call convert)
  (define-syntax (name stx)
    (with-syntax ([line (or (syntax-line stx) 0)])
      (syntax-case stx ()
        [(_ arg ...) #'(convert (exec-interop call line arg ...))]
        [_ (identifier? stx) #'(lambda (arg ...) (convert (exec-interop call line arg ...)))]))))

(define (true? reply) (string=? reply "true"))

;; Moves the character one cell forward.
(define-world-function move () "move" void)

;; Turns the character 90 degrees to its left.
(define-world-function turn-left () "turn_left" void)

;; Turns the character 90 degrees to its right.
(define-world-function turn-right () "turn_right" void)

;; Says whether the cell ahead of the character is free.
(define-world-function can-move? () "can_move" true?)

;; Says whether the cell to the character's left is free.
(define-world-function can-turn-left? () "can_turn_left" true?)

;; Says whether the cell to the character's right is free.
(define-world-function can-turn-right? () "can_turn_right" true?)
