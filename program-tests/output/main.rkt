#lang racket
(require "maze.rkt")

(define (greet name)
  (display "Hello, ")
  (display name))

(greet "maze")
(newline)
(move)
(write "a\tb")
(printf "~a moves~n" 2)
(for-each display (list 1 2))
(* 6 7)
