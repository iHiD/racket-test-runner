#lang racket
(require "maze.rkt")

(define (count-down n)
  (if (= n 0)
      (/ 1 n)
      (+ 1 (count-down (- n 1)))))

(move)
(count-down 1)
