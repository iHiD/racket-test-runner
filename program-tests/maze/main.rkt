#lang racket
(require "maze.rkt")

(move)
(turn-left)
(when (can-move?)
  (move))
(displayln "Finished")
