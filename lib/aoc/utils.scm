;;; Helpers shared across puzzle solutions.

(define-module (aoc utils)
  #:export (clamp))

(define (clamp low n high) (max low (min high n)))
