;;; Advent of Code 2016, Day 9
;;; https://adventofcode.com/2016/day/9

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (get-count input)
  (if (string-null? input)
    0
    (if (eqv? (string-ref input 0) #\()
      (let* (
        (right (string-index input #\)))
        (split (string-split (substring input 1 right) #\x))
        (size  (string->number (car split)))
        (times (string->number (cadr split)))
        (total (* size times)))
          (+ total (get-count (string-drop input (+ 1 right size)))))
      (+ 1 (get-count (string-drop input 1))))))

(define (part-1 input)
  (get-count input))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (get-count-2 input)
  (if (string-null? input)
    0
    (if (eqv? (string-ref input 0) #\()
      (let* (
        (right (string-index input #\)))
        (split (string-split (substring input 1 right) #\x))
        (size  (string->number (car split)))
        (times (string->number (cadr split)))
        (total (* (get-count-2 (substring input (+ right 1) (+ right 1 size))) times)))
          (+ total (get-count-2 (string-drop input (+ 1 right size)))))
      (+ 1 (get-count-2 (string-drop input 1))))))

(define (part-2 input)
  (get-count-2 input))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(run-day 9 part-1 part-2
  ;; Each test is (part input expected-answer).
  #:tests
  '((1 "ADVENT" 6)
    (1 "A(1x5)BC" 7)
    (1 "(3x3)XYZ" 9)
    (1 "A(2x2)BCD(2x2)EFG" 11)
    (1 "(6x1)(1x3)A" 6)
    (1 "X(8x2)(3x3)ABCY" 18)
    (1 "" 0)
    (1 "(2x3)AB" 6)
    (1 "(1x2)A(1x3)B" 5)
    (1 "(3x2)ABC(1x2)D" 8)
    (1 "(10x2)ABCDEFGHIJK" 21)
    (1 "(1x12)A" 12)
    (1 "(5x2)(1x2)Z" 11)
    (2 "(3x3)XYZ" 9)
    (2 "X(8x2)(3x3)ABCY" 20)
    (2 "(27x12)(20x12)(13x14)(7x10)(1x12)A" 241920)
    (2 "(25x3)(3x3)ABC(2x3)XY(5x2)PQRSTX(18x9)(3x2)TWO(5x7)SEVEN" 445)
    (2 "" 0)
    (2 "ADVENT" 6)
    (2 "A(1x5)BC" 7)
    (2 "(6x1)(1x3)A" 3)
    (2 "(10x2)(2x3)ABCDEF" 19)
    (2 "(7x2)(1x12)AB" 25)
    (2 "(12x2)(7x2)(1x2)AB" 12)))
