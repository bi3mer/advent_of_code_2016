;;; Advent of Code 2016, Day 4
;;; https://adventofcode.com/2016/day/4

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (part-1 input)
  'todo)

(define (part-2 input)
  'todo)

(run-day 4 part-1 part-2
  ;; Each test is (part input expected-answer).
  #:tests
  '(;; the examples from the puzzle, one room each: a real room adds its sector ID
    ;; a is most common (5), then b (3), then x y z tied at 1 in alphabetical order
    (1 "aaaaa-bbb-z-y-x-123[abxyz]" 123)
    ;; every letter tied at 1: alphabetical order decides
    (1 "a-b-c-d-e-f-g-h-987[abcde]" 987)
    ;; o is most common (3), then a, r tied at 2, then e, l tied at 1
    (1 "not-a-real-room-404[oarel]" 404)
    ;; a decoy: the checksum does not match, so it adds nothing
    (1 "totally-real-room-200[decoy]" 0)
    ;; all four together: 123 + 987 + 404 = 1514
    (1 "aaaaa-bbb-z-y-x-123[abxyz]\na-b-c-d-e-f-g-h-987[abcde]\nnot-a-real-room-404[oarel]\ntotally-real-room-200[decoy]" 1514)))
