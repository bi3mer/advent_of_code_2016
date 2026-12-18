;;; Advent of Code 2016, Day 3
;;; https://adventofcode.com/2016/day/3

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

;; parsing
(define (parse-line line)
  (map string->number (string-tokenize line)))

(define (parse input)
  (map parse-line (string-split input #\newline)))

;; test if sides make a triangle
(define (triangle? lengths)
  (let ((sorted (sort lengths <)))
    (> (+ (first sorted) (second sorted)) (third sorted))))

(define (part-1 input)
  (apply + (map (lambda (t) (if (triangle? t) 1 0)) (parse input))))

(define (part-2 input)
  (let* ((rows (parse input))
         (triangles (append (map first rows) (map second rows) (map third rows)))
         (groups (map (lambda (i) (take (drop triangles (* 3 i)) 3))
                      (iota (/ (length triangles) 3)))))
    (apply + (map (lambda (t) (if (triangle? t) 1 0)) groups))))


(run-day 3 part-1 part-2
  ;; Each test is (part input expected-answer).
  #:tests
  '(;; the example from the puzzle: 5 + 10 is not larger than 25
    (1 "    5   10   25" 0)
    ;; a real triangle
    (1 "    3    4    5" 1)
    ;; two sides that add up to exactly the third are not "larger"
    (1 "    5   10   15" 0)
    ;; the longest side can come first
    (1 "   25    5   10" 0)
    ;; several lines, padded like the real input: 2 of the 4 are possible
    (1 "    3    4    5\n    5   10   25\n  785  516  744\n   10   15    5" 2)
    ;; the example from the puzzle: all 6 column triangles are possible
    (2 "  101  301  501\n  102  302  502\n  103  303  503\n  201  401  601\n  202  402  602\n  203  403  603" 6)
    ;; columns (5 10 25), (3 4 5), (3 4 5): 2 possible
    ;; (reading rows instead would give 1)
    (2 "    5    3    3\n   10    4    4\n   25    5    5" 2)
    ;; every row is impossible, every column is possible
    (2 "    1    1   10\n    1    1   10\n    1    1   10" 3)))
