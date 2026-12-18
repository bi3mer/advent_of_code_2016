;;; Advent of Code 2016, Day 7
;;; https://adventofcode.com/2016/day/7

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (part-1 input)
  'todo)

(define (part-2 input)
  'todo)

(run-day 7 part-1 part-2
  #:tests
  '((1 "abba[mnop]qrst" 1)
    (1 "abcd[bddb]xyyx" 0)
    (1 "aaaa[qwer]tyui" 0)
    (1 "ioxxoj[asdfgh]zxcvbn" 1)
    (1 "abba[mnop]qrst\nabcd[bddb]xyyx\naaaa[qwer]tyui\nioxxoj[asdfgh]zxcvbn" 2)
    (1 "abcd[efgh]ijkl[mnop]qrxxr" 1)
    (1 "abba[efgh]ijkl[mnnm]opqr" 0)
    (1 "xyyx[aaaa]qrst" 1)
    (1 "qwab[xyz]baqw" 0)
    (1 "zab[ba]baz" 0)))
