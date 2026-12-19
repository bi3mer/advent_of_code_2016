;;; Advent of Code 2016, Day 10
;;; https://adventofcode.com/2016/day/10

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (part-1 input)
  'todo)

(define (part-2 input)
  'todo)

(run-day 10 part-1 part-2
  #:tests
  '((1 "value 61 goes to bot 2\nbot 2 gives low to bot 1 and high to bot 0\nvalue 30 goes to bot 1\nbot 1 gives low to output 1 and high to bot 0\nbot 0 gives low to output 2 and high to output 0\nvalue 17 goes to bot 2" 2)
    (1 "value 61 goes to bot 2\nbot 2 gives low to bot 1 and high to bot 0\nvalue 17 goes to bot 1\nbot 1 gives low to output 1 and high to bot 0\nbot 0 gives low to output 2 and high to output 0\nvalue 2 goes to bot 2" 0)))
