;;; Advent of Code 2016, Day 10
;;; https://adventofcode.com/2016/day/10

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (parse input bots)
  (map
    (lambda (line)
      (match (string-split line #\space)
        (("value" x "goes" "to" "bot" y)
         (let ((chip (string->number x))
               (bot  (string->number y)))
           (hash-set! bots bot (cons chip (hash-ref bots bot '())))))
        (("bot" b "gives" "low" "to" low-kind low-id "and" "high" "to" high-kind high-id)
         'todo)
        (_ (error "unrecognized line:" line))))
    (string-split input #\newline)))

(define (part-1 input)
  (let ((bots (make-hash-table)))
    (parse input bots)
    (display (filter (lambda (entry)
                       (or (memv 61 (cdr entry)) (memv 17 (cdr entry))))
                     (hash-map->list cons bots)))
    (newline)
    'todo))

(define (part-2 input)
  'todo)

(run-day 10 part-1 part-2
  #:tests
  '((1 "value 61 goes to bot 2\nbot 2 gives low to bot 1 and high to bot 0\nvalue 30 goes to bot 1\nbot 1 gives low to output 1 and high to bot 0\nbot 0 gives low to output 2 and high to output 0\nvalue 17 goes to bot 2" 2)
    (1 "value 61 goes to bot 2\nbot 2 gives low to bot 1 and high to bot 0\nvalue 17 goes to bot 1\nbot 1 gives low to output 1 and high to bot 0\nbot 0 gives low to output 2 and high to output 0\nvalue 2 goes to bot 2" 0)))
