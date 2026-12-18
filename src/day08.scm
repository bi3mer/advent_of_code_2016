;;; Advent of Code 2016, Day 8
;;; https://adventofcode.com/2016/day/8

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (turn-on s row col)
  (array-set! s #t row col))

(define (rect s row col)
  (for-each
    (lambda (r)
      (for-each
        (lambda (c) (turn-on s r c))
        (iota col)))
    (iota row)))

(define (rotate-row s y n)
  (let (
    (old (map (lambda (c) (array-ref s y c) (iota 50))))
    (for-each
      (lambda (c v) (array-set! s v y (modulo (+ c n) 50)))
      (iota 50)
      old))))

(define (rotate-col s x n)
  )

(define (count-on s)
  (fold (lambda (x acc) (if x (+ acc 1) acc))
    0
    (apply append (array->list s))))

(define (part-1 input)
  (let ((screen (make-array #f 6 50)))
    (for-each
      (lambda (line)
        (match (string-split line #\space)
          (("rect" size)
           (let* (
            (s (string-split size #\x))
            (cols (string->number (car s)))
            (rows (string->number (cadr s))))
              (rect screen rows cols)))
          (("rotate" "row" y "by" n)
            (rotate-row
              screen
              (string->number (string-drop y 2))
              (string->number n)))
          (("rotate" "column" x "by" n)
            (rotate-col
              screen
              (string->number (string-drop x 2))
              (string->number n)))))
      (string-split input #\newline))
    (count-on screen)))

(define (part-2 input)
  'todo)

(run-day 8 part-1 part-2
  #:tests
  '((1 "rect 3x2\nrotate column x=1 by 1\nrotate row y=0 by 4\nrotate column x=1 by 1" 6)
    (1 "rect 1x1" 1)
    (1 "rect 50x6" 300)
    (1 "rect 3x3\nrect 2x2" 9)
    (1 "rect 2x2\nrotate row y=0 by 1\nrect 2x2" 5)
    (1 "rect 2x2\nrotate column x=0 by 1\nrect 2x2" 5)
    (1 "rect 1x1\nrotate row y=0 by 49\nrect 1x1" 2)
    (1 "rect 1x1\nrotate row y=0 by 50\nrect 1x1" 1)
    (1 "rect 1x1\nrotate column x=0 by 5\nrect 1x1" 2)
    (1 "rect 1x1\nrotate column x=0 by 6\nrect 1x1" 1)
    (1 "rect 1x6\nrotate column x=0 by 3\nrect 1x6" 6)
    (1 "rect 50x1\nrotate row y=0 by 17\nrect 50x1" 50)))
