;;; Advent of Code 2016, Day 2
;;; https://adventofcode.com/2016/day/2

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

;; part 1 keypad
(define keypad-1 '((0 0 0 0 0)
                 (0 1 2 3 0)
                 (0 4 5 6 0)
                 (0 7 8 9 0)
                 (0 0 0 0 0)))

;; part 2 keypad
(define keypad-2 '((0 0 0 0 0 0 0)
                   (0 0 0 1 0 0 0)
                   (0 0 2 3 4 0 0)
                   (0 5 6 7 8 9 0)
                   (0 0 A B C 0 0)
                   (0 0 0 D 0 0 0)
                   (0 0 0 0 0 0 0)))

;; position helpers
(define (x-position point) (car point))
(define (y-position point) (cdr point))

;; how to get a key from a given keypad
(define (key keys row col)
  (list-ref (list-ref keys row) col))

;; read in the input line by line and conver to a list
(define (parse input)
  (map string->list (string-split input #\newline)))

;; move in the direction of the instruction (up, down, left, right) if possible
(define (move keys ch pos)
  (let* ((x (x-position pos))
         (y (y-position pos))
         (next (case ch
                 ((#\U) (cons x (- y 1)))
                 ((#\D) (cons x (+ y 1)))
                 ((#\L) (cons (- x 1) y))
                 ((#\R) (cons (+ x 1) y)))))
    (if (eqv? 0 (key keys (y-position next) (x-position next)))
        pos
        next)))

;; read line and move along
(define (follow-line keys line pos)
  (fold (lambda (ch p) (move keys ch p)) pos line))

;; follow each line in order, starting where the last one ended
(define (follow-all keys lines pos)
  (if (null? lines)
      '()
      (let ((end (follow-line keys (car lines) pos)))
        (cons end (follow-all keys (cdr lines) end)))))

;; construct pass code for part 1
(define (part-1 input)
  (let ((ends (follow-all keypad-1 (parse input) '(2 . 2))))
    (string-concatenate
     (map (lambda (p) (number->string (key keypad-1 (y-position p) (x-position p))))
          ends))))

(define (part-2 input)
  (let ((ends (follow-all keypad-2 (parse input) '(1 . 3))))
    (string-concatenate
     (map (lambda (p) (format  #f "~a" (key keypad-2 (y-position p) (x-position p))))
          ends))))

(run-day 2 part-1 part-2
  ;; Each test is (part input expected-answer).
  #:tests
  '((1 "ULL\nRRDDD\nLURDL\nUUUUD" "1985")
    (2 "ULL\nRRDDD\nLURDL\nUUUUD" "5DB3")))
