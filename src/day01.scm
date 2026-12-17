;;; Advent of Code 2016, Day 1
;;; https://adventofcode.com/2016/day/1

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

;; directions
(define north '(0 . 1))
(define east  '(1 . 0))
(define south '(0 . -1))
(define west  '(-1 . 0))

;; helpers
; car is the worst name
(define (x-position point) (car point))

; so is cdr
(define (y-position point) (cdr point))

; manhattan-distance tells you what it means!
(define (manhattan-distance position)
  (+ (abs (x-position position))
     (abs (y-position position))))

;; string char at position 0 and number after it
(define (parse-instruction s)
  (cons (string-ref s 0)
        (string->number (substring s 1))))

;; input is split by comma, then trimmed, and then parsed with parse-instruction
(define (parse input)
  (map (compose parse-instruction string-trim)
       (string-split input #\,)))

;; turn based on input type
; turn right table
(define (turn-right heading)
  (cond ((equal? heading north) east)
        ((equal? heading east)  south)
        ((equal? heading south) west)
        ((equal? heading west)  north)))

; turn left table
(define (turn-left heading)
  (cond ((equal? heading north) west)
        ((equal? heading west)  south)
        ((equal? heading south) east)
        ((equal? heading east)  north)))

; main turn function if "R" turn-right else turn-left
(define (turn letter heading)
  (if (char=? letter #\R)
      (turn-right heading)
      (turn-left heading)))

;; move based on current position and direction
(define (move n heading position)
  (cons (+ (x-position position) (* n (x-position heading)))
        (+ (y-position position) (* n (y-position heading)))))

;; move one step forward in a very unclear manner
(define (step instruction walker)
  (let ((heading (turn (car instruction) (cdr walker))))
    (cons (move (cdr instruction) heading (car walker))
          heading)))

;; start at the origin facing north
(define start (cons '(0 . 0) north))

;; Find the first repeat (note this will error out if used generally, but that isn't a
;; problem in this context.)
(define (first-repeat items seen)
  (let ((item (car items)))
    (if (member item seen)
        item
        (first-repeat (cdr items) (cons item seen)))))

;; Return a list of every visited position
(define (walk-blocks n heading position)
  (if (= n 0)
      '()
      (let ((next (move 1 heading position)))
        (cons next (walk-blocks (- n 1) heading next)))))

;;
(define (visited instructions heading position)
  (if (null? instructions)
      '()
      (let* ((instruction (car instructions))
             (new-heading (turn (car instruction) heading))
             (blocks (walk-blocks (cdr instruction) new-heading position)))
        (append blocks
          (visited (cdr instructions) new-heading (last blocks))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define (part-1 input)
  (manhattan-distance (car (fold step start (parse input)))))

(define (part-2 input)
  (let ((path (cons (car start) (visited (parse input) (cdr start) (car start)))))
    (manhattan-distance (first-repeat path '()))))

(run-day 1 part-1 part-2
  ;; Each test is (part input expected-answer).
  #:tests
  '((1 "R2, L3" 5)
    (1 "R2, R2, R2" 2)
    (1 "R5, L5, R5, R3" 12)
    (2 "R8, R4, R4, R8" 4)))
