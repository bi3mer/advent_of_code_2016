;;; Advent of Code 2016, Day 10
;;; https://adventofcode.com/2016/day/10

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (parse input)
  (let ((vals  '())
        (rules '()))
    (for-each
      (lambda (line)
        (match (string-split line #\space)
          (("value" x "goes" "to" "bot" y)
           (set! vals (cons (list (string->number x) (string->number y)) vals)))
          (("bot" b "gives" "low" "to" low-kind low-id "and" "high" "to" high-kind high-id)
           (set! rules (cons (list (string->number b)
                                   (list (string->symbol low-kind) (string->number low-id))
                                   (list (string->symbol high-kind) (string->number high-id)))
                             rules)))
          (_ (error "unrecognized line:" line))))
      (string-split input #\newline))
    (list vals rules)))

(define (give state target chip)
  (let ((held (or (assoc-ref state target) '())))
    (acons target (cons chip held) (alist-delete target state))))

(define (full-bot state)
  (find (lambda (entry)
          (and (eq? (caar entry) 'bot) (= 2 (length (cdr entry)))))
        state))

(define (fire state rules entry)
  (let* ((rule  (cdr (assv (cadar entry) rules)))
         (chips (cdr entry))
         (state (alist-delete (car entry) state)))
    (give (give state (car rule) (apply min chips))
          (cadr rule) (apply max chips))))

(define (start-state vals)
  (fold (lambda (v state) (give state `(bot ,(cadr v)) (car v)))
        '()
        vals))

(define (part-1 input)
  (let* ((parsed (parse input))
         (vals   (car parsed))
         (rules  (cadr parsed)))
    (let loop ((state (start-state vals)))
      (let ((entry (full-bot state)))
        (if (lset= = (cdr entry) '(17 61))
            (cadar entry)
            (loop (fire state rules entry)))))))

(define (part-2 input)
  (let* ((parsed (parse input))
         (vals   (car parsed))
         (rules  (cadr parsed)))
    (let loop ((state (start-state vals)))
      (let ((entry (full-bot state)))
        (if entry
            (loop (fire state rules entry))
            (* (car (assoc-ref state '(output 0)))
               (car (assoc-ref state '(output 1)))
               (car (assoc-ref state '(output 2)))))))))

(run-day 10 part-1 part-2
  #:tests
  '((1 "value 61 goes to bot 2\nbot 2 gives low to bot 1 and high to bot 0\nvalue 30 goes to bot 1\nbot 1 gives low to output 1 and high to bot 0\nbot 0 gives low to output 2 and high to output 0\nvalue 17 goes to bot 2" 2)
    (1 "value 61 goes to bot 2\nbot 2 gives low to bot 1 and high to bot 0\nvalue 17 goes to bot 1\nbot 1 gives low to output 1 and high to bot 0\nbot 0 gives low to output 2 and high to output 0\nvalue 2 goes to bot 2" 0)))
