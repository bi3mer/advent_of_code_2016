;;; Advent of Code 2016, Day 5
;;; https://adventofcode.com/2016/day/5

(use-modules (aoc runner)
             (aoc md5)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (interesting-password door-id index password)
  (if (eqv? (string-length password) 8)
    password
    (let ((hash (md5-hex (string-append door-id (number->string index)))))
      (if (string-prefix? "00000" hash)
        (interesting-password door-id (+ index 1) (string-append password (string (string-ref hash 5))))
        (interesting-password door-id (+ index 1) password)))))

(define (part-1 input)
  (interesting-password input 0 ""))

(define (interesting-password-2 door-id index password)
  (if (not (string-index password #\_))
    password
    (let* ((hash (md5-hex (string-append door-id (number->string index))))
           (pos  (string->number (string (string-ref hash 5)))))
      (if (and (string-prefix? "00000" hash)
               pos
               (< pos 8)
               (eqv? (string-ref password pos) #\_))
        (begin
          (string-set! password pos (string-ref hash 6))
          (interesting-password-2 door-id (+ index 1) password))
        (interesting-password-2 door-id (+ index 1) password)))))

(define (part-2 input)
  (interesting-password-2 input 0 (make-string 8 #\_)))

(run-day 5 part-1 part-2
  #:tests
  '((1 "abc" "18f47a30")
    (2 "abc" "05ace8e3")))
