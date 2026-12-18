;;; Advent of Code 2016, Day 6
;;; https://adventofcode.com/2016/day/6

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (most-common rows column)
  (let* ((chars  (map (lambda (row) (string-ref row column)) rows))
         (counts (map (lambda (ch) (count (lambda (c) (eqv? c ch)) chars))
                      chars))
         (biggest (apply max counts)))
    (list-ref chars (list-index (lambda (n) (= n biggest)) counts))))

(define (part-1 input)
  (let ((rows (string-split input #\newline)))
    (list->string
     (map (lambda (i) (most-common rows i))
          (iota (string-length (car rows)))))))


(define (least-common rows column)
  (let* ((chars  (map (lambda (row) (string-ref row column)) rows))
         (counts (map (lambda (ch) (count (lambda (c) (eqv? c ch)) chars))
                      chars))
         (smallest (apply min counts)))
    (list-ref chars (list-index (lambda (n) (= n smallest)) counts))))

(define (part-2 input)
  (let ((rows (string-split input #\newline)))
    (list->string
     (map (lambda (i) (least-common rows i))
          (iota (string-length (car rows)))))))

(run-day 6 part-1 part-2
  #:tests
  '((1 "eedadn\ndrvtee\neandsr\nraavrd\natevrs\ntsrnev\nsdttsa\nrasrtv\nnssdts\nntnada\nsvetve\ntesnvt\nvntsnd\nvrdear\ndvrsen\nenarar" "easter")
    (1 "abc" "abc")
    (1 "xa\nya\nyb" "ya")
    (1 "qz\nab\nab" "ab")
    (2 "eedadn\ndrvtee\neandsr\nraavrd\natevrs\ntsrnev\nsdttsa\nrasrtv\nnssdts\nntnada\nsvetve\ntesnvt\nvntsnd\nvrdear\ndvrsen\nenarar" "advent")
    (2 "abc" "abc")
    (2 "xa\nya\nyb" "xb")
    (2 "qz\nab\nab" "qz")))
