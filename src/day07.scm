;;; Advent of Code 2016, Day 7
;;; https://adventofcode.com/2016/day/7

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))

(define (is-abba? input)
  (and (eqv? (string-ref input 0) (string-ref input 3))
       (eqv? (string-ref input 1) (string-ref input 2))
       (not (eqv? (string-ref input 0) (string-ref input 1)))))

(define (has-abba? input)
  (if (< (string-length input) 4)
    #f
    (if (is-abba? (string-take input 4))
      #t
      (has-abba? (string-drop input 1)))))

(define (parse-ip input)
  (let* ((parts  (string-split input #\[))
         (halves (map (lambda (p) (string-split p #\]) ) (cdr parts))))
    (list (cons (car parts) (map cadr halves)) (map car halves))))

(define (supports-tls? outside-inside)
    (and (any has-abba? (car outside-inside))
         (not (any has-abba? (cadr outside-inside)))))

(define (part-1 input)
  (count supports-tls? (map parse-ip (string-split input #\newline))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (is-aba? input)
  (and (eqv? (string-ref input 0) (string-ref input 2))
       (not (eqv? (string-ref input 0) (string-ref input 1)))))

(define (aba->bab aba)
  (string (string-ref aba 1)
          (string-ref aba 0)
          (string-ref aba 1)))

(define (has-bab? input bab)
  (if (< (string-length input) 3)
    #f
    (if (string=? (string-take input 3) bab)
      #t
      (has-bab? (string-drop input 1) bab))))

(define (aba-with-bab? outside insides)
  (if (< (string-length outside) 3)
    #f
    (if (and
      (is-aba? outside)
      (any (lambda (ins) (has-bab? ins (aba->bab outside))) insides))
        #t
        (aba-with-bab? (string-drop outside 1) insides))))

(define (supports-ssl? outside-inside)
  (let ((outsides (car outside-inside))
        (insides  (cadr outside-inside)))
    (any (lambda (o) (aba-with-bab? o insides)) outsides)))

(define (part-2 input)
  (count supports-ssl? (map parse-ip (string-split input #\newline))))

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
    (1 "zab[ba]baz" 0)
    (2 "aba[bab]xyz" 1)
    (2 "xyx[xyx]xyx" 0)
    (2 "aaa[kek]eke" 1)
    (2 "zazbz[bzb]cdb" 1)
    (2 "aba[bab]xyz\nxyx[xyx]xyx\naaa[kek]eke\nzazbz[bzb]cdb" 3)
    (2 "aba[xyz]qrs[bab]" 1)
    (2 "xyz[bab]qaba" 1)
    (2 "qrs[xbabx]aba" 1)
    (2 "aba[bcb]xyz" 0)
    (2 "aba[xyz]bab" 0)
    (2 "ab[bab]a" 0)))
