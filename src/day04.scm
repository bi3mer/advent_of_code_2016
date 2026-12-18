;;; Advent of Code 2016, Day 4
;;; https://adventofcode.com/2016/day/4

(use-modules (aoc runner)
             (aoc utils)
             (srfi srfi-1)
             (ice-9 match))


(define a-code (char->integer #\a))

(define (parse-line line)
  (let* ((last-dash    (string-rindex line #\-))
         (left-bracket (string-index line #\[))
         (name         (substring line 0 last-dash))
         (sum          (string->number (substring line (+ last-dash 1) left-bracket)))
         (checksum     (substring line (+ left-bracket 1) (- (string-length line) 1))))
    (list name  sum  checksum)))

(define (update-character-count counts c)
  (if (not (eqv? c #\-))
    (let ((i (- (char->integer c) a-code)))
      (vector-set! counts i (+ 1 (vector-ref counts i))))))

(define (char-counts name)
  (let ((counts (make-vector 26 0)))
    (for-each (lambda (c) (update-character-count counts c)) (string->list name))
    counts))

(define (char-counts->pairs counts)
  (map (lambda (i n) (cons (integer->char (+ i a-code)) n))
       (iota 26)
       (vector->list counts)))

(define (pair-before? a b)
  (or (> (cdr a) (cdr b))
      (and (= (cdr a) (cdr b))
           (char<? (car a) (car b)))))

(define (parse input)
  (map parse-line (string-split input #\newline)))

(define (real-room? pairs checksum)
  (let ((letters (map car (take pairs (string-length checksum)))))
    (string=? (list->string letters) checksum)))

(define (room-value room)
  (let* ((name     (first room))
         (sector   (second room))
         (checksum (third room))
         (pairs    (sort (char-counts->pairs (char-counts name)) pair-before?)))
    (if (real-room? pairs checksum) sector 0)))

(define (part-1 input)
  (apply + (map room-value (parse input))))

(define (shift-char c n)
  (if (eqv? c #\-)
    c
    (integer->char (+ a-code (modulo (+ n (- (char->integer c) a-code)) 26)))))

(define (decrypt line n)
  (list->string (map (lambda (c) (shift-char c n)) (string->list line))))

(define (north-pole rooms)
  (if (null? rooms)
    -1
    (let ((room (car rooms)))
      (if (string=? (decrypt (first room) (second room)) "northpole-object-storage")
        (second room)
        (north-pole (cdr rooms))))))

(define (part-2 input)
  (north-pole (parse input)))

(run-day 4 part-1 part-2
  ;; Each test is (part input expected-answer).
  #:tests
  '((1 "aaaaa-bbb-z-y-x-123[abxyz]" 123)
    (1 "a-b-c-d-e-f-g-h-987[abcde]" 987)
    (1 "not-a-real-room-404[oarel]" 404)
    (1 "totally-real-room-200[decoy]" 0)
    (1 "aaaaa-bbb-z-y-x-123[abxyz]\na-b-c-d-e-f-g-h-987[abcde]\nnot-a-real-room-404[oarel]\ntotally-real-room-200[decoy]" 1514)
    (2 "ijmockjgz-jwezxo-nojmvbz-343[jozmb]" 343)
    (2 "northpole-object-storage-26[oetra]" 26)
    (2 "qzmt-zixmtkozy-ivhz-343[zimth]\nhilnbjify-ivdywn-mniluay-500[inyla]" 500)
    (2 "wuhxs-wuhy-mniluay-500[uhwya]\nnorthpole-object-storage-26[oetra]" 26)))
