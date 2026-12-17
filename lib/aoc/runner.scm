;;; Written by Claude (Anthropic).
;;;
;;; Runs and tests each day's solution: loads input, times each part,
;;; prints answers, and checks example tests.  Nothing here is for
;;; solving puzzles; puzzle helpers belong in (aoc utils).

(define-module (aoc runner)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 format)
  #:export (run-day))

(define (input-path day)
  "Return the default input path for DAY, such as input/day01.txt."
  (format #f "input/day~2,'0d.txt" day))

(define (read-input path)
  "Read the file at PATH and return its contents with trailing whitespace removed."
  (string-trim-right (call-with-input-file path get-string-all)))

(define (timed thunk)
  "Call THUNK and return two values: its result and the elapsed milliseconds."
  (let* ((start (get-internal-real-time))
         (result (thunk))
         (elapsed (- (get-internal-real-time) start)))
    (values result (/ (* 1000.0 elapsed) internal-time-units-per-second))))

(define (answer->string x)
  (format #f "~a" x))

(define (run-tests day part-1 part-2 tests)
  "Check each (PART INPUT EXPECTED) entry in TESTS and print the results.
Exit with status 1 if any test fails."
  (format #t "Day ~2,'0d tests~%" day)
  (if (null? tests)
      (format #t "  no tests~%")
      (let loop ((tests tests) (n 1) (failures 0))
        (if (null? tests)
            (begin
              (format #t "  ~a passed, ~a failed~%" (- n 1 failures) failures)
              (unless (zero? failures) (exit 1)))
            (let* ((test (car tests))
                   (part (car test))
                   (input (string-trim-right (cadr test)))
                   (expected (caddr test))
                   (proc (if (= part 1) part-1 part-2))
                   (actual (catch #t
                             (lambda () (proc input))
                             (lambda (key . args) (list 'error: key args))))
                   (pass? (string=? (answer->string actual)
                                    (answer->string expected))))
              (if pass?
                  (format #t "  PASS  test ~a (part ~a)~%" n part)
                  (format #t "  FAIL  test ~a (part ~a): expected ~s, got ~s~%"
                          n part expected actual))
              (loop (cdr tests) (+ n 1) (if pass? failures (+ failures 1))))))))

(define* (run-day day part-1 part-2 #:key (tests '()))
  "Run PART-1 and PART-2 on the input for DAY and print the answers.
The input path defaults to input/dayNN.txt; a path given as the first
command-line argument overrides it.  With --test as the first argument,
check TESTS instead: a list of (PART INPUT EXPECTED) entries."
  (let ((args (cdr (command-line))))
    (if (and (pair? args) (string=? (car args) "--test"))
        (run-tests day part-1 part-2 tests)
        (run-input day part-1 part-2
                   (if (null? args) (input-path day) (car args))))))

(define (run-input day part-1 part-2 path)
  (unless (file-exists? path)
    (format (current-error-port) "Input file not found: ~a~%" path)
    (exit 1))
  (let ((input (read-input path)))
    (format #t "Day ~2,'0d (~a)~%" day path)
    (for-each
     (lambda (name part)
       (call-with-values (lambda () (timed (lambda () (part input))))
         (lambda (answer ms)
           (format #t "  ~a: ~a  [~,1f ms]~%" name answer ms))))
     '("Part 1" "Part 2")
     (list part-1 part-2))))
