;;; Written by Claude (Anthropic).
;;;
;;; Unit tests for (aoc utils).  Run from the repository root:
;;;   guile -L lib tests/utils.scm

(use-modules (srfi srfi-64)
             (aoc utils))

(test-begin "utils")

(test-group "clamp"
  (test-equal "below range"       0  (clamp 0 -1 2))
  (test-equal "far below range"   0  (clamp 0 -100 2))
  (test-equal "at low bound"      0  (clamp 0 0 2))
  (test-equal "in range"          1  (clamp 0 1 2))
  (test-equal "at high bound"     2  (clamp 0 2 2))
  (test-equal "above range"       2  (clamp 0 3 2))
  (test-equal "far above range"   2  (clamp 0 100 2))
  (test-equal "negative range"    -3 (clamp -5 -3 -1))
  (test-equal "single-value range" 4 (clamp 4 9 4)))

(define failures (test-runner-fail-count (test-runner-current)))
(test-end "utils")
(exit (if (zero? failures) 0 1))
