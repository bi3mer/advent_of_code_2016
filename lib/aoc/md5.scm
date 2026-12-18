;;; Written by Claude (Anthropic).
;;; MD5, implemented from the RFC 1321 specification.
;;;
;;;   (md5 bv)      bytevector -> 16-byte digest bytevector
;;;   (md5-hex str) string     -> 32-character lowercase hex digest
;;;
;;; The inner loop avoids allocation: fixed-arity inlined arithmetic,
;;; no multiple values, and a reused buffer for short messages.  The
;;; reused buffer makes this module unsafe to call from several threads
;;; at once.

(define-module (aoc md5)
  #:use-module (rnrs bytevectors)
  #:export (md5
            md5-hex))

(define mask32 #xffffffff)

(define-inlinable (add32 a b) (logand (+ a b) mask32))

(define-inlinable (rotl32 x n)
  (logand (logior (ash x n) (ash x (- n 32))) mask32))

(define-inlinable (not32 x) (logxor x mask32))

;; Per-step left-rotation amounts.
(define md5-shifts
  #(7 12 17 22 7 12 17 22 7 12 17 22 7 12 17 22
    5  9 14 20 5  9 14 20 5  9 14 20 5  9 14 20
    4 11 16 23 4 11 16 23 4 11 16 23 4 11 16 23
    6 10 15 21 6 10 15 21 6 10 15 21 6 10 15 21))

;; K[i] = floor(|sin(i + 1)| * 2^32).
(define md5-constants
  (let ((v (make-vector 64)))
    (do ((i 0 (+ i 1))) ((= i 64) v)
      (vector-set! v i
                   (inexact->exact
                    (floor (* (abs (sin (+ i 1))) 4294967296.0)))))))

;; Which message word step i reads.
(define md5-word-index
  (let ((v (make-vector 64)))
    (do ((i 0 (+ i 1))) ((= i 64) v)
      (vector-set! v i
                   (cond ((< i 16) i)
                         ((< i 32) (modulo (+ (* 5 i) 1) 16))
                         ((< i 48) (modulo (+ (* 3 i) 5) 16))
                         (else     (modulo (* 7 i) 16)))))))

;; Padded length: room for the message, the 0x80 byte and the 8-byte
;; bit length, rounded up to a multiple of 64.
(define (padded-length len)
  (* 64 (quotient (+ len 8 64) 64)))

;; Write the padding after LEN message bytes already in OUT.
(define (pad! out len)
  (let ((padded (bytevector-length out)))
    (bytevector-u8-set! out len #x80)
    (do ((i (+ len 1) (+ i 1))) ((= i (- padded 8)))
      (bytevector-u8-set! out i 0))
    (bytevector-u64-set! out (- padded 8) (* 8 len) (endianness little))
    out))

;; Messages up to 55 bytes fit in one block; reuse this buffer for them.
(define short-buffer (make-bytevector 64 0))

(define (padded-message bv)
  (let ((len (bytevector-length bv)))
    (if (<= len 55)
        (begin
          (bytevector-copy! bv 0 short-buffer 0 len)
          (pad! short-buffer len))
        (let ((out (make-bytevector (padded-length len) 0)))
          (bytevector-copy! bv 0 out 0 len)
          (pad! out len)))))

;; Run every 64-byte block of the padded message MSG, then call
;; (K a b c d) with the final state words.
(define (md5-words msg k)
  (let ((end (bytevector-length msg)))
    (let block ((offset 0)
                (a0 #x67452301) (b0 #xefcdab89)
                (c0 #x98badcfe) (d0 #x10325476))
      (if (= offset end)
          (k a0 b0 c0 d0)
          (let step ((i 0) (a a0) (b b0) (c c0) (d d0))
            (if (= i 64)
                (block (+ offset 64)
                       (add32 a0 a) (add32 b0 b)
                       (add32 c0 c) (add32 d0 d))
                (let* ((f (cond ((< i 16) (logior (logand b c)
                                                  (logand (not32 b) d)))
                                ((< i 32) (logior (logand d b)
                                                  (logand (not32 d) c)))
                                ((< i 48) (logxor b (logxor c d)))
                                (else     (logxor c (logior b (not32 d))))))
                       (word (bytevector-u32-ref
                              msg
                              (+ offset (* 4 (vector-ref md5-word-index i)))
                              (endianness little)))
                       (sum (logand (+ f a (vector-ref md5-constants i) word)
                                    mask32)))
                  (step (+ i 1)
                        d
                        (add32 b (rotl32 sum (vector-ref md5-shifts i)))
                        b
                        c))))))))

(define (md5 bv)
  (md5-words (padded-message bv)
             (lambda (a b c d)
               (let ((out (make-bytevector 16)))
                 (bytevector-u32-set! out 0  a (endianness little))
                 (bytevector-u32-set! out 4  b (endianness little))
                 (bytevector-u32-set! out 8  c (endianness little))
                 (bytevector-u32-set! out 12 d (endianness little))
                 out))))

(define hex-digits "0123456789abcdef")

;; Write WORD's four bytes, least significant first, as hex into OUT
;; starting at character POS.
(define (word->hex! out pos word)
  (do ((i 0 (+ i 1))) ((= i 4))
    (let ((byte (logand (ash word (* -8 i)) #xff))
          (at   (+ pos (* 2 i))))
      (string-set! out at       (string-ref hex-digits (ash byte -4)))
      (string-set! out (+ at 1) (string-ref hex-digits (logand byte 15))))))

(define (md5-hex str)
  (md5-words (padded-message (string->utf8 str))
             (lambda (a b c d)
               (let ((out (make-string 32)))
                 (word->hex! out 0  a)
                 (word->hex! out 8  b)
                 (word->hex! out 16 c)
                 (word->hex! out 24 d)
                 out))))
