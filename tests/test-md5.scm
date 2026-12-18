;;; Written by Claude (Anthropic).
;;;
;;; Unit tests for (aoc md5).  Run from the repository root:
;;;   guile -L lib tests/test-md5.scm
;;;
;;; Expected digests come from RFC 1321 (appendix A.5) and from
;;; GNU coreutils md5sum, not from (aoc md5) itself.

(use-modules (srfi srfi-64)
             (rnrs bytevectors)
             (aoc md5))

(define (a-times n) (make-string n #\a))

(test-begin "md5")

(test-group "RFC 1321 test suite"
  (test-equal "empty string"
    "d41d8cd98f00b204e9800998ecf8427e" (md5-hex ""))
  (test-equal "a"
    "0cc175b9c0f1b6a831c399e269772661" (md5-hex "a"))
  (test-equal "abc"
    "900150983cd24fb0d6963f7d28e17f72" (md5-hex "abc"))
  (test-equal "message digest"
    "f96b697d7cb7938d525a2f31aaf161d0" (md5-hex "message digest"))
  (test-equal "alphabet"
    "c3fcd3d76192e4007dfb496cca67e13b" (md5-hex "abcdefghijklmnopqrstuvwxyz"))
  (test-equal "alphanumerics"
    "d174ab98d277d9f5a5611c2c9f419d9f"
    (md5-hex "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"))
  (test-equal "eight copies of 1234567890"
    "57edf4a22be3c955ac49da2e2107b67a"
    (md5-hex (string-append "1234567890123456789012345678901234567890"
                            "1234567890123456789012345678901234567890"))))

;; Padding adds 0x80 plus an 8-byte length, so 55 bytes is the longest
;; message that fits in one 64-byte block; 56 spills into a second.
(test-group "padding boundaries"
  (test-equal "55 bytes"  "ef1772b6dff9a122358552954ad0df65" (md5-hex (a-times 55)))
  (test-equal "56 bytes"  "3b0c8ac703f828b04c6c197006d17218" (md5-hex (a-times 56)))
  (test-equal "63 bytes"  "b06521f39153d618550606be297466d5" (md5-hex (a-times 63)))
  (test-equal "64 bytes"  "014842d480b571495a4a0363793f7367" (md5-hex (a-times 64)))
  (test-equal "65 bytes"  "c743a45e0d2e6a95cb859adae0248435" (md5-hex (a-times 65)))
  (test-equal "119 bytes" "8a7bd0732ed6a28ce75f6dabc90e1613" (md5-hex (a-times 119)))
  (test-equal "120 bytes" "5f61c0ccad4cac44c75ff505e1f1e537" (md5-hex (a-times 120)))
  (test-equal "128 bytes" "e510683b3f5ffe4093d021808bc6ff70" (md5-hex (a-times 128))))

(test-group "other inputs"
  (test-equal "pangram"
    "9e107d9d372bb6826bd81d3542a419d6"
    (md5-hex "The quick brown fox jumps over the lazy dog"))
  (test-equal "one extra character changes the whole digest"
    "e4d909c290d0fb1ca068ffaddf22cbd0"
    (md5-hex "The quick brown fox jumps over the lazy dog."))
  (test-equal "non-ASCII text is hashed as UTF-8"
    "be50e8478cf24ff3595bc7307fb91b50" (md5-hex "héllo")))

(test-group "md5 on bytevectors"
  (test-equal "digest is 16 bytes"
    16 (bytevector-length (md5 (string->utf8 "abc"))))
  (test-equal "digest bytes match the hex form"
    #vu8(#x90 #x01 #x50 #x98 #x3c #xd2 #x4f #xb0
         #xd6 #x96 #x3f #x7d #x28 #xe1 #x7f #x72)
    (md5 (string->utf8 "abc")))
  (test-equal "empty bytevector"
    #vu8(#xd4 #x1d #x8c #xd9 #x8f #x00 #xb2 #x04
         #xe9 #x80 #x09 #x98 #xec #xf8 #x42 #x7e)
    (md5 #vu8()))
  (test-equal "input bytevector is left unchanged"
    #vu8(1 2 3)
    (let ((bv (u8-list->bytevector (list 1 2 3))))
      (md5 bv)
      bv)))

(define failures (test-runner-fail-count (test-runner-current)))
(test-end "md5")
(exit (if (zero? failures) 0 1))
