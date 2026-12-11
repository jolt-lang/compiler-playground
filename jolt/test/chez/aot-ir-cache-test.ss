;; aot-ir-cache-test.ss — known-answer vectors, sensitivity checks, and format
;; version validation for the .jirc v4 checksum (jirc-bv-hash2) and header I/O.
;;
;;   chez --script test/chez/aot-ir-cache-test.ss
(import (chezscheme))
(load "host/chez/gate-boot.ss")
(load "host/chez/cli-core.ss")
(load "host/chez/png.ss")
(load "host/chez/loader.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (if pred
      (printf "PASS: ~a\n" name)
      (begin
        (set! fails (+ fails 1))
        (printf "FAIL: ~a\n" name))))

(define tmpdirs '())
(define (tmpdir)
  (let ((d (string-append (host-temp-dir) "/jolt-jirc-test-"
                          (number->string (get-process-id)) "-"
                          (number->string (length tmpdirs)))))
    (aot-mkdir-p d)
    (set! tmpdirs (cons d tmpdirs))
    d))
(define (cleanup!)
  (for-each aot-delete-tree tmpdirs))

(define (make-pat n)
  (let ((bv (make-bytevector n)))
    (do ((i 0 (fx+ i 1))) ((fx=? i n) bv)
      (bytevector-u8-set! bv i (fxand (fx+ (fx* i 37) 13) 255)))))

(define (bv-copy-slice bv start len)
  (let ((out (make-bytevector len)))
    (bytevector-copy! bv start out 0 len)
    out))

(define (hash-pair bv start len)
  (let-values (((h1 h2) (jirc-bv-hash2 bv start len)))
    (cons h1 h2)))

(define (u32-fixnum? x)
  (and (fixnum? x) (fx>=? x 0) (fx<=? x #xFFFFFFFF)))

(define (distinct-pairs? pairs)
  (let ((ht (make-hashtable equal-hash equal?)))
    (let loop ((ps pairs))
      (cond
        ((null? ps) #t)
        ((hashtable-contains? ht (car ps)) #f)
        (else
         (hashtable-set! ht (car ps) #t)
         (loop (cdr ps)))))))

(define (swap-ranges! bv a b len)
  (do ((k 0 (fx+ k 1))) ((fx=? k len))
    (let ((va (bytevector-u8-ref bv (fx+ a k)))
          (vb (bytevector-u8-ref bv (fx+ b k))))
      (bytevector-u8-set! bv (fx+ a k) vb)
      (bytevector-u8-set! bv (fx+ b k) va))))

;; --- (a) Known-answer vectors pinning the v4 checksum format -----------------
;; Pattern: byte i = ((i * 37) + 13) & 255.
;; Covers empty, single byte, max tail (15), exact 1-block (16), 1-block+1 (17),
;; 1-block+max-tail (31), 2-block (32), multi-block+tail (1000), and all-#xFF
;; (max fixnum product (2^32 - 1) * m_k in every lane).
(let ((kat-vectors
       '((0    #xFC51BCCF #x2B4D394B)
         (1    #x587057F4 #x72B90980)
         (15   #xE7A3B9FB #xA2974DDA)
         (16   #x03DD8744 #x70280BFF)
         (17   #xD2F474B7 #x206B9B0E)
         (31   #x9F11DBF4 #xB7E59433)
         (32   #x2F2968E5 #xDB81C15C)
         (1000 #xFB3EA7CF #x93E892F5))))
  (for-each
    (lambda (entry)
      (let* ((len (car entry))
             (exp1 (cadr entry))
             (exp2 (caddr entry))
             (bv (make-pat len)))
        (let-values (((h1 h2) (jirc-bv-hash2 bv 0 len)))
          (ok (format "(a) known-answer vector len=~a" len)
              (and (u32-fixnum? h1) (u32-fixnum? h2)
                   (fx=? h1 exp1) (fx=? h2 exp2))))))
    kat-vectors))

(let ((ff (make-bytevector 32 #xFF)))
  (let-values (((h1 h2) (jirc-bv-hash2 ff 0 32)))
    (ok "(a) known-answer vector all-#xFF len=32 (max lane product)"
        (and (u32-fixnum? h1) (u32-fixnum? h2)
             (fx=? h1 #x8505C13F) (fx=? h2 #x14A78F33)))))

;; --- (b) Single-bit flip sensitivity at every offset and bit -----------------
(define (check-all-bit-flips label n)
  (let* ((base (make-pat n))
         (bh (hash-pair base 0 n))
         (blind '()))
    (do ((i 0 (fx+ i 1))) ((fx=? i n))
      (let ((orig (bytevector-u8-ref base i)))
        (do ((b 0 (fx+ b 1))) ((fx=? b 8))
          (bytevector-u8-set! base i (fxxor orig (fxsll 1 b)))
          (let ((h (hash-pair base 0 n)))
            (when (equal? h bh)
              (set! blind (cons (cons i b) blind))))
          (bytevector-u8-set! base i orig))))
    (ok (if (null? blind)
            label
            (format "~a — BLIND at ~a bit(s), first ~a"
                    label (length blind) (car (reverse blind))))
        (null? blind))))

(check-all-bit-flips "(b) every single-bit flip in 64-byte buffer (4 blocks) moves (h1,h2)" 64)
(check-all-bit-flips "(b) every single-bit flip in 31-byte buffer (1 block + 15 tail) moves (h1,h2)" 31)
(check-all-bit-flips "(b) every single-bit flip in 15-byte buffer (tail-only) moves (h1,h2)" 15)

;; Single-byte perturbation at each offset 0..15 of an all-zero 16-byte block:
;; every lane and byte position produces a distinct hash different from zero.
(let* ((z (make-bytevector 16 0))
       (zh (hash-pair z 0 16))
       (hs (let loop ((i 0) (acc (list zh)))
             (if (fx=? i 16)
                 acc
                 (begin
                   (bytevector-u8-set! z i 1)
                   (let ((h (hash-pair z 0 16)))
                     (bytevector-u8-set! z i 0)
                     (loop (fx+ i 1) (cons h acc))))))))
  (ok "(b) all 16 single-byte offsets in one 16-byte block yield distinct hashes"
      (distinct-pairs? hs)))

;; --- (c) Block swaps, intra-block word swaps, and tail byte swaps ------------
(let* ((base (make-pat 64))
       (bh (hash-pair base 0 64))
       (all-moved
        (let loop ((blk 0))
          (if (fx=? blk 3)
              #t
              (let ((bv (bytevector-copy base)))
                (swap-ranges! bv (fx* blk 16) (fx* (fx+ blk 1) 16) 16)
                (and (not (equal? (hash-pair bv 0 64) bh))
                     (loop (fx+ blk 1))))))))
  (ok "(c) swapping any two adjacent 16-byte blocks in 64-byte buffer moves (h1,h2)"
      all-moved))

(let* ((base (make-pat 32))
       (bh (hash-pair base 0 32))
       (lane-pairs '((0 . 1) (0 . 2) (0 . 3) (1 . 2) (1 . 3) (2 . 3)))
       (all-moved
        (let loop-blk ((blk 0))
          (if (fx=? blk 2)
              #t
              (let loop-p ((ps lane-pairs))
                (if (null? ps)
                    (loop-blk (fx+ blk 1))
                    (let* ((a (fx+ (fx* blk 16) (fx* (caar ps) 4)))
                           (b (fx+ (fx* blk 16) (fx* (cdar ps) 4)))
                           (bv (bytevector-copy base)))
                      (swap-ranges! bv a b 4)
                      (and (not (equal? (hash-pair bv 0 32) bh))
                           (loop-p (cdr ps))))))))))
  (ok "(c) swapping any two 4-byte words within a 16-byte block (blocks 0 and 1) moves (h1,h2)"
      all-moved))

(let* ((base (make-pat 31))
       (bh (hash-pair base 0 31))
       (swaps '((16 . 17) (22 . 23) (29 . 30)))
       (all-moved
        (let loop ((ps swaps))
          (if (null? ps)
              #t
              (let ((bv (bytevector-copy base)))
                (swap-ranges! bv (caar ps) (cdar ps) 1)
                (and (not (equal? (hash-pair bv 0 31) bh))
                     (loop (cdr ps))))))))
  (ok "(c) swapping adjacent bytes in the tail loop moves (h1,h2)" all-moved))

;; --- (d) Truncation by 1..16 bytes & zero-buffer length sensitivity ----------
(let* ((base (make-pat 64))
       (bh (hash-pair base 0 64))
       (truncs (let loop ((k 1) (acc '()))
                 (if (fx>? k 16)
                     acc
                     (loop (fx+ k 1)
                           (cons (hash-pair base 0 (fx- 64 k)) acc))))))
  (ok "(d) truncating 64-byte patterned buffer by 1..16 bytes yields 17 distinct hashes"
      (distinct-pairs? (cons bh truncs))))

(let* ((z48 (make-bytevector 48 0))
       (hs (let loop ((k 0) (acc '()))
             (if (fx>? k 16)
                 acc
                 (loop (fx+ k 1)
                       (cons (hash-pair z48 0 (fx- 48 k)) acc))))))
  (ok "(d) truncating 48-byte zero buffer by 1..16 bytes yields 17 distinct hashes"
      (distinct-pairs? hs)))

(let* ((z16 (make-bytevector 16 0))
       (hs (let loop ((len 0) (acc '()))
             (if (fx>? len 16)
                 acc
                 (loop (fx+ len 1)
                       (cons (hash-pair z16 0 len) acc))))))
  (ok "(d) zero buffers of lengths 0..16 yield 17 distinct hashes"
      (distinct-pairs? hs)))

;; --- (e) Non-zero start offset parity, slice isolation, and bounds checks ----
(let* ((big (make-pat 200))
       (starts '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 31 32 33 63 64))
       (lens   '(0 1 3 4 7 8 12 15 16 17 31 32 33 64 100))
       (mismatch #f))
  (for-each
    (lambda (st)
      (for-each
        (lambda (ln)
          (unless mismatch
            (let ((h-in-place (hash-pair big st ln))
                  (h-copied   (hash-pair (bv-copy-slice big st ln) 0 ln)))
              (unless (equal? h-in-place h-copied)
                (set! mismatch (list st ln h-in-place h-copied))))))
        lens))
    starts)
  (ok (if mismatch
          (format "(e) non-zero start parity — MISMATCH at ~a" mismatch)
          "(e) non-zero start offset matches copied slice across all alignments and lengths")
      (not mismatch)))

(let* ((big (make-pat 128))
       (starts '(1 4 8 12 15 16 17))
       (lens   '(0 1 15 16 17 31 32))
       (leaked #f))
  (for-each
    (lambda (st)
      (for-each
        (lambda (ln)
          (unless leaked
            (let* ((bv (bytevector-copy big))
                   (h0 (hash-pair bv st ln))
                   (pre (fx- st 1))
                   (post (fx+ st ln)))
              (bytevector-u8-set! bv pre (fxxor (bytevector-u8-ref bv pre) #xFF))
              (bytevector-u8-set! bv post (fxxor (bytevector-u8-ref bv post) #xFF))
              (unless (equal? (hash-pair bv st ln) h0)
                (set! leaked (list st ln))))))
        lens))
    starts)
  (ok (if leaked
          (format "(e) slice boundary isolation — LEAKED at ~a" leaked)
          "(e) mutating canary bytes before start or after end does not affect hash")
      (not leaked)))

(define (raises? thunk)
  (guard (e (else #t))
    (thunk)
    #f))

(let ((bv (make-bytevector 16 0)))
  (ok "(e) invalid ranges raise an error (neg start, neg len, past end, non-bv)"
      (and (raises? (lambda () (jirc-bv-hash2 bv -1 4)))
           (raises? (lambda () (jirc-bv-hash2 bv 0 -1)))
           (raises? (lambda () (jirc-bv-hash2 bv 12 5)))
           (raises? (lambda () (jirc-bv-hash2 bv 17 0)))
           (raises? (lambda () (jirc-bv-hash2 "not-a-bv" 0 0))))))

;; --- (f) On-disk v4 round-trip, per-lane corruption, and v3 rejection --------
(let* ((d (tmpdir))
       (path (string-append d "/sample.jirc"))
       (fp "fp-test-v4")
       (fk "fk-test-v4")
       (units (list (vector "demo.core" 1 #t #f "payload-lane-check-alpha-0123456789")
                    (vector "demo.core" 2 #f 5 "payload-lane-check-beta-abcdefghijklmnopqrstuvwxyz")
                    (vector 'warn "sample-warning-for-payload-length")))
       (wrote (jirc-write-file! path fp 1 fk '("dep.a" "dep.b") 42 '("res/a.txt")
                                'unknown '(("dep.a" . "sf-a"))
                                '(("demo.core" "x" 1)) units))
       (raw (and wrote (jirc-read-all-bytes path))))
  (ok "(f) jirc-write-file! writes a v4 artifact with version=4 at offset 8"
      (and wrote (bytevector? raw)
           (fx=? (bytevector-u32-ref raw 8 (endianness little)) 4)))
  (let* ((hdr0 (jirc-read-header path fp #f))
         (hdr1 (jirc-read-header path fp #t))
         (dec1 (and hdr1 (jirc-decode-verified-file hdr1 (jirc-manifest-bv hdr1))))
         (dec2 (jirc-read-file path fp fk)))
    (ok "(f) valid v4 .jirc reads and verifies via header, verified-decode, and read-file"
        (and hdr0 hdr1 (pair? dec1) (pair? dec2)
             (fx>? (jirc-manifest-payload-len hdr1) 64)))
    ;; Flip a single bit in the manifest -> rejected by read-header (#f and #t) and read-file
    (let* ((mpath (string-append d "/bad-manifest.jirc"))
           (mbv (bytevector-copy raw)))
      (bytevector-u8-set! mbv jirc-header-len
                          (fxxor (bytevector-u8-ref mbv jirc-header-len) 1))
      (call-with-port (open-file-output-port mpath (file-options no-fail))
        (lambda (o) (put-bytevector o mbv)))
      (ok "(f) single-bit manifest flip rejected by jirc-read-header (#f/#t) and jirc-read-file"
          (and (not (jirc-read-header mpath fp #f))
               (not (jirc-read-header mpath fp #t))
               (not (jirc-read-file mpath fp fk)))))
    ;; Flip a single bit in each of the 4 payload lanes + payload tail -> rejected
    (let* ((poff (jirc-manifest-payload-off hdr1))
           (plen (jirc-manifest-payload-len hdr1))
           (offsets (list poff (fx+ poff 4) (fx+ poff 8) (fx+ poff 12) (fx+ poff (fx- plen 1))))
           (all-rejected
            (let loop ((os offsets))
              (if (null? os)
                  #t
                  (let ((cbv (bytevector-copy raw))
                        (cpath (string-append d "/bad-payload.jirc")))
                    (bytevector-u8-set! cbv (car os)
                                        (fxxor (bytevector-u8-ref cbv (car os)) 1))
                    (call-with-port (open-file-output-port cpath (file-options no-fail))
                      (lambda (o) (put-bytevector o cbv)))
                    (let ((chdr (jirc-read-header cpath fp #t)))
                      (and chdr
                           (not (jirc-decode-verified-file chdr (jirc-manifest-bv chdr)))
                           (not (jirc-read-file cpath fp fk))
                           (loop (cdr os)))))))))
      (ok "(f) single-bit payload flips in all 4 lanes and tail rejected before decode"
          all-rejected))
    ;; Patch version u32 at offset 8 from 4 -> 3 (v3 format on disk) -> rejected cleanly
    (let* ((v3path (string-append d "/legacy-v3.jirc"))
           (v3bv (bytevector-copy raw)))
      (bytevector-u32-set! v3bv 8 3 (endianness little))
      (call-with-port (open-file-output-port v3path (file-options no-fail))
        (lambda (o) (put-bytevector o v3bv)))
      (let-values (((mlen _plen _mh1 _mh2 _ph1 _ph2) (jirc-parse-fixed-header v3bv)))
        (ok "(f) v3-format .jirc rejected cleanly by parse-fixed-header, read-header (#f/#t), and read-file"
            (and (not mlen)
                 (not (jirc-read-header v3path fp #f))
                 (not (jirc-read-header v3path fp #t))
                 (not (jirc-read-file v3path fp fk))))))))

(cleanup!)
(printf "\naot ir-cache test: ~a passed, ~a failed\n" (- total fails) fails)
(when (> fails 0) (exit 1))
