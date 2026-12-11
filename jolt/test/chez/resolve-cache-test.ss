;; Per-thread resolve cache invalidation hooks that require host-level setup:
;; live refer-all (chez-refer-all-live! / chez-unregister-refer-all! and the
;; hc-resolve-cache-sync! refer-all? bypass) and rebuild-ns-cells-index!.
;; Clojure-level hooks (def, declare, refer, alias, unalias, ns-unmap,
;; refer-clojure, alter-meta!, reset-meta!, use) live in test/chez/unit.edn
;; (:suite "resolve-cache").
;;
;;   chez --script test/chez/resolve-cache-test.ss

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0)
(define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred
    (set! fails (+ fails 1))
    (printf "FAIL: ~a\n" name)))
(define (is name got expect)
  (ok (string-append name " => " expect " (got " got ")")
      (string=? got expect)))

;; --- 1. chez-refer-all-live! unconditional bump + ra? cache bypass -----------
;; When a namespace has live refer-all active (ce-scan-requires! during build /
;; emit-image), hc-resolve-cache-sync! must detect the epoch bump even when
;; `taken` is empty (no prior mapping shadowed) and bypass the cache so
;; hc-resolve-cell* walks ns-refer-all-table.
(jolt-load-string "(ns rc.live-src) (defn live-only [] :from-live-src)")
(jolt-load-string "(ns rc.live-dst)")
(let ((cns (jns-name (jolt-find-ns (jolt-symbol #f "rc.live-dst")))))
  ;; Prime the per-thread resolve cache on cns with vals -> clojure.core/vals
  ;; and st[10] (refer-all?) = #f.
  (is "live refer-all: core vals before live refer-all"
      (jolt-final-str (jolt-compile-eval "(vals {:a 1})" cns))
      "(1)")
  (let ((st (hc-resolve-cache-param)))
    (ok "live refer-all: cache primed with refer-all? #f"
        (and st (eq? (vector-ref st 1) cns) (not (vector-ref st 10)))))
  ;; Add live refer-all for rc.live-src (taken is empty: live-only has no prior).
  ;; Fails if chez-refer-all-live! drops its bump or restores (unless (null? taken) ...),
  ;; or if hc-resolve-cache-sync! fails to bypass the cache when ra? is #t.
  (chez-refer-all-live! cns "rc.live-src" '() #t)
  (is "live refer-all: resolves target var with empty taken"
      (jolt-final-str (jolt-compile-eval "(live-only)" cns))
      ":from-live-src")
  (let ((st (hc-resolve-cache-param)))
    (ok "live refer-all: cache records refer-all? #t"
        (and st (eq? (vector-ref st 1) cns) (vector-ref st 10))))
  ;; While live refer-all remains active, newly added public vars in the target
  ;; (including one shadowing a previously cached core name) must be visible
  ;; without another epoch bump on cns.
  (jolt-load-string "(binding [*err* (java.io.StringWriter.)] (load-string \"(ns rc.live-src) (defn live-late [] :late) (defn vals [_] :shadowed)\"))")
  (is "live refer-all: stays bypassed for late target defs and core shadow"
      (jolt-final-str (jolt-compile-eval "[(live-late) (vals {:a 1})]" cns))
      "[:late :shadowed]")
  ;; Dropping live refer-all restores core resolution and re-enables caching.
  (chez-unregister-refer-all! cns "rc.live-src")
  (is "live refer-all: unregister restores core vals"
      (jolt-final-str (jolt-compile-eval "(vals {:a 1})" cns))
      "(1)")
  (let ((st (hc-resolve-cache-param)))
    (ok "live refer-all: cache resumes with refer-all? #f after unregister"
        (and st (eq? (vector-ref st 1) cns) (not (vector-ref st 10))))))

;; --- 2. rebuild-ns-cells-index! global epoch bump ----------------------------
;; Gate harnesses prune var-table directly and call rebuild-ns-cells-index!,
;; which replaces the per-ns buckets in ns-cells-index. Even when the rebuilt
;; bucket has the exact same size as the orphaned bucket cached in st[4], the
;; global epoch bump in rebuild-ns-cells-index! must flush st[7].
(jolt-load-string "(binding [*err* (java.io.StringWriter.)] (load-string \"(ns rc.rebuild) (def keep-v 1) (defn vals [_] :before-rebuild)\"))")
(let ((cns (jns-name (jolt-find-ns (jolt-symbol #f "rc.rebuild")))))
  (is "rebuild-ns-cells-index!: local vals cached before rebuild"
      (jolt-final-str (jolt-compile-eval "(vals {:a 1})" cns))
      ":before-rebuild")
  (jolt-with-mutex var-table-mu
    (hashtable-delete! var-table "rc.rebuild/vals")
    ;; Insert a same-ns replacement cell directly into var-table so the rebuilt
    ;; bucket keeps the exact same size (2) as the orphaned bucket in st[4].
    (hashtable-set! var-table "rc.rebuild/other-v"
                    (make-var-cell "rc.rebuild" "other-v" 2 #t #f #f #f #f)))
  (rebuild-ns-cells-index!)
  (is "rebuild-ns-cells-index!: resolves clojure.core/vals after rebuild"
      (jolt-final-str (jolt-compile-eval "(vals {:a 1})" cns))
      "(1)"))

(printf "resolve-cache-test: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
