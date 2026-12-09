(ns workload.api (:require [babashka.fs :as fs]))

(defn- text-code [s] (reduce (fn [h c] (mod (+ (* h 31) (int c)) 1000003)) 0 s))

(defn babashka-fs-extension [x salt]
  (text-code (fs/extension (str "file." x "-" salt))))

(defn babashka-fs-file-name [x salt]
  (text-code (fs/file-name (str "dir/" x "-" salt))))

(defn babashka-fs-normalize [x salt]
  (text-code (str (fs/normalize (str "dir" salt "/../p" x)))))

(defn babashka-fs-parent [x salt]
  (text-code (str (fs/parent (str "dir" x "/" salt)))))

(defn babashka-fs-strip-ext [x salt]
  (text-code (fs/strip-ext (str x "-" salt ".edn"))))

(defn jvm-array-deque-remove-first [x salt]
  (let [d (java.util.ArrayDeque.)]
    (.addLast d x)
    (.addFirst d salt)
    (+ (* 31 (.removeFirst d)) (.peekLast d))))

(defn jvm-array-list-get [x salt]
  (let [a (java.util.ArrayList.)]
    (.add a x)
    (.add a salt)
    (long (.get a (int (mod x 2))))))

(defn jvm-atomic-long-add-and-get [x salt]
  (.addAndGet (java.util.concurrent.atomic.AtomicLong. (long x))
              (long (- salt))))

(defn jvm-byte-buffer-flip [x salt]
  (let [b (java.nio.ByteBuffer/allocate 8)]
    (.putInt b (int x))
    (.putShort b (short salt))
    (.flip b)
    (+ (.remaining b) (.getInt b) (.getShort b))))

(defn jvm-byte-buffer-get-short [x salt]
  (let [b (java.nio.ByteBuffer/allocate 4)]
    (.putInt b (int x))
    (.getShort b (int (mod salt 3)))))

(defn jvm-crc32-update [x salt]
  (let [crc (java.util.zip.CRC32.)]
    (.update crc (int x))
    (.update crc (int salt))
    (.getValue crc)))

(defn jvm-duration-to-millis [x salt]
  (.toMillis (.plusMillis (java.time.Duration/ofSeconds (long x)) (long salt))))

(defn jvm-instant-plus-seconds [x salt]
  (.getEpochSecond (.plusSeconds (java.time.Instant/ofEpochSecond (long x))
                                 (long salt))))

(defn jvm-long-bit-count [x salt] (Long/bitCount (long x)))

(defn jvm-long-parse-long [x salt] (Long/parseLong (str x salt)))

(defn jvm-math-abs [x salt] (Math/abs (long (- x salt))))

(defn jvm-math-floor-mod [x salt]
  (Math/floorMod (long (- salt x)) (long (inc salt))))

(defn jvm-math-max [x salt] (Math/max (long x) (long salt)))

(defn jvm-math-min [x salt] (Math/min (long x) (long salt)))

(defn jvm-string-builder-reverse [x salt]
  (text-code (str (.reverse (.append (StringBuilder. (str x)) (str salt))))))

(defn jvm-string-ends-with [x salt]
  (if (.endsWith (str x) (str (mod salt 10))) 1 0))

(defn jvm-string-index-of [x salt] (.indexOf (str x) (str (mod salt 10))))

(defn jvm-string-last-index-of [x salt]
  (.lastIndexOf (str x) (str (mod salt 10))))

(defn jvm-string-length [x salt] (.length (str x salt)))

(defn jvm-string-starts-with [x salt]
  (if (.startsWith (str x) (str (mod salt 10))) 1 0))

(defn jvm-uuid-least-significant-bits [x salt]
  (.getLeastSignificantBits (java.util.UUID. (long x) (long (- x salt)))))
