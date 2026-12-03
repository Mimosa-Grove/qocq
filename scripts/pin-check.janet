#!/usr/bin/env janet
# Qocq revision-pin and instrument-manifest check.
# Licence: AGPL-3.0-or-later.
# Why: section 2.1's pin is re-derived, never trusted; the tree manifest's
# instrument digests are re-derived too, so an unpinned or mismatched
# instrument is a finding (instruments.jdn).
# Usage: strict scripts/pin-check.janet \
#          [REQUIREMENTS]
# Prints stated=, recomputed=, END-MARKER-PIN match=yes|no, one line per
# manifest entry, END-MARKER-PIN-MANIFEST. Exit 1 on any mismatch.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def args (script-args))
(def path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def marker "Revision pin: sha256 `")

(defn/typed dirname {:args [:string] :ret :string} [p]
  "the directory part of a path, '.' when there is none"
  (def parts (string/split "/" p))
  (if (> (length parts) 1)
    (string/join (slice parts 0 (dec (length parts))) "/")
    "."))

(def script-file (or (dyn :current-file) (error "pin-check: no current file")))
(def repo-root (dirname (dirname script-file)))

(defn/typed hex-byte? {:args [:number] :ret :boolean} [b]
  "true for an ascii hex digit byte"
  (or (and (>= b 48) (<= b 57)) (and (>= b 97) (<= b 102))))

(defn/typed check-pin {:args [:string] :ret :boolean} [file]
  "true when the stated revision pin re-derives from the file bytes"
  (def text (string (slurp file)))
  (def i (string/find marker text))
  (unless i (errorf "%s: no revision pin line" file))
  (def start (+ i (length marker)))
  (def digest (string/slice text start (+ start 64)))
  (each b (string/bytes digest)
    (unless (hex-byte? b) (errorf "%s: pin is not 64 hex digits" file)))
  (def pinned (string (string/slice text 0 start) "PIN"
                      (string/slice text (+ start 64))))
  # the temp name is unique across concurrent runs: gensym restarts at the
  # same value in every fresh process, so the os/clock suffix breaks the tie
  # (the kit sh-capture discipline)
  (def tmp (string "/tmp/qocq-pin-" (string (gensym)) "-" (string (os/clock))))
  (spit tmp pinned)
  (def out (sh-capture (string "sha256sum " (sh-quote tmp))))
  (os/rm tmp)
  (when (< (length out) 64) (error "sha256sum produced no digest"))
  (def recomputed (string/slice out 0 64))
  (printf "stated=%s" digest)
  (printf "recomputed=%s" recomputed)
  (def ok (= digest recomputed))
  (printf "END-MARKER-PIN match=%s" (if ok "yes" "no"))
  ok)

(defn/typed digest-of {:args [:string] :ret :string} [p]
  "sha256 of a file measured from its bytes"
  (def out (string/trim (sh-capture (string "sha256sum " (sh-quote p)))))
  (first (string/split " " out)))

(defn/typed check-manifest {:args [:string] :ret :boolean} [dir]
  "every manifest entry exists and hashes to its stated digest"
  (def manifest (string dir "/instruments.jdn"))
  (def st (os/stat manifest))
  (if (nil? st)
    (do (printf "PIN FAIL manifest missing: %s" manifest) false)
    (do
      (def data (parse (string (slurp manifest))))
      (def entries (or (get data :instruments) @[]))
      (var ok true)
      (var n 0)
      (each e entries
        (++ n)
        (def rel (get e :path))
        (def stated (get e :sha256))
        (def full (string dir "/" rel))
        (def s (os/stat full))
        (cond
          (nil? s)
          (do (printf "PIN FAIL %s: file missing" rel) (set ok false))
          (not (and (string? stated) (= 64 (length stated))))
          (do (printf "PIN FAIL %s: digest is not 64 hex digits" rel)
              (set ok false))
          (let [measured (digest-of full)]
            (if (= measured stated)
              (do (printf "PIN %s sha256=%s ok" rel stated))
              (do (printf "PIN FAIL %s stated=%s measured=%s"
                          rel stated measured)
                  (set ok false))))))
      (printf "PIN entries=%d" n)
      (when (zero? n)
        (printf "PIN FAIL manifest has no entries")
        (set ok false))
      (printf "END-MARKER-PIN-MANIFEST match=%s" (if ok "yes" "no"))
      ok)))

(def rev-ok (check-pin path))
(def man-ok (check-manifest repo-root))
(unless (and rev-ok man-ok) (os/exit 1))
