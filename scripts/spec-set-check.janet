#!/usr/bin/env janet
# Qocq specification-set check: the external specification set and its gate.
# Usage: strict scripts/spec-set-check.janet
# Environment: SPEC_SET_DIR (the specification set directory; required).
# Refuses when the directory is absent or a digest differs, then runs the set's
# spec gate and requires SPEC-GATE: pass.
# Prints END-MARKER-SPEC-SET. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def dir (or (get (os/environ) "SPEC_SET_DIR") (error "SPEC_SET_DIR is not set")))
(def manifest-path "spec-set.jdn")
(def failures @[])

(defn/typed digest-of {:args [:string] :ret :string} [path]
  "sha256 of a file, measured from its bytes"
  (def out (string/trim (sh-capture (string "sha256sum " (sh-quote path)))))
  (def parts (string/split " " out))
  (or (get parts 0) ""))

(defn/typed check-manifest {:args [] :ret :nil} []
  "every manifest digest is re-derived from the file bytes"
  (def st (os/stat manifest-path))
  (if (nil? st)
    (array/push failures (string "manifest missing: " manifest-path))
    (do
      (def data (parse (string (slurp manifest-path))))
      (def files (or (get data :files) @[]))
      (def commit (or (get data :set-commit) "-"))
      (print (string "SPEC-SET commit=" commit " files=" (length files)))
      (each entry files
        (def rel (get entry :path))
        (def stated (get entry :sha256))
        (def full (string dir "/" rel))
        (def s (os/stat full))
        (cond
          (nil? s) (array/push failures (string rel ": file missing at " full))
          (not (= (digest-of full) stated))
          (array/push failures (string rel ": digest differs from " stated)))))))

(if (nil? (os/stat dir))
  (do (array/push failures (string "specification-set directory absent: " dir))
      (each f failures (print (string "SPEC-SET-FAIL " f)))
      (print "END-MARKER-SPEC-SET fail")
      (os/exit 1)))

(check-manifest)

(def gate-log (string "/tmp/qocq-spec-gate-" (string (os/clock)) ".log"))
(def gate-rc
  (sh (string "cd " (sh-quote dir) " && ./scripts/spec-gate.sh > " (sh-quote gate-log)
              " 2>&1")))
(def gate-out (string (slurp gate-log)))
(os/rm gate-log)
(print (string "SPEC-SET gate rc=" gate-rc))
(unless (and (zero? gate-rc) (not (nil? (string/find "SPEC-GATE: pass" gate-out))))
  (array/push failures "the spec gate did not print SPEC-GATE: pass"))

(if (empty? failures)
  (do (print "END-MARKER-SPEC-SET pass"))
  (do (each f failures (print (string "SPEC-SET-FAIL " f)))
      (print "END-MARKER-SPEC-SET fail")
      (os/exit 1)))
