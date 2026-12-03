#!/usr/bin/env janet
# Qocq contract drift check.
# Licence: AGPL-3.0-or-later.
# Why: the acceptance contract is the instrument input the census, triad,
# pin and family-sweep gates read (section 9). A stale copy is a
# contract the gates would keep passing on, so the copy's revision pin must
# equal the reference copy's HEAD pin as well as re-derive from the copy's own
# bytes. A mismatch refuses, and every contract-reading gate runs this check
# first.
# Usage: strict scripts/contract-drift.janet \
#          [COPY] [--self-test]
# Defaults: COPY=$QOCQ_CONTRACT; the contract reference is QOCQ_CONTRACT_REF
# (required; the reference copy of the contract).
# Prints END-MARKER-CONTRACT-DRIFT pass|fail. Exit 1 on a refusal.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def args (script-args))
(def self-test (not (nil? (index-of "--self-test" args))))
(def positional (filter |(not (string/has-prefix? "--" $)) args))
(def copy-path (or (get positional 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def contract-path
  (or (get (os/environ) "QOCQ_CONTRACT_REF")
      (error "QOCQ_CONTRACT_REF is not set")))

(def marker "Revision pin: sha256 `")

(defn/typed hex-byte? {:args [:number] :ret :boolean} [b]
  "true for an ascii hex digit byte"
  (or (and (>= b 48) (<= b 57)) (and (>= b 97) (<= b 102))))

(defn/typed digest-of {:args [:string] :ret :string} [p]
  "sha256 of a file measured from its bytes"
  (string/slice (string/trim (sh-capture (string "sha256sum " (sh-quote p)))) 0 64))

(defn/typed pin-of {:args [:string] :ret :struct} [file]
  "the stated revision pin and the one re-derived from the file bytes"
  (def text (string (slurp file)))
  (def i (string/find marker text))
  (unless i (errorf "%s: no revision pin line" file))
  (def start (+ i (length marker)))
  (def stated (string/slice text start (+ start 64)))
  (each b (string/bytes stated)
    (unless (hex-byte? b) (errorf "%s: pin is not 64 hex digits" file)))
  (def pinned (string (string/slice text 0 start) "PIN"
                      (string/slice text (+ start 64))))
  (def tmp (string "/tmp/qocq-contract-drift-" (string (gensym)) "-" (string (os/clock))))
  (spit tmp pinned)
  (def recomputed (digest-of tmp))
  (os/rm tmp)
  {:stated stated :recomputed recomputed})

(defn/typed check-copy {:args [:string :string] :ret :boolean} [copy-file contract-file]
  "true when the copy re-derives and states the contract's revision pin"
  (def copy (pin-of copy-file))
  (def copy-stated (copy :stated))
  (def copy-recomputed (copy :recomputed))
  (printf "CONTRACT-DRIFT copy=%s stated=%s recomputed=%s" copy-file copy-stated
          copy-recomputed)
  (if (not= copy-stated copy-recomputed)
    (do (printf "CONTRACT-DRIFT FAIL %s: the copy's pin does not re-derive" copy-file) false)
    (if (nil? (os/stat contract-file))
      (do
        (printf "CONTRACT-DRIFT FAIL %s: the contract reference is absent, so the copy cannot be compared"
                contract-file)
        false)
      (do
        (def contract (pin-of contract-file))
        (def contract-stated (contract :stated))
        (def contract-recomputed (contract :recomputed))
        (printf "CONTRACT-DRIFT contract=%s stated=%s recomputed=%s" contract-file
                contract-stated contract-recomputed)
        (cond
          (not= contract-stated contract-recomputed)
          (do (printf "CONTRACT-DRIFT FAIL %s: the contract's pin does not re-derive"
                      contract-file)
              false)
          (not= copy-stated contract-stated)
          (do
            (printf "CONTRACT-DRIFT FAIL %s states %s but the contract states %s"
                    copy-file copy-stated contract-stated)
            false)
          (do (printf "CONTRACT-DRIFT copies=%s contract=%s in step" copy-file contract-file)
              true))))))

(defn/typed self-test-cell {:args [:string] :ret :boolean} [contract]
  "a stale copy built from the contract must be refused"
  (def text (string (slurp contract)))
  (def stale (string "/tmp/qocq-contract-stale-" (string (gensym)) "-" (string (os/clock))))
  (spit stale (string text "\n" "A line the contract does not carry." "\n"))
  (def refused (not (check-copy stale contract)))
  (os/rm stale)
  (printf "CONTRACT-DRIFT SELF-TEST stale copy refused=%s" (if refused "yes" "no"))
  refused)

(def copy-ok (check-copy copy-path contract-path))
(def test-ok (if self-test (self-test-cell contract-path) true))

(if (and copy-ok test-ok)
  (do (print "RESULT: pass") (print "END-MARKER-CONTRACT-DRIFT pass"))
  (do (print "RESULT: fail") (print "END-MARKER-CONTRACT-DRIFT fail") (os/exit 1)))
