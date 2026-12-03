#!/usr/bin/env janet
# Qocq corpus provenance check: the three pilot spec inputs against
# corpus/PROVENANCE.md. Usage:
#   strict scripts/verify-corpus.janet \
#     [CORPUS_ROOT]
# Prints END-MARKER-CORPUS and RESULT: pass|fail.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def root (or (get (script-args) 0) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def provenance (string root "/PROVENANCE.md"))

(def specs
  ["synthetic/invariant-basics.qnt"
   "real/quint-audit/spec/rundisc.qnt"
   "third-party/quint/two_phase_commit_modules.qnt"])

(defn/typed recorded-digest {:args [:string :string] :ret :tuple} [text path]
  "the path and recorded sha256 of the provenance row for path, empty on miss"
  (var found ["" ""])
  (each line (string/split "\n" text)
    (when (and (empty? (get found 0)) (string/find (string "| " path " |") line))
      (def cells
        (filter |(not (empty? $))
                (map |(string/trim $ " `") (string/split "|" line))))
      (def n (length cells))
      (set found [(string/trim (get cells 0)) (string/trim (get cells (dec n)))])))
  found)

(defn/typed measured-digest {:args [:string] :ret :string} [file]
  "sha256 of a file via sha256sum"
  (def out (string/trim (sh-capture (string "sha256sum " (sh-quote file)))))
  (first (string/split " " out)))

(var ok true)
(printf "CORPUS provenance=%s" provenance)
(each s specs
  (def file (string root "/" s))
  (def row (recorded-digest (string (slurp provenance)) s))
  (def rpath (get row 0))
  (def rsha (get row 1))
  (if (empty? rpath)
    (do (printf "FAIL no provenance row for %s" s) (set ok false))
    (do
      (def msha (measured-digest file))
      (if (= msha rsha)
        (printf "ok   %s %s" s msha)
        (do
          (printf "FAIL %s recorded=%s measured=%s" s rsha msha)
          (set ok false))))))
(print (if ok "RESULT: pass" "RESULT: fail"))
(print "END-MARKER-CORPUS")
(os/exit (if ok 0 1))
