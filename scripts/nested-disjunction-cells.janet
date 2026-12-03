#!/usr/bin/env janet
# Qocq nested-disjunction cell: the nested-disjunction refusal and section 1's
# precision wording.
# Licence: AGPL-3.0-or-later.
# Why: a non-init action body whose `all { ... }` block carries a boolean
# disjunct matched no accept row while section 9.3 emitted `ecdf-ks`, whose
# `consumeBlock` carries the shape. The contract refuses the shape at
# `R-CONSTRUCT`, moves the row and states the caption. The cell fails while the
# wording is absent, a stale count or phrase survives, the fixture is missing or
# does not typecheck, or the census pin in section 9.3 does not re-derive from
# the script's bytes.
# Usage: strict scripts/nested-disjunction-cells.janet \
#          [REQUIREMENTS]
# Prints one line per assertion and END-MARKER-NESTED-DISJUNCTION; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))

(def text (string (slurp req-path)))

# Phrase checks read the text with every whitespace run collapsed to one
# space, so a phrase may wrap across lines.
(defn/typed normalise {:args [:string] :ret :string} [t]
  "the text with newlines flattened and space runs collapsed"
  (def flat (string/replace-all "\n" " " t))
  (string/join (filter |(not (empty? $)) (string/split " " flat)) " "))

(def flat (normalise text))

(var failures 0)

(defn/typed present? {:args [:string] :ret :boolean} [phrase]
  "true when the requirements text carries the phrase"
  (not (nil? (string/find phrase flat))))

(defn/typed absent? {:args [:string] :ret :boolean} [phrase]
  "true when the requirements text no longer carries the phrase"
  (nil? (string/find phrase flat)))

(defn/typed check {:args [:string :string] :ret :boolean} [what phrase]
  "print one assertion's result and count a miss"
  (if (present? phrase)
    (do (printf "NESTED-DISJUNCTION %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-absent {:args [:string :string] :ret :boolean} [what phrase]
  "print one dead-phrase assertion's result and count a hit"
  (if (absent? phrase)
    (do (printf "NESTED-DISJUNCTION %s ok" what) true)
    (do (printf "FAIL %s: dead phrase survives: %s" what phrase) (++ failures) false)))

# Section 5.1: the non-init row's nested-disjunction exclusion and its
# paragraph, verbatim in three pieces.
(check "5.1-row-exclusion"
       "a boolean disjunct inside the body's `all { ... }` block is not an assignment, a state guard or a `nondet` binding, so a body carrying one matches no row")
(check "5.1-paragraph-subject"
       "and `test/refusals/nested-disjunction.qnt` is the subject section 9.3 names for the shape")
(check "5.1-paragraph-rationale"
       "a disjunctive group's post-state is not a function of the pre-state, so section 5.4 states no constructor shape for the body")

# Section 5.5: the shape joins rank 14's including list, named as its own.
(check "5.5-rank14-shape"
       "a non-init action body carrying a boolean disjunct inside its `all { ... }` block (section 5.1)")

# Section 9.3: the row's refusal, the caption's re-derived counts, the
# marker-carried statement and the fixture paragraph.
(check "9.3-row-refusal"
       "| real/janet-stats/specs/ecdf-ks.qnt | refuse | R-CONSTRUCT | nested disjunctive group in action body; any=1 |")
(check "9.3-caption-counts" "Table caption. Counts: `emit` 6, `refuse` 69.")
(check "9.3-caption-construct" "`R-CONSTRUCT` 2, `R-COMPANION-MISSING` 0")
(check "9.3-marker-carried"
       "The action-body shape conditions of section 5.1 are marker-carried where the table decides them")
(check "9.3-fixture-paragraph"
       "The nested-disjunction refusal of section 5.1 has its own subject")

# Section 1: the precision wording.
(check "1-precision-wording"
       "less the dropped stutter self-loops, whose removal leaves the reachable state set unchanged")

# The consequence sentence's count moves with the row.
(check "oq-consequence-three"
       "the three `emit` rows that carry a `val inv` bundle")

# The stale phrases are absent.
(check-absent "9.3-dead-row"
              "| real/janet-stats/specs/ecdf-ks.qnt | emit | - | 5 |")
(check-absent "9.3-dead-conjunctions"
              "every `emit` row's action bodies are conjunctions")
(check-absent "9.3-dead-five-conditions" "Five subset conditions")
(check-absent "dead-four-emit-rows"
              "the four `emit` rows that carry a `val inv` bundle")
(check-absent "1-dead-identity"
              "the same transition relation that Apalache checks at a step bound is proved")
(check-absent "dead-shape-a-example"
              "`dBounded` and `dSymmetric` in `ecdf-ks`")
(check-absent "dead-nullary-list"
              "(`impl-resolution`, `ecdf-ks`, `iterative-solver`")

# The fixture: it exists, it carries the nested shape (a non-init `all {`
# body holding an `any {` group, not the init body's own disjunction), and
# it typechecks.
(defn/typed dirname {:args [:string] :ret :string} [p]
  "the directory part of a path, '.' when there is none"
  (def parts (string/split "/" p))
  (if (> (length parts) 1)
    (string/join (slice parts 0 (dec (length parts))) "/")
    "."))

(def script-file (or (dyn :current-file) (error "nested-disjunction: no current file")))
(def repo-root (dirname (dirname script-file)))
(def fixture-rel "test/refusals/nested-disjunction.qnt")
(def fixture-path (string repo-root "/" fixture-rel))
(def fixture-stat (os/stat fixture-path))
(if (nil? fixture-stat)
  (do (printf "FAIL fixture-existence: %s is missing" fixture-rel) (++ failures))
  (do
    (printf "NESTED-DISJUNCTION fixture-existence ok")
    (def body (string (slurp fixture-path)))
    (if (and (not (nil? (string/find "any {" body)))
             (not (nil? (string/find "= all {" body)))
             (nil? (string/find "action init = any {" body)))
      (printf "NESTED-DISJUNCTION fixture-shape ok")
      (do (printf "FAIL fixture-shape: %s does not carry the nested disjunctive shape"
                  fixture-rel)
          (++ failures)))))

(defn/typed typecheck-ok {:args [:string] :ret :boolean} [path]
  "true when quint typecheck exits 0 on the fixture; quint prints nothing
on success, so the exit code is the evidence, never the output"
  (zero? (sh (string "quint typecheck " (sh-quote path) " 2>&1"))))

(if (and (not (nil? fixture-stat)) (typecheck-ok fixture-path))
  (printf "NESTED-DISJUNCTION fixture-typecheck ok")
  (do (printf "FAIL fixture-typecheck: %s does not typecheck" fixture-rel)
      (++ failures)))

# The census pin: the instrument manifest states the sha256
# `scripts/census.janet` hashes to, re-derived from the script's bytes.
(def census-rel "scripts/census.janet")
(def census-path (string repo-root "/" census-rel))
(def stated-sha
  (do
    (def manifest (parse (string (slurp (string repo-root "/instruments.jdn")))))
    (var sha "")
    (each e (get manifest :instruments)
      (when (= census-rel (get e :path)) (set sha (get e :sha256))))
    sha))
(def measured-out
  (string/trim (sh-capture (string "sha256sum " (sh-quote census-path)))))
(def measured-sha (first (string/split " " measured-out)))
(if (and (= 64 (length stated-sha)) (= stated-sha measured-sha))
  (printf "NESTED-DISJUNCTION census-pin ok (%s)" measured-sha)
  (do (printf "FAIL census-pin: stated=%s measured=%s" stated-sha measured-sha)
      (++ failures)))

(printf "NESTED-DISJUNCTION failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-NESTED-DISJUNCTION")
(if (not= failures 0) (os/exit 1))
