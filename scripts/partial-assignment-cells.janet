#!/usr/bin/env janet
# Qocq partial-assignment cell: the partial-assignment refusal and its fixture.
# Licence: AGPL-3.0-or-later.
# Why: section 5.1's non-init row admits a non-init action body that does not
# assign every variable, while section 5.4 states no next-state construction for
# the unassigned variable. The contract refuses the shape at R-CONSTRUCT and
# states the row clause, the rank-14 phrase, the 5.1 paragraph and the fixture.
# The cell fails while the wording is absent, a stale phrase survives, the
# fixture is missing or does not typecheck under either Quint version, or the
# census pin in section 9.3 does not re-derive from the script's bytes.
# Usage: strict scripts/partial-assignment-cells.janet \
#          [REQUIREMENTS]
# Prints one line per assertion and END-MARKER-PARTIAL-ASSIGNMENT; exit 1 on a miss.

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
    (do (printf "PARTIAL-ASSIGNMENT %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-absent {:args [:string :string] :ret :boolean} [what phrase]
  "print one dead-phrase assertion's result and count a hit"
  (if (absent? phrase)
    (do (printf "PARTIAL-ASSIGNMENT %s ok" what) true)
    (do (printf "FAIL %s: dead phrase survives: %s" what phrase) (++ failures) false)))

# Section 5.1: the row's clause, the paragraph (subject, rationale, siblings).
(check "5.1-row-clause"
       "a non-init action: a conjunction of assignments, state guards and `nondet` bindings, each assigns every variable")
(check "5.1-paragraph-subject"
       "A non-init action body that does not assign every variable matches no row")
(check "5.1-paragraph-rationale"
       "section 5.4 states one `Definition` per step-disjunct action and no next-state construction for a variable the action leaves unassigned")
(check "5.1-paragraph-siblings"
       "A body that assigns no variable, and a body of state guards and `nondet` bindings alone, are the same class")
(check "5.1-paragraph-duplicate"
       "Quint refuses it at typecheck (`QNT202`, multiple updates of one variable)")
(check "5.1-paragraph-fixture"
       "`test/refusals/partial-assignment.qnt` is the subject section 9.3 names for the shape")

# Section 5.5: the shape joins rank 14's including list.
(check "5.5-rank14-shape"
       "a non-init action body that does not assign every variable (section 5.1)")

# Section 9.3: the fixture paragraph and the unmoved census counts.
(check "9.3-fixture-paragraph"
       "The partial-assignment refusal of section 5.1 has its own subject")
(check "9.3-caption-counts" "Table caption. Counts: `emit` 6, `refuse` 69.")
(check "9.3-caption-construct" "`R-CONSTRUCT` 2, `R-COMPANION-MISSING` 0")

# The stale row phrase is absent.
(check-absent "5.1-dead-row"
              "a non-init action: a conjunction of assignments, state guards and `nondet` bindings; a boolean disjunct")

# The fixture: it exists, it carries the partial-assignment shape, and it
# typechecks under both Quint versions.
(defn/typed dirname {:args [:string] :ret :string} [p]
  "the directory part of a path, '.' when there is none"
  (def parts (string/split "/" p))
  (if (> (length parts) 1)
    (string/join (slice parts 0 (dec (length parts))) "/")
    "."))

(def script-file (or (dyn :current-file) (error "partial-assignment: no current file")))
(def repo-root (dirname (dirname script-file)))
(def fixture-rel "test/refusals/partial-assignment.qnt")
(def fixture-path (string repo-root "/" fixture-rel))
(def fixture-stat (os/stat fixture-path))
(if (nil? fixture-stat)
  (do (printf "FAIL fixture-existence: %s is missing" fixture-rel) (++ failures))
  (do
    (printf "PARTIAL-ASSIGNMENT fixture-existence ok")
    (def body (string (slurp fixture-path)))
    (if (and (not (nil? (string/find "var y: int" body)))
             (not (nil? (string/find "action init = all { x' = 0, y' = 0 }" body)))
             (not (nil? (string/find "action inc = all { x' = x + 1 }" body))))
      (printf "PARTIAL-ASSIGNMENT fixture-shape ok")
      (do (printf "FAIL fixture-shape: %s does not carry the partial-assignment shape"
                  fixture-rel)
          (++ failures)))))

(defn/typed typecheck-ok {:args [:string :string] :ret :boolean} [bin path]
  "true when BIN typecheck exits 0 on the fixture; quint prints nothing on
success, so the exit code is the evidence, never the output"
  (zero? (sh (string bin " typecheck " (sh-quote path) " 2>&1"))))

(when (not (nil? fixture-stat))
  (each bin ["quint" "quint-0.34"]
    (if (typecheck-ok bin fixture-path)
      (printf "PARTIAL-ASSIGNMENT fixture-typecheck %s ok" bin)
      (do (printf "FAIL fixture-typecheck: %s does not typecheck under %s"
                  fixture-rel bin)
          (++ failures)))))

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
  (printf "PARTIAL-ASSIGNMENT census-pin ok (%s)" measured-sha)
  (do (printf "FAIL census-pin: stated=%s measured=%s" stated-sha measured-sha)
      (++ failures)))

(printf "PARTIAL-ASSIGNMENT failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-PARTIAL-ASSIGNMENT")
(if (not= failures 0) (os/exit 1))
