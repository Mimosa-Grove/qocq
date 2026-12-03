#!/usr/bin/env janet
# Qocq init-rule cell: the init-action identification rule, the scoped
# dependency set and the Print Assumptions coverage of the counterexample
# lemma (sections 5.1, 5.4 and 6.5).
# Licence: AGPL-3.0-or-later.
# Why: an init action needs a definition, and the census marker is name-based.
# The dependency set names only module parameters an admitted module carries.
# The refutation's counterexample lemma is inside the audited set. The cell
# fails while any of the three contract sentences is absent. See the acceptance
# contract for the sections.
# Usage: strict scripts/init-rule-cells.janet \
#          [REQUIREMENTS] [CORPUS] [PILOT]
# Prints one line per assertion and END-MARKER-INIT-RULE; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def corpus (or (get args 1) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def pilot (or (get args 2) (or (get (os/environ) "PILOT_DIR") (error "PILOT_DIR is not set"))))

(def text (string (slurp req-path)))
(def lines (string/split "\n" text))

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

(defn/typed file-has? {:args [:string :string] :ret :boolean} [path phrase]
  "true when the file at path carries the phrase"
  (def st (os/stat path))
  (if (nil? st)
    false
    (not (nil? (string/find phrase (string (slurp path)))))))

(defn/typed check {:args [:string :string] :ret :boolean} [what phrase]
  "print one assertion's result and count a miss"
  (if (present? phrase)
    (do (printf "INIT-RULE %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

# Section 5.1: the init-action identification rule (the NAME rule).
(check "5.1-name-rule"
       "An init action is the action declaration named `init`, the form the `action init` row gives")
(check "5.1-census-agreement"
       "section 9.3's census marker counts init presence as this declaration's presence")
(check "5.1-at-most-one"
       "A module carries at most one init action, because Quint rejects a second declaration named `init` (QNT101)")
(check "5.1-row-tie"
       "holds exactly when the file declares `action init`")

# Section 5.4: the union's scope under the at-most-one rule.
(check "5.4-union-scope"
       "No admitted module reaches the union: under section 5.1's definition the machine carries at most one init constructor (Quint rejects a second declaration named `init`, QNT101), so an admitted module writes the singular `init_state` and `<prop>_counterexample`")

# Section 5.4: the dependency set scoped to the drawn values.
(check "5.4-dependency-set"
       "the drawn values of the init action's `nondet` bindings, whether or not an assignment mentions a draw; these are the only values the definition is parameterised over (the `module` row's form carries no parameter list, `const` and `assume` are refused, `pure val` and `pure def` are inlined at use, and the toolchain parses no parameterised module header, QNT000), the parameterised shape `two_phase_commit.v:76` writes for `rms`")

# The dead dependency source is gone: no line carries it.
(var dead 0)
(each l lines
  (when (not (nil? (string/find "module's own parameters" l)))
    (printf "FAIL dead dependency source survives: %s" l)
    (++ dead)
    (++ failures)))
(printf "INIT-RULE dead-source lines=%d" dead)

# Section 6.5: the counterexample lemma inside the audited set.
(check "6.5-counterexample-included"
       "for every shape-A, shape-B, observation and refutation theorem, the refutation shape's counterexample lemma included (it is a generated artefact of the proved file, section 6.1)")

# The census marker is name-based: the machine-checked marker and the contract
# sentence agree by construction.
(def self (get (dyn *args*) 0))
(def slashes (string/find-all "/" self))
(def self-dir (if (empty? slashes) "." (string/slice self 0 (last slashes))))
(def census-script (string self-dir "/census.janet"))
(if (file-has? census-script ":init (act? \"init\")")
  (printf "INIT-RULE census-name-marker ok")
  (do (printf "FAIL census-name-marker: %s does not carry the name-based init marker" census-script)
      (++ failures)))

# The corpus counterexample: a conjunctive non-init action whose body meets
# every body condition of the init row, so the NAME rule and a body-shape
# rule disagree on the corpus today.
(def drive (string corpus "/synthetic/observation-drive.qnt"))
(if (file-has? drive "action reset = all {")
  (printf "INIT-RULE corpus-shape-counterexample ok")
  (do (printf "FAIL corpus-shape-counterexample: %s lacks the constant-assignment reset action" drive)
      (++ failures)))

# The pilot artefacts: the drawn-set parameter and the proved counterexample
# lemma in a proved file.
(def tpc (string pilot "/two_phase_commit.v"))
(def ib (string pilot "/invariant_basics.v"))
(if (file-has? tpc "Membership in rms is the `nondet rm =")
  (printf "INIT-RULE pilot-drawn-parameter ok")
  (do (printf "FAIL pilot-drawn-parameter: %s does not tie rms to the draw" tpc)
      (++ failures)))
(if (file-has? ib "Lemma queueWithinCapacity_counterexample :")
  (printf "INIT-RULE pilot-counterexample-lemma ok")
  (do (printf "FAIL pilot-counterexample-lemma: %s lacks the proved counterexample lemma" ib)
      (++ failures)))

(printf "INIT-RULE failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-INIT-RULE")
(if (not= failures 0) (os/exit 1))
