#!/usr/bin/env janet
# Qocq init-shape cell: the parameterised initial-state construction of sections
# 5.4 and 6.1, its quantified counterexample and init-lemma statements, and its
# degenerate closed form.
# Licence: AGPL-3.0-or-later.
# Why: a module whose init draws has more than one initial state, so a
# refutation must be false at every one of them; the cell fails while the text
# names a single closed `init_state`.
# Usage: strict scripts/init-shape-cell.janet \
#          [REQUIREMENTS] [CORPUS] [PILOT]
# Prints one line per assertion and END-MARKER-INIT-SHAPE; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def corpus (or (get args 1) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def pilot (or (get args 2) (or (get (os/environ) "PILOT_DIR") (error "PILOT_DIR is not set"))))

(def text (string (slurp req-path)))
(def lines (string/split "\n" text))

# Phrase checks read the text with every whitespace run collapsed to one space,
# so a phrase may wrap across lines.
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
    (do (printf "INIT-SHAPE %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

# Section 5.4: the construction, its quantification, the union and the
# degenerate closed form.
(check "5.4-definition"
       "defines `init_state` over the values the init action draws")
(check "5.4-pilot-shape" "two_phase_commit.v:76")
(check "5.4-constructor-quantified" "quantifies over the action's draws")
(check "5.4-constructor-conclusion" "Reachable (init_state <draws>)")
(check "5.4-multi-init-definition" "one parameterised `Definition` per init action")
(check "5.4-multi-init-name" "`init_state_<action>`")
(check "5.4-multi-init-lemma" "`<prop>_counterexample_<action>`")
(check "5.4-degeneration" "no quantifier appears where no draw exists")

# Section 6.1: step 2, the refutation row, shape B's init lemma, D-16.
(check "6.1-step2-quantified"
       "forall <draws>, <guards> -> ~ <prop> (init_state <draws>)")
(check "6.1-step2-every"
       "false at every initial state the init constructors produce")
(check "6.1-step2-partial" "some but not every initial state")
(check "6.1-step2-never-refutation" "never as a refutation")
(check "6.1-row-subject" "a property false at every initial state (step 2)")
(check "6.1-rowB-init" "`<inv>_init : forall <draws>, <guards> -> <inv> (init_state <draws>)`")
(check "D-16-every" "A property false at every initial state is emitted as a refutation")

# The singular phrasing is gone: no line says "at the initial state".
(var singular 0)
(each l lines
  (when (not (nil? (string/find "at the initial state" l)))
    (printf "FAIL singular phrasing survives: %s" l)
    (++ singular)
    (++ failures)))
(printf "INIT-SHAPE singular-phrasing lines=%d" singular)

# Sibling sentences must stay true under the parameterised reading.
(check "5.1-init-row" "a disjunctive body, `any { ... }` or a top-level disjunction, matches no row")
(check "5.1-at-least-one" "at least one init action")
(check "5.4-no-machine" "refused by `R-NO-MACHINE`")
(check "9.3-four-conditions" "Four subset conditions")

# The pilot artefacts: the parameterised shape and the closed degenerate case.
(def tpc (string pilot "/two_phase_commit.v"))
(def ib (string pilot "/invariant_basics.v"))
(if (file-has? tpc "Definition init_state (rms : list RM) : State")
  (printf "INIT-SHAPE pilot-parameterised ok")
  (do (printf "FAIL pilot-parameterised: %s lacks the parameterised init_state" tpc)
      (++ failures)))
(if (file-has? tpc "Lemma inv_init : forall rms, Inv rms (init_state rms).")
  (printf "INIT-SHAPE pilot-quantified-init-lemma ok")
  (do (printf "FAIL pilot-quantified-init-lemma: %s lacks the quantified lemma" tpc)
      (++ failures)))
(if (and (file-has? ib "Definition init_state : State :=")
         (file-has? ib "Lemma capacityNonNegative_init : capacityNonNegative init_state."))
  (printf "INIT-SHAPE pilot-closed ok")
  (do (printf "FAIL pilot-closed: %s lacks the closed init state or its init lemma" ib)
      (++ failures)))

# The live corpus instance: iterative-solver draws in its init, so its initial
# state is not unique.
(def solver (string corpus "/real/janet-stats/specs/iterative-solver.qnt"))
(if (file-has? solver "nondet ms = Set(1, 2).oneOf();")
  (printf "INIT-SHAPE corpus-drawing-init ok")
  (do (printf "FAIL corpus-drawing-init: %s lacks the init draw" solver)
      (++ failures)))

(printf "INIT-SHAPE failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-INIT-SHAPE")
(if (not= failures 0) (os/exit 1))
