#!/usr/bin/env janet
# Qocq step-disjunct cell: the enumeration sentence's subject is the step
# action's disjunction, the per-declaration phrasing is absent, and the two
# probe shapes typecheck with the machine facts the Rocq probes establish.
# Licence: AGPL-3.0-or-later.
# Why: the sentence made every non-init, non-step, non-dropped action
# declaration a machine member, so an action the step action does not
# disjoin got a `Next` constructor and an init action disjoined by step got
# none; the emitted machine then differed from the specification's `step`
# relation in both directions. The cell fails while the contract text is
# absent, the dead phrasing survives, a probe shape fails to typecheck, or
# the machine facts do not close.
# Usage: strict scripts/step-disjunct-cells.janet \
#          [REQUIREMENTS]
# Prints one line per assertion and END-MARKER-STEP-DISJUNCT; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))

(def text (string (slurp req-path)))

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

(defn/typed absent? {:args [:string] :ret :boolean} [phrase]
  "true when the requirements text no longer carries the phrase"
  (nil? (string/find phrase flat)))

(defn/typed file-has? {:args [:string :string] :ret :boolean} [path phrase]
  "true when the file at path carries the phrase"
  (def st (os/stat path))
  (if (nil? st)
    false
    (not (nil? (string/find phrase (string (slurp path)))))))

(defn/typed check {:args [:string :string] :ret :boolean} [what phrase]
  "print one assertion's result and count a miss"
  (if (present? phrase)
    (do (printf "STEP-DISJUNCT %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-absent {:args [:string :string] :ret :boolean} [what phrase]
  "print one dead-phrase assertion's result and count a hit"
  (if (absent? phrase)
    (do (printf "STEP-DISJUNCT %s ok" what) true)
    (do (printf "FAIL %s: dead phrase survives: %s" what phrase) (++ failures) false)))

# Section 5.4: the enumeration, verbatim in four pieces.
(check "5.4-subject-disjunct"
       "one `Definition` per action the step action disjoins, other than the init action, the step action and a dropped stutter action, the init action's `Definition` being `init_state`")
(check "5.4-next-subject-disjunct"
       "one constructor per action the step action disjoins, other than a dropped stutter action, in `Inductive Next : State -> State -> Prop`")
(check "5.4-init-constructor"
       "the init action's constructor concluding `Next <pre-state> (init_state <draws>)` where the step action disjoins it")
(check "5.4-exclusion"
       "An action the step action does not disjoin is not part of the transition relation: it contributes no `Definition` and no `Next` constructor")

# The per-declaration phrasing the contract rejects.
(check-absent "5.4-dead-subject"
              "one `Definition` per action other than the init action")
(check-absent "5.4-dead-next-subject"
              "one constructor per such action")

# The two probe shapes: a non-init, non-step action the step action does not
# disjoin, and a step action that disjoins the init action. Both typecheck,
# so the contract decides them rather than Quint's parser.
(def tmp (string "/tmp/qocq-f19-" (string (gensym))))
(os/mkdir tmp)

(defn/typed spit-fixture {:args [:string :string] :ret :string} [name body]
  "write one fixture file into the temp directory and return its path"
  (def path (string tmp "/" name))
  (spit path body)
  path)

(def stray-qnt
  (spit-fixture "stray.qnt"
                (string "module Stray {\n"
                        "  var x: int\n\n"
                        "  action init = all { x' = 0 }\n"
                        "  action bump = all { x' = x + 1 }\n"
                        "  action stray = all { x' = -100 }\n"
                        "  action step = any { bump }\n\n"
                        "  val nonNegative = x >= 0\n"
                        "}\n")))

(def stepinit-qnt
  (spit-fixture "stepinit.qnt"
                (string "module StepInit {\n"
                        "  var x: int\n\n"
                        "  action init = all { x' = 0 }\n"
                        "  action bump = all { x' = x + 1 }\n"
                        "  action step = any { init, bump }\n\n"
                        "  val nonNegative = x >= 0\n"
                        "}\n")))

(defn/typed typecheck-ok {:args [:string] :ret :boolean} [path]
  "true when quint typecheck exits 0 on the fixture; quint prints nothing
  on success, so the exit code is the evidence, never the output"
  (zero? (sh (string "quint typecheck " (sh-quote path) " 2>&1"))))

(each [name path] [["stray" stray-qnt] ["stepinit" stepinit-qnt]]
  (if (typecheck-ok path)
    (printf "STEP-DISJUNCT typecheck-%s ok" name)
    (do (printf "FAIL typecheck-%s: %s does not typecheck" name path)
        (++ failures))))

# The two machine facts as the bite, exactly as the Rocq probes
# record them: the per-declaration machine reaches a state the
# step-only relation cannot (machine_observation), and the step-only
# relation excludes it (spec_no_stray). Both close.
(def machine-v
  (spit-fixture "stray_machine.v"
                (string "(* Machine probe for the step-disjunct subject: "
                        "a machine whose `Next` carries a "
                        "constructor for an action the step action does not "
                        "disjoin reaches a state the specification's "
                        "step-only relation cannot. The machine `Next` "
                        "carries the stray constructor; `SpecReach` is the "
                        "step-only relation. Licence: AGPL-3.0-or-later. *)\n"
                        "From Stdlib Require Import ZArith Lia.\n"
                        "Open Scope Z_scope.\n\n"
                        "Record State : Type := mkState { x : Z }.\n\n"
                        "Definition init_state : State := mkState 0.\n"
                        "Definition bump (s : State) : State := mkState (x s + 1).\n"
                        "Definition stray (s : State) : State := mkState (-100).\n\n"
                        "Inductive Next : State -> State -> Prop :=\n"
                        "| Next_bump : forall s, Next s (bump s)\n"
                        "| Next_stray : forall s, Next s (stray s).\n\n"
                        "Inductive Reachable : State -> Prop :=\n"
                        "| Reachable_init : Reachable init_state\n"
                        "| Reachable_step : forall s s', Reachable s -> Next s s' -> Reachable s'.\n\n"
                        "Definition obs (s : State) : Prop := x s = -100.\n\n"
                        "Lemma machine_observation : exists s, Reachable s /\\ obs s.\n"
                        "Proof.\n"
                        "  exists (stray init_state).\n"
                        "  split.\n"
                        "  - apply Reachable_step with (s := init_state).\n"
                        "    + apply Reachable_init.\n"
                        "    + apply Next_stray.\n"
                        "  - unfold stray, init_state. reflexivity.\n"
                        "Qed.\n\n"
                        "Definition NextBump (s s' : State) : Prop := s' = bump s.\n\n"
                        "Inductive SpecReach : State -> Prop :=\n"
                        "| SInit : SpecReach init_state\n"
                        "| SStep : forall s s', SpecReach s -> NextBump s s' -> SpecReach s'.\n\n"
                        "Lemma spec_nonneg : forall s, SpecReach s -> 0 <= x s.\n"
                        "Proof.\n"
                        "  intros s R. induction R as [|s s' R IH H].\n"
                        "  - unfold init_state. simpl. lia.\n"
                        "  - unfold NextBump in H. subst s'. simpl. lia.\n"
                        "Qed.\n\n"
                        "Lemma spec_no_stray : ~ SpecReach (stray init_state).\n"
                        "Proof.\n"
                        "  intro H. pose proof (spec_nonneg _ H). simpl in H0. lia.\n"
                        "Qed.\n\n"
                        "Print Assumptions machine_observation.\n"
                        "Print Assumptions spec_no_stray.\n")))

(each [what phrase]
      [["machine-fact-observation"
        "Lemma machine_observation : exists s, Reachable s /\\ obs s."]
       ["machine-fact-no-stray"
        "Lemma spec_no_stray : ~ SpecReach (stray init_state)."]]
  (if (file-has? machine-v phrase)
    (printf "STEP-DISJUNCT %s ok" what)
    (do (printf "FAIL %s: %s lacks %s" what machine-v phrase) (++ failures))))

# rocq is not on PATH outside the switch; opam exec names the switch
# explicitly, so the probe runs the same way standalone and in the suite.
(def rocq-cmd
  (if (empty? (sh-capture "command -v rocq"))
    "opam exec --switch=qocq -- rocq"
    "rocq"))

(def rocq-out (sh-capture (string rocq-cmd " compile " (sh-quote machine-v) " 2>&1")))
(def vo-path (string (string/slice machine-v 0 (- (length machine-v) 2)) ".vo"))
(def closings (length (peg/find-all "Closed under the global context" rocq-out)))
(if (and (not (nil? (os/stat vo-path))) (= closings 2))
  (printf "STEP-DISJUNCT machine-facts ok (%s, %d closed)" vo-path closings)
  (do (printf "FAIL machine-facts: compile output %s (closed=%d)" rocq-out closings)
      (++ failures)))

(printf "STEP-DISJUNCT fixtures=%s" tmp)
(printf "STEP-DISJUNCT failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-STEP-DISJUNCT")
(if (not= failures 0) (os/exit 1))
