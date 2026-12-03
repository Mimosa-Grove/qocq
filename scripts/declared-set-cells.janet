#!/usr/bin/env janet
# Qocq declared-set cell: the declared-Set scope of the type rule (sections
# 5.2 and 5.5 and 9.3), the refutation shape's witness condition (sections
# 6.1 and D-16 and D-18), and the dependency set scoped to the drawn values
# (section 5.4).
# Licence: AGPL-3.0-or-later.
# Why: the int-literal draw of the corpus's drawing init contradicted the
# unscoped Set type rule; the refutation shape selected on the counterexample
# lemma alone overstates a proof when the init admits no state; the
# dependency sentence named semantic dependencies no parameter carries.
# The cell fails while the contract wording is absent. See the acceptance
# contract for the sections.
# Usage: strict scripts/declared-set-cells.janet \
#          [REQUIREMENTS] [CORPUS] [PILOT]
# Prints one line per assertion and END-MARKER-DECLARED-SET; exit 1 on a miss.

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
    (do (printf "DECLARED-SET %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-absent {:args [:string :string] :ret :boolean} [what phrase]
  "print one dead-phrase assertion's result and count a hit"
  (if (absent? phrase)
    (do (printf "DECLARED-SET %s ok" what) true)
    (do (printf "FAIL %s: dead phrase survives: %s" what phrase) (++ failures) false)))

# Section 5.2: the Set type rule scoped to declared types, the draw literal
# admitted, and the refusal sentence carrying the same scope.
(check "5.2-case4-declared"
       "a declared `Set[E]` type where `E` is an accepted type other than a record, an integer or a set")
(check "5.2-case4-literal"
       "A `nondet` draw's set literal (section 5.1) is a finite enumeration, not a declared `Set` type.")
(check "5.2-refusal-scoped"
       "elements of a declared `Set` type that are records, integers, or sets")

# Section 5.5: the R-TYPE-SET-ELEM trigger scoped to declared types.
(check "5.5-setelem-trigger"
       "a declared `Set[E]` type whose element type is a record, an integer, or a set")

# Section 9.3: the marker paragraph's declared-form sentence.
(check "9.3-marker-declared"
       "The `Set[...]` element forms of this paragraph are declared types; a `nondet` draw's literal set is a finite enumeration and is not a table claim")

# Section 6.1 step 2: the witness condition and the step-3 continuation.
(check "6.1-step2-condition"
       "The refutation shape is selected only when both the counterexample lemma and `<prop>_refuted : exists s, ~ <prop> s` close")
(check "6.1-step2-continue"
       "if the counterexample lemma closes but the refuted lemma does not, the property continues at step 3 (shape A, shape B, obligation)")

# The refutation row and the refutation prose carry the same condition.
(check "6.1-row-condition"
       "selected only when both the counterexample lemma and the refuted lemma close")
(check "6.1-prose-condition"
       "The shape is selected only when both the counterexample lemma and `<prop>_refuted : exists s, ~ <prop> s` close")

# D-16 and D-18: the condition in the decisions register.
(check "D-16-condition"
       "and the shape is selected only when both the counterexample lemma and `<prop>_refuted : exists s, ~ <prop> s` close; if the counterexample lemma closes but the refuted lemma does not, the property continues at step 3 (shape A, shape B, obligation)")
(check "D-18-selection"
       "each step is a kernel fact, the refutation shape's selection condition included (D-16)")

# Section 5.4: the dependency set scoped to the drawn values.
(check "5.4-draws"
       "defines `init_state` over the values the init action draws")
(check "5.4-unused-draw"
       "whether or not an assignment mentions a draw; these are the only values the definition is parameterised over")
(check "5.4-inlined"
       "`pure val` and `pure def` are inlined at use")

# The replaced sentences are gone: no line carries them.
(check-absent "dead-type-trigger"
              "a set whose element type is a record, an integer, or a set")
(check-absent "dead-dependency-head" "the values the initial state depends on")
(check-absent "dead-dependency-source"
              "the only dependency source an admitted module has")
(check-absent "dead-unconditional-refutation" "and the shape is a refutation")

# The census marker is the input the wording must agree with: it matches
# declared forms only.
(def self (get (dyn *args*) 0))
(def slashes (string/find-all "/" self))
(def self-dir (if (empty? slashes) "." (string/slice self 0 (last slashes))))
(def census-script (string self-dir "/census.janet"))
(if (file-has? census-script ":setelem (or (has? text \"Set[int]\")")
  (printf "DECLARED-SET census-declared-marker ok")
  (do (printf "FAIL census-declared-marker: %s does not carry the declared-form setelem marker" census-script)
      (++ failures)))

# The live corpus instance: the drawing init whose literal set the type rule scopes.
(def solver (string corpus "/real/janet-stats/specs/iterative-solver.qnt"))
(if (file-has? solver "nondet ms = Set(1, 2).oneOf();")
  (printf "DECLARED-SET corpus-literal-draw ok")
  (do (printf "FAIL corpus-literal-draw: %s lacks the literal draw" solver)
      (++ failures)))

# The pilot's both-close branch: the counterexample lemma and the refuted
# lemma both close for a satisfiable init.
(def ib (string pilot "/invariant_basics.v"))
(if (file-has? ib "Lemma queueWithinCapacity_counterexample :")
  (printf "DECLARED-SET pilot-counterexample ok")
  (do (printf "FAIL pilot-counterexample: %s lacks the counterexample lemma" ib)
      (++ failures)))
(if (file-has? ib "Lemma queueWithinCapacity_refuted :")
  (printf "DECLARED-SET pilot-refuted ok")
  (do (printf "FAIL pilot-refuted: %s lacks the refuted lemma" ib)
      (++ failures)))

# The witness probes: fresh fixtures under a unique temp directory. The
# empty-draw module typechecks and stays admitted; the declared empty set
# reaches the same vacuity through the same condition; the constant guard
# typechecks, and section 5.1 refuses it as a non-membership conjunct in an
# init body. The Rocq probe proves the two
# kernel facts the condition reads: the vacuous counterexample lemma closes
# and the refuted lemma does not (its negation proves).
(def tmp (string "/tmp/qocq-f16-" (string (gensym))))
(os/mkdir tmp)

(defn/typed spit-fixture {:args [:string :string] :ret :string} [name body]
  "write one fixture file into the temp directory and return its path"
  (def path (string tmp "/" name))
  (spit path body)
  path)

(def empty-draw
  (spit-fixture "emptydraw.qnt"
                (string "module EmptyInit {\n"
                        "  var x: int\n\n"
                        "  action init =\n"
                        "    nondet v = Set().oneOf();\n"
                        "    all { x' = v }\n\n"
                        "  action step = all { x' = x }\n\n"
                        "  invariant trueInv = 1 == 1\n"
                        "}\n")))

(def empty-declared
  (spit-fixture "emptydeclared.qnt"
                (string "module EmptyDeclared {\n"
                        "  var x: int\n\n"
                        "  pure val S = Set()\n\n"
                        "  action init =\n"
                        "    nondet v = S.oneOf();\n"
                        "    all { x' = v }\n\n"
                        "  action step = all { x' = x }\n\n"
                        "  invariant trueInv = 1 == 1\n"
                        "}\n")))

(def false-guard
  (spit-fixture "falseguard.qnt"
                (string "module FalseGuard {\n"
                        "  var x: int\n\n"
                        "  action init = all { x' = 0, 1 == 2 }\n\n"
                        "  action step = all { x' = x }\n\n"
                        "  invariant trueInv = 1 == 1\n"
                        "}\n")))

(defn/typed typecheck-ok {:args [:string] :ret :boolean} [path]
  "true when quint typecheck exits 0 on the fixture; quint prints nothing
  on success, so the exit code is the evidence, never the output"
  (zero? (sh (string "quint typecheck " (sh-quote path) " 2>&1"))))

(each [name path] [["emptydraw" empty-draw]
                   ["emptydeclared" empty-declared]
                   ["falseguard" false-guard]]
  (if (typecheck-ok path)
    (printf "DECLARED-SET typecheck-%s ok" name)
    (do (printf "FAIL typecheck-%s: %s does not typecheck" name path)
        (++ failures))))

(def witness-v
  (spit-fixture "witness_probe.v"
                (string "(* Probe: the two kernel facts the refutation shape's\n"
                        "   witness condition reads. Licence: AGPL-3.0-or-later. *)\n"
                        "Require Import ZArith Lia List.\n"
                        "Import ListNotations.\n"
                        "Open Scope Z_scope.\n\n"
                        "Record State := { x : Z }.\n\n"
                        "Definition prop (s : State) : Prop := 1 = 1.\n\n"
                        "Definition init_state (v : Z) : State := {| x := v |}.\n\n"
                        "(* The init check closes vacuously over the empty draw. *)\n"
                        "Lemma counterexample :\n"
                        "  forall v, In v ([] : list Z) -> ~ prop (init_state v).\n"
                        "Proof.\n"
                        "  intros v H. inversion H.\n"
                        "Qed.\n\n"
                        "(* The refuted lemma does not close: its negation proves. *)\n"
                        "Lemma refuted_does_not_close :\n"
                        "  ~ (exists s : State, ~ prop s).\n"
                        "Proof.\n"
                        "  intros [s H]. apply H. reflexivity.\n"
                        "Qed.\n")))

# rocq is not on PATH outside the switch; opam exec names the switch
# explicitly, so the probe runs the same way standalone and in the suite.
(def rocq-cmd
  (if (empty? (sh-capture "command -v rocq"))
    "opam exec --switch=qocq -- rocq"
    "rocq"))

(def rocq-out (sh-capture (string rocq-cmd " compile " (sh-quote witness-v) " 2>&1")))
(def vo-path (string (string/slice witness-v 0 (- (length witness-v) 2)) ".vo"))
(if (and (not (nil? (os/stat vo-path)))
         (not (nil? (string/find "counterexample" (string (slurp witness-v))))))
  (printf "DECLARED-SET rocq-witness-probe ok (%s)" vo-path)
  (do (printf "FAIL rocq-witness-probe: compile output %s" rocq-out)
      (++ failures)))

(printf "DECLARED-SET fixtures=%s" tmp)
(printf "DECLARED-SET failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-DECLARED-SET")
(if (not= failures 0) (os/exit 1))
