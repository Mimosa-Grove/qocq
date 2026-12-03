#!/usr/bin/env janet
# Qocq next-premise cell: the machine-shape sentence states the `Next`
# constructor's premise vector and its subject excludes the init action, the
# step action and a dropped stutter action (section 5.4,); the
# pilots' shapes read as the sentence states.
# Licence: AGPL-3.0-or-later.
# The enumeration's subject is the step action's disjunction. The phrase
# assertions below state the contract text.
# Why: the enumeration sentence said "one `Definition` per action" and named no
# constructor premises, so the `Next` contract was unstated and unimplementable
# for the step and init actions. The cell fails while the contract sentence is
# absent or a pilot departs from the shape it states.
# Usage: strict scripts/next-premise-cells.janet \
#          [REQUIREMENTS] [PILOT]
# Prints one line per assertion and END-MARKER-NEXT-PREMISE; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def pilot (or (get args 1) (or (get (os/environ) "PILOT_DIR") (error "PILOT_DIR is not set"))))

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

(defn/typed file-has? {:args [:string :string] :ret :boolean} [path phrase]
  "true when the file at path carries the phrase"
  (def st (os/stat path))
  (if (nil? st)
    false
    (not (nil? (string/find phrase (string (slurp path)))))))

(defn/typed file-lacks? {:args [:string :string] :ret :boolean} [path phrase]
  "true when the file at path does not carry the phrase"
  (def st (os/stat path))
  (if (nil? st)
    false
    (nil? (string/find phrase (string (slurp path))))))

(defn/typed check {:args [:string :string] :ret :boolean} [what phrase]
  "print one assertion's result and count a miss"
  (if (present? phrase)
    (do (printf "NEXT-PREMISE %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-file {:args [:string :string :string] :ret :boolean} [what path phrase]
  "print one file-presence assertion's result and count a miss"
  (if (file-has? path phrase)
    (do (printf "NEXT-PREMISE %s ok" what) true)
    (do (printf "FAIL %s: %s lacks %s" what path phrase) (++ failures) false)))

(defn/typed check-file-absent {:args [:string :string :string] :ret :boolean} [what path phrase]
  "print one file-absence assertion's result and count a hit"
  (if (file-lacks? path phrase)
    (do (printf "NEXT-PREMISE %s ok" what) true)
    (do (printf "FAIL %s: %s carries %s" what path phrase) (++ failures) false)))

# Section 5.4: the enumeration sentence, verbatim in four pieces.
(check "5.4-subject"
       "one `Definition` per action the step action disjoins, other than the init action, the step action and a dropped stutter action")
(check "5.4-next-subject"
       "one constructor per action the step action disjoins, other than a dropped stutter action, in `Inductive Next : State -> State -> Prop`")
(check "5.4-premise-vector"
       "the constructor premising the action's state guards and taking its `nondet` draws as parameters with their membership premises")

# The pilots' shapes read as the sentence states (pilot 1 and pilot 3).
(def ib (string pilot "/invariant_basics.v"))
(def tpc (string pilot "/two_phase_commit.v"))

# One `Definition` per step-disjunct action.
(check-file "ib-def-enqueue" ib "Definition enqueue (s : State)")
(check-file "ib-def-serve" ib "Definition serve (s : State)")
(check-file "ib-def-rebalance" ib "Definition rebalance (s : State)")

# No `Definition` and no `Next` constructor for the init or step action.
(check-file-absent "ib-no-def-init" ib "Definition init ")
(check-file-absent "ib-no-def-step" ib "Definition step ")
(check-file-absent "ib-no-next-init" ib "Next_init")
(check-file-absent "ib-no-next-step" ib "Next_step")
(check-file-absent "tpc-no-def-init" tpc "Definition init ")
(check-file-absent "tpc-no-def-step" tpc "Definition step ")
(check-file-absent "tpc-no-next-init" tpc "Next_init")
(check-file-absent "tpc-no-next-step" tpc "Next_step")

# The pilot's own reading of the constructor subject.
(check-file "ib-own-reading" ib "one constructor per action")

# Guards as premises, draws as parameters with their membership premises.
(check-file "tpc-prepare-params" tpc "Next_prepare : forall s r,")
(check-file "tpc-prepare-premises" tpc "In r rms -> statuses s r = Working -> Next rms s (do_prepare s r)")
(check-file "tpc-abort-membership" tpc "In r rms ->")

(printf "NEXT-PREMISE failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-NEXT-PREMISE")
(if (not= failures 0) (os/exit 1))
