#!/usr/bin/env janet
# Qocq state-guard cell: the init row's `state guards` defined as the draws'
# membership conditions (section 5.1), the non-membership conjunct refused at
# R-CONSTRUCT (section 5.5), the refusal's fixture subject (section 9.3), and
# the coherence of the construction and init-check texts (sections 5.4, 6.1).
# Licence: AGPL-3.0-or-later.
# Why: the term `state guards` means the draws' membership conditions, and any
# other boolean conjunct in an init body is refused. The cell fails while the
# wording is absent and typechecks the fixture and both admitted membership
# shapes.
# Usage: strict scripts/state-guard-cells.janet \
#          [REQUIREMENTS] [CORPUS] [PILOT]
# Prints one line per assertion and END-MARKER-STATE-GUARD; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def corpus (or (get args 1) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def pilot (or (get args 2) (or (get (os/environ) "PILOT_DIR") (error "PILOT_DIR is not set"))))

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
    (do (printf "STATE-GUARD %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-absent {:args [:string :string] :ret :boolean} [what phrase]
  "print one dead-phrase assertion's result and count a hit"
  (if (absent? phrase)
    (do (printf "STATE-GUARD %s ok" what) true)
    (do (printf "FAIL %s: dead phrase survives: %s" what phrase) (++ failures) false)))

# Section 5.1: the definition, the refusal, the subject and the non-init scope.
(check "5.1-definition"
       "the term `state guards` names the membership conditions the action's `nondet` bindings carry")
(check "5.1-written-conjunct"
       "The condition is the binding's own set or a conjunct the body writes")
(check "5.1-refusal"
       "A boolean conjunct in an init body that is not an assignment, not a `nondet` binding and not a membership condition matches no row")
(check "5.1-subject"
       "`test/refusals/non-membership-guard.qnt` is the subject section 9.3 names for the shape")
(check "5.1-non-init-scope"
       "The non-init row's use of the term is unchanged")

# Section 5.5: the new shape is named in the R-CONSTRUCT including list.
(check "5.5-construct-row"
       "an init body carrying a boolean conjunct that is not an assignment, not a `nondet` binding and not a membership condition (section 5.1)")
(check-absent "5.5-old-row-tail"
              "under the definition in section 5.1, and a plain `def` declaration")

# Section 9.3: the refusal's fixture subject.
(check "9.3-fixture-subject"
       "The non-membership conjunct refusal of section 5.1 has its own subject, `test/refusals/non-membership-guard.qnt`")

# Coherence: section 5.4 guards each draw with the membership conditions the
# draw carries, and section 6.1 step 2 names the same widened vector as the
# init check's guards. The phrases were fixed in the current revision:
# the construction sentence and the init check now carry every membership
# conjunct the body writes, not the binding's own set alone.
(check "5.4-membership-guard"
       "guards each with the membership conditions the draw carries (section 5.1): its membership in the drawn set and every membership conjunct the body writes")
(check "5.4-narrowing-conjunct"
       "every membership conjunct the body writes, each emitted as `In <draw> <set>` over a `list`")
(check "6.1-membership-guard"
       "the draws and guards being the init action's `nondet` bindings and the membership conditions the draws carry (section 5.4): their membership in the drawn sets and every membership conjunct the body writes")

# Refusal-family siblings unchanged: D-19's totality claim and AC-7's subject
# rule still hold for the new refusal.
(check "D-19-totality" "`R-CONSTRUCT` refuses a form no row admits")
(check "AC-7-subject" "Every refusal code has a subject")

# The fixture is the rule-7 subject: it exists and carries the refused shape.
(def self (get (dyn *args*) 0))
(def slashes (string/find-all "/" self))
(def self-dir (if (empty? slashes) "." (string/slice self 0 (last slashes))))
(def repo-root (string self-dir "/.."))
(def fixture (string repo-root "/test/refusals/non-membership-guard.qnt"))
(def fixture-stat (os/stat fixture))
(if (nil? fixture-stat)
  (do (printf "FAIL fixture: %s is missing" fixture) (++ failures))
  (do
    (each [what phrase] [["fixture-init" "action init = all {"]
                         ["fixture-guard" "1 == 2"]
                         ["fixture-step" "action step = any {"]]
      (if (file-has? fixture phrase)
        (printf "STATE-GUARD %s ok" what)
        (do (printf "FAIL %s: %s lacks %s" what fixture phrase) (++ failures))))))

# Fresh-process typechecks: the refused shape is expressible Quint (so the
# refusal is a subset decision, not a syntax error), and both admitted shapes
# the definition names typecheck.
(def tmp (string "/tmp/qocq-f17-" (string (gensym))))
(os/mkdir tmp)

(defn/typed spit-fixture {:args [:string :string] :ret :string} [name body]
  "write one fixture file into the temp directory and return its path"
  (def path (string tmp "/" name))
  (spit path body)
  path)

(def membership-only
  (spit-fixture "membershiponly.qnt"
                (string "module MembershipOnly {\n"
                        "  var x: int\n\n"
                        "  action init =\n"
                        "    nondet v = Set(1, 2).oneOf();\n"
                        "    all { x' = v }\n\n"
                        "  action tick = all { x' = x }\n"
                        "  action step = any { tick }\n"
                        "}\n")))

(def written-membership
  (spit-fixture "writtenmembership.qnt"
                (string "module WrittenMembership {\n"
                        "  var x: int\n\n"
                        "  action init =\n"
                        "    nondet v = Set(1, 2).oneOf();\n"
                        "    all { x' = v, v.in(Set(1, 2)) }\n\n"
                        "  action tick = all { x' = x }\n"
                        "  action step = any { tick }\n"
                        "}\n")))

# The narrowing shape turned on: the draw's set is wider than the
# set a body-written membership conjunct names, so the widened guard vector is
# what keeps the emitted initial states faithful to the action.
(def narrowing-membership
  (spit-fixture "narrowingmembership.qnt"
                (string "module NarrowingMembership {\n"
                        "  var x: int\n\n"
                        "  action init =\n"
                        "    nondet v = Set(1, 2, 3).oneOf();\n"
                        "    all { x' = v, v.in(Set(1, 2)) }\n\n"
                        "  action tick = all { x' = x }\n"
                        "  action step = any { tick }\n"
                        "}\n")))

(defn/typed typecheck-ok {:args [:string] :ret :boolean} [path]
  "true when quint typecheck exits 0 on the fixture; quint prints nothing
  on success, so the exit code is the evidence, never the output"
  (zero? (sh (string "quint typecheck " (sh-quote path) " 2>&1"))))

(each [name path] [["fixture-refused-shape" fixture]
                   ["membership-only" membership-only]
                   ["written-membership" written-membership]
                   ["narrowing-membership" narrowing-membership]]
  (if (typecheck-ok path)
    (printf "STATE-GUARD typecheck-%s ok" name)
    (do (printf "FAIL typecheck-%s: %s does not typecheck" name path)
        (++ failures))))

(printf "STATE-GUARD fixtures=%s" tmp)
(printf "STATE-GUARD failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-STATE-GUARD")
(if (not= failures 0) (os/exit 1))
