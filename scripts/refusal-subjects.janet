#!/usr/bin/env janet
# Qocq refusal subjects: every refusal code and construct clause has a subject.
# Usage: strict scripts/refusal-subjects.janet \
#          [QOCQ_BIN]
# Writes refusal-subjects.tsv and prints END-MARKER-REFUSAL-SUBJECTS.
# Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def qocq (or (get (script-args) 0) "_build/default/bin/main.exe"))
(def failures @[])

(defn/typed cells-of {:args [:string] :ret :array} [line]
  (string/split "\t" (string/trim line)))

(defn/typed report {:args [:string] :ret :array} [path]
  (cells-of (sh-capture (string qocq " report " (sh-quote path)))))

(defn/typed has-code? {:args [:array :string] :ret :boolean} [cells code]
  (and (>= (length cells) 3) (= (get cells 2) code)))

(defn/typed constructs {:args [:array] :ret :string} [cells]
  (if (>= (length cells) 5) (get cells 4) "-"))

(def rows @["subject\tkind\tcode\tresult"])

(def entry-subjects
  [["test/refusals/const.qnt" "R-CONST"]
   ["test/refusals/assume.qnt" "R-ASSUME"]
   ["test/refusals/range.qnt" "R-EXPR-RANGE"]
   ["test/refusals/arith.qnt" "R-EXPR-ARITH"]
   ["test/refusals/construct.qnt" "R-CONSTRUCT"]
   ["test/refusals/disjunctive-init.qnt" "R-CONSTRUCT"]
   ["test/refusals/duplicate-assignment.qnt" "R-CONSTRUCT"]
   ["test/refusals/init-read.qnt" "R-CONSTRUCT"]
   ["test/refusals/nested-disjunction.qnt" "R-CONSTRUCT"]
   ["test/refusals/non-membership-guard.qnt" "R-CONSTRUCT"]
   ["test/refusals/partial-assignment.qnt" "R-CONSTRUCT"]
   ["test/refusals/interp.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/strlen.qnt" "R-CONSTRUCT"]
   ["test/refusals/strord.qnt" "R-CONSTRUCT"]
   ["test/refusals/strcopy2.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/computed.qnt" "R-EXPR-COLLECTION"]
   ["test/refusals/companion-shape.qnt" "R-MODULE"]
   ["test/refusals/str-key-param.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/str-key-use.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/alias-list-param.qnt" "R-TYPE-LIST"]
   ["test/refusals/set-int-param.qnt" "R-TYPE-SET-ELEM"]
   # The shared-fact check: the rank-12 code applies whatever the
   # alias-chain depth, because the element type resolves to a record.
   ["test/refusals/deep-alias.qnt" "R-TYPE-SET-ELEM"]
   ["test/refusals/str-concat-param.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/rec-eq-param.qnt" "R-CONSTRUCT"]
   ["test/refusals/step-conjunction.qnt" "R-CONSTRUCT"]
   ["test/refusals/step-inline-disjunct.qnt" "R-CONSTRUCT"]
   # equality between set values (section 5.3, rank 9).
   ["test/refusals/set-eq-guard.qnt" "R-EXPR-COLLECTION"]
   ["test/refusals/set-eq-collapse.qnt" "R-EXPR-COLLECTION"]
   # a pure form that reads a state variable (section 5.1).
   ["test/refusals/pure-val-reads-state.qnt" "R-CONSTRUCT"]
   ["test/refusals/pure-def-reads-state.qnt" "R-CONSTRUCT"]
   ["test/refusals/pure-fun-reads-state.qnt" "R-CONSTRUCT"]
   # a type alias that matches no section 5.1 type row (D-19).
   ["test/refusals/alias-int.qnt" "R-CONSTRUCT"]
   ["test/refusals/alias-chain.qnt" "R-CONSTRUCT"]
   # an untyped nullary constant whose body is not a literal.
   ["test/refusals/untyped-arith.qnt" "R-CONSTRUCT"]
   # a tuple expression (section 5.3).
   ["test/refusals/tuple.qnt" "R-CONSTRUCT"]
   # a map whose key or value is outside section 5.2 cases 1 to 3.
   ["test/refusals/map-str-value.qnt" "R-CONSTRUCT"]
   ["test/refusals/map-record-key.qnt" "R-CONSTRUCT"]
   ["test/refusals/map-nested.qnt" "R-CONSTRUCT"]
   ["test/refusals/map-set-value.qnt" "R-CONSTRUCT"]
   ["test/refusals/map-set-key.qnt" "R-CONSTRUCT"]
   # a str type position outside the closed-literal rule.
   ["test/refusals/map-str-value-open.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/str-parameter.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/str-record-field.qnt" "R-TYPE-STR-OPEN"]
   # a str position whose module's only string nodes are labels.
   ["test/refusals/str-label-only.qnt" "R-TYPE-STR-OPEN"]
   ["test/refusals/str-label-field.qnt" "R-TYPE-STR-OPEN"]
   # no admitted expression denotes a map value, so no map reaches
   # the emitter through a state variable or a constant.
   ["test/refusals/map-var.qnt" "R-CONSTRUCT"]
   ["test/refusals/map-const.qnt" "R-CONSTRUCT"]
   # a record literal whose field set or field type does not match
   # its declared record (section 5.2 case 6, D-19).
   ["test/refusals/partial-record.qnt" "R-CONSTRUCT"]
   ["test/refusals/unknown-field.qnt" "R-CONSTRUCT"]
   ["test/refusals/wrong-field-type.qnt" "R-CONSTRUCT"]
   # a term position with no resolvable type is refused, never
   # emitted with a placeholder.
   ["test/refusals/unresolved-draw.qnt" "R-CONSTRUCT"]])

(each [path code] entry-subjects
  (def cells (report path))
  (def ok (and (>= (length cells) 3) (= (get cells 1) "refuse") (= (get cells 2) code)))
  (unless ok (array/push failures (string path " expected " code)))
  (array/push rows (string path "\tentry\t" code "\t" (if ok "pass" "fail"))))

(def construct-subjects
  [["test/refusals/run.qnt" @["R-RUN"]]
   ["test/refusals/prop-value.qnt" @["R-VAL-SET" "R-VAL-UNSELECTED"]]
   ["test/refusals/unselected-val.qnt" @["R-VAL-UNSELECTED"]]])

(each [path wanted] construct-subjects
  (def cells (report path))
  (def got (constructs cells))
  (def ok (and (= (get cells 1) "emit") (all |(string/find $ got) wanted)))
  (unless ok (array/push failures (string path " expected constructs " (string/join wanted ",") " got " got)))
  (array/push rows (string path "\tconstruct\t" (string/join wanted ",") "\t" (if ok "pass" "fail"))))

# E codes: gate refusals.
(def unknown-out (sh-capture (string qocq " emit " (sh-quote "test/refusals/unknown-property.qnt") " noSuchProperty")))
(def unknown-ok (not (nil? (string/find "EMIT-UNKNOWN-PROPERTY" unknown-out))))
(unless unknown-ok (array/push failures "EMIT-UNKNOWN-PROPERTY subject did not fire"))
(array/push rows (string "test/refusals/unknown-property.qnt\tgate\tEMIT-UNKNOWN-PROPERTY\t" (if unknown-ok "pass" "fail")))

(def companion-out
  (sh-capture
    (string qocq " emit --strengthen " (sh-quote "/nonexistent/companion.qnt")
            " --out /tmp/qocq-companion-refusal "
            (sh-quote "test/refusals/companion-missing.qnt"))))
(def companion-ok (not (nil? (string/find "R-COMPANION-MISSING" companion-out))))
(unless companion-ok (array/push failures "R-COMPANION-MISSING subject did not fire"))
(array/push rows (string "test/refusals/companion-missing.qnt\tgate\tR-COMPANION-MISSING\t" (if companion-ok "pass" "fail")))

(each pin ["test/refusals/pin-moved.pin" "test/refusals/pin-missing.pin"]
  (def ok (os/stat pin))
  (unless ok (array/push failures (string pin " is absent")))
  (array/push rows (string pin "\tgate\t" (if (string/find "moved" pin) "PIN-STATEMENT-MOVED" "PIN-MISSING") "\t" (if ok "pass" "fail"))))

# a companion that imports a second module beside the target.
(def second-import-out
  (sh-capture
    (string qocq " emit --strengthen " (sh-quote "test/refusals/companion-second-import.qnt")
            " --out /tmp/qocq-companion-second "
            (sh-quote "test/refusals/companion-missing.qnt"))))
(def second-import-ok
  (and (not (nil? (string/find "R-MODULE" second-import-out)))
       (not (nil? (string/find "import companionSecondHelper" second-import-out)))))
(unless second-import-ok
  (array/push failures "R-MODULE second-import companion subject did not fire"))
(array/push rows (string "test/refusals/companion-second-import.qnt\tgate\tR-MODULE\t" (if second-import-ok "pass" "fail")))

(spit "refusal-subjects.tsv" (string (string/join rows "\n") "\n"))
(if (empty? failures)
  (do (print (string "REFUSAL-SUBJECTS rows=" (length rows))) (print "END-MARKER-REFUSAL-SUBJECTS pass"))
  (do (each f failures (print (string "REFUSAL-SUBJECT-FAIL " f)))
      (print "END-MARKER-REFUSAL-SUBJECTS fail")
      (os/exit 1)))
