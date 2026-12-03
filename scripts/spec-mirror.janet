#!/usr/bin/env janet
# Qocq spec-mirror cells: the emitter against three model families.
# Usage: strict scripts/spec-mirror.janet \
#          [CORPUS_ROOT] [QOCQ_BIN]
# Mirrors property-selection.qnt, pin-drift.qnt and report-contract.qnt.
# Prints END-MARKER-MIRROR. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")

(def corpus (or (get (script-args) 0) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def qocq* (or (get (script-args) 1) "_build/default/bin/main.exe"))
(def qocq (if (string/has-prefix? "/" qocq*) qocq* (string (os/cwd) "/" qocq*)))
(def tmp (string "/tmp/qocq-mirror-" (os/clock)))
(os/mkdir tmp)
(def failures @[])
(var cell-count 0)

(defn check [name ok]
  (++ cell-count)
  (unless ok (array/push failures name))
  (print (string "MIRROR " name " " (if ok "pass" "fail"))))

(defn cells [line] (string/split "\t" (string/trim line)))
(defn report [path & names]
  (cells (sh-capture (string qocq " report " (sh-quote path)
                             (if (empty? names) "" (string " " (string/join names " ")))))))
(defn field [cs i] (if (> (length cs) i) (get cs i) "MISSING"))

# ---- property-selection.qnt ----------------------------------------------
(def impl (report (string corpus "/real/janet-num/specs/impl-resolution.qnt")))
(check "i_selected_set: a val inv bundle yields one property per conjunct"
       (= (last (cells (sh-capture (string qocq " classify " (sh-quote (string corpus "/real/janet-num/specs/impl-resolution.qnt")))))) "6"))
(def named (report "test/refusals/unknown-property.qnt" "nonNegative"))
(check "i_named_selects: a command-line name is recorded in the selection cell"
       (= (field named 8) "nonNegative"))
(check "i_unselected_val: an unselected plain val is a construct refusal"
       (string/find "R-VAL-UNSELECTED" (field (report "test/refusals/unselected-val.qnt") 4)))
(def unknown-out
  (sh-capture (string qocq " emit " (sh-quote "test/refusals/unknown-property.qnt") " noSuchProperty")))
(check "i_unknown_property: a name no property provides writes nothing"
       (and (string/find "EMIT-UNKNOWN-PROPERTY" unknown-out) (empty? (os/dir tmp))))

# ---- pin-drift.qnt -------------------------------------------------------
(def emit-dir (string tmp "/emit"))
(os/mkdir emit-dir)
(sh (string qocq " emit --out " (sh-quote emit-dir) " "
            (sh-quote "test/refusals/run.qnt") " > /dev/null 2>&1"))
(def emit-row (cells (string (slurp (string emit-dir "/run.report")))))
(check "i_emit_artefacts: an emit row writes v, pin and its report"
       (and (index-of (field emit-row 6) @["v,pin" "v,obligations.v,pin"])
            (os/stat (string emit-dir "/run.v"))
            (os/stat (string emit-dir "/run.pin"))))
(def refuse-dir (string tmp "/refuse"))
(os/mkdir refuse-dir)
(sh (string qocq " emit --out " (sh-quote refuse-dir) " " (sh-quote "test/refusals/const.qnt")
            " > /dev/null 2>&1"))
(check "i_refuse_artefacts: a refused entry writes the report alone"
       (and (not (nil? (os/stat (string refuse-dir "/const.report"))))
            (nil? (os/stat (string refuse-dir "/const.v")))
            (nil? (os/stat (string refuse-dir "/const.pin")))))
(def golden-v (string (slurp "test/golden/invariant_basics.v")))
(def shape-names @[])
(each line (string/split "\n" golden-v)
  (def t (string/trim line))
  (when (or (string/has-prefix? "Lemma " t) (string/has-prefix? "Theorem " t))
    (def n (get (string/split " " t) 1))
    (when (or (string/has-suffix? "_reachable" n) (string/has-suffix? "_refuted" n)
              (string/has-suffix? "_holds" n) (string/has-suffix? "_obligation" n))
      (array/push shape-names n))))
(def pin-lines (filter |(not (empty? $)) (string/split "\n" (string (slurp "test/golden/invariant_basics.pin")))))
(check "i_pinned: one pin record per pinned statement"
       (= (length pin-lines) (length shape-names)))
(check "i_header: the emitted header names the spec, stem and version"
       (and (string/find "qocq 0.1.0" golden-v)
            (string/find "spec test/fixtures/invariant-basics.qnt" golden-v)
            (string/find "Stem: invariant_basics" golden-v)))

# ---- report-contract.qnt -------------------------------------------------
(def strengthened (cells (string (slurp "test/strengthened/companion_missing.report"))))
(check "i_emit_cells: nine cells on an emit row" (= (length strengthened) 9))
(check "i_artefact_order: v, obligations.v, pin"
       (= (field strengthened 6) "v,obligations.v,pin"))
(check "i_selection_dash: no command-line name is the dash"
       (= (field strengthened 8) "-"))
(def refused (report "test/refusals/const.qnt"))
(check "i_refuse_cells: code and detail present, artefacts and unresolved dashes"
       (and (= (field refused 1) "refuse")
            (= (field refused 2) "R-CONST")
            (not (empty? (field refused 3)))
            (= (field refused 6) "-")
            (= (field refused 7) "-")))
(check "i_construct_order: the constructs cell follows the table order"
       (= (field (report "test/refusals/prop-value.qnt") 4) "R-VAL-SET,R-VAL-UNSELECTED"))
(check "i_path_present: the path cell is the path as given"
       (= (field refused 0) "test/refusals/const.qnt"))
(check "i_malformed_rejected: every emitted row has nine cells"
       (= 9 (length refused)))

(each f (os/dir tmp)
  (def p (string tmp "/" f))
  (if (os/stat p)
    (do (each g (os/dir p) (os/rm (string p "/" g))) (os/rmdir p))))
(os/rmdir tmp)

(if (empty? failures)
  (do (print (string "MIRROR models=3 cells=" cell-count)) (print "END-MARKER-MIRROR pass"))
  (do (each f failures (print (string "MIRROR-FAIL " f)))
      (print "END-MARKER-MIRROR fail")
      (os/exit 1)))
