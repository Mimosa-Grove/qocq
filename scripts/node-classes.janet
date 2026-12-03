#!/usr/bin/env janet
# Qocq node-class coverage cell.
# Licence: AGPL-3.0-or-later.
# Why: the sweeps enumerate fixtures, so a class the fixture set never writes is
# a silent absence. This cell enumerates the ADMITTED GRAMMAR'S NODE CLASSES
# from the classifier's own grammar - the accepted-opcode list read out of
# lib/classify.ml, plus the contract 5.1 declaration rows, the 5.2 type cases,
# the 5.2 type positions (map key and value, and the str positions), the
# 5.6 construct rows, the emitter's own collection and label walks, and the
# facts both components consume - maps each class to at least one probe and
# asserts the probe's verdict. A class with no probe is named as a gap, never
# skipped.
# Usage: strict scripts/node-classes.janet \
#          [CORPUS_ROOT] [QOCQ_BIN]
# Writes node-classes.tsv and prints END-MARKER-NODE-CLASSES.
# Exit 1 on a failed probe or an uncovered class.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def corpus
  (or (get (script-args) 0)
      (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def qocq (or (get (script-args) 1) "_build/default/bin/main.exe"))

(defn/typed quoted-tokens {:args [:string] :ret :array} [block]
  "every double-quoted token in a block, in source order"
  (def out @[])
  (var k 0)
  (var go true)
  (while go
    (def a (string/find "\"" block k))
    (if (nil? a)
      (set go false)
      (do
        (def b (string/find "\"" block (inc a)))
        (unless b (error "quoted token is unterminated"))
        (array/push out (string/slice block (inc a) b))
        (set k (inc b)))))
  out)

(defn/typed accepted-ops {:args [:string] :ret :array} [classify-path]
  "the accepted opcode list, read out of the classifier's grammar"
  (def text (string (slurp classify-path)))
  (def i (string/find "let accepted_ops =" text))
  (unless i (errorf "%s: no accepted_ops list" classify-path))
  (def j (string/find "]" text i))
  (unless j (errorf "%s: accepted_ops list is unterminated" classify-path))
  (quoted-tokens (string/slice text i j)))

(defn/typed probe-path {:args [:string] :ret :string} [p]
  "a probe path as given, or resolved under the corpus root"
  (if (or (string/has-prefix? "/" p) (os/stat p)) p (string corpus "/" p)))

# name probe expected-verdict expected-code covered-by
(def classes @{})

(defn/typed declare {:args [:string :string :string :string :string] :ret :nil}
  [name probe verdict code covered-by]
  "record one class row"
  (put classes name @{:probe probe :verdict verdict :code code :covered-by covered-by})
  nil)

# ---- expression classes: one per accepted opcode (the classifier's grammar) --
(def op-probes
  {"and" "test/fixtures/operators.qnt"
   "or" "test/fixtures/operators.qnt"
   "not" "test/fixtures/operators.qnt"
   "implies" "test/fixtures/operators.qnt"
   "iff" "test/fixtures/operators.qnt"
   "eq" "test/fixtures/operators.qnt"
   "neq" "test/fixtures/operators.qnt"
   "assign" "test/fixtures/operators.qnt"
   "actionAll" "test/fixtures/operators.qnt"
   "actionAny" "test/fixtures/operators.qnt"
   "iadd" "test/fixtures/operators.qnt"
   "isub" "test/fixtures/operators.qnt"
   "imul" "test/fixtures/operators.qnt"
   "iuminus" "test/fixtures/operators.qnt"
   "ilt" "test/fixtures/operators.qnt"
   "ilte" "test/fixtures/operators.qnt"
   "igt" "test/fixtures/operators.qnt"
   "igte" "test/fixtures/operators.qnt"
   "ite" "test/fixtures/operators.qnt"
   "Set" "test/fixtures/set-bool.qnt"
   "contains" "test/fixtures/membership-forms.qnt"
   "in" "test/fixtures/membership-forms.qnt"
   "get" "test/fixtures/map-record.qnt"
   "set" "test/fixtures/map-record.qnt"
   "field" "test/fixtures/map-record.qnt"
   "Rec" "test/fixtures/map-record.qnt"
   "with" "test/fixtures/rec-update.qnt"
   "variant" "test/refusals/variant-payload.qnt"
   "to" "test/refusals/universe-draw.qnt"})

# The classifier keeps the unprefixed spellings as aliases of the i-forms, and
# quint 0.34 emits only the i-forms and the receiver forms; an alias class is
# covered by its emitted twin rather than left as a gap.
(def op-aliases
  {"add" "iadd"
   "sub" "isub"
   "mul" "imul"
   "ineg" "iuminus"
   "neg" "iuminus"
   "lt" "ilt"
   "le" "ilte"
   "gt" "igt"
   "ge" "igte"
   "inM" "in"})

(def refused-ops {"variant" "R-CONSTRUCT" "to" "R-EXPR-UNIVERSE"})

(each op (accepted-ops "lib/classify.ml")
  (def probe (get op-probes op))
  (cond
    probe
    (if (get refused-ops op)
      (declare (string "expr-" op) probe "refuse" (get refused-ops op) "-")
      (declare (string "expr-" op) probe "emit" "-" "-"))
    (get op-aliases op)
    (declare (string "expr-" op) "" "-" "-" (get op-aliases op))
    (declare (string "expr-" op) "" "-" "-" "-")))

# ---- declaration classes: section 5.1's rows --------------------------------
(declare "decl-module" "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(declare "decl-var" "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(declare "decl-action-init" "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(declare "decl-action-step" "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(declare "decl-action-named" "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(declare "decl-nondet-binding" "test/fixtures/drawn-init.qnt" "emit" "-" "-")
(declare "decl-invariant" "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(declare "decl-observation" "synthetic/observation-drive.qnt" "emit" "-" "-")
(declare "decl-val-bundle" "test/refusals/companion-target.qnt" "emit" "-" "-")
(declare "decl-val-plain" "test/refusals/unselected-val.qnt" "emit" "-" "-")
(declare "decl-pure-val-nullary" "test/fixtures/untyped-const.qnt" "emit" "-" "-")
(declare "decl-pure-def-nullary" "test/fixtures/drawn-init.qnt" "emit" "-" "-")
(declare "decl-pure-def-parameterised" "test/fixtures/pure-def-params.qnt" "emit" "-" "-")
(declare "decl-type-sum" "test/fixtures/bool-membership.qnt" "emit" "-" "-")
(declare "decl-type-record" "test/fixtures/map-record.qnt" "emit" "-" "-")
(declare "decl-type-str" "test/fixtures/str-const.qnt" "emit" "-" "-")
(declare "decl-plain-def" "test/refusals/plain-def.qnt" "refuse" "R-CONSTRUCT" "-")

# ---- type classes: section 5.2's cases -------------------------------------
(declare "type-int" "test/fixtures/operators.qnt" "emit" "-" "-")
(declare "type-bool" "test/fixtures/operators.qnt" "emit" "-" "-")
(declare "type-nullary-sum" "test/fixtures/bool-membership.qnt" "emit" "-" "-")
(declare "type-declared-set" "test/fixtures/set-bool.qnt" "emit" "-" "-")
(declare "type-map" "test/fixtures/map-record.qnt" "emit" "-" "-")
(declare "type-record" "test/fixtures/map-record.qnt" "emit" "-" "-")
(declare "type-closed-str" "test/fixtures/str-const.qnt" "emit" "-" "-")

# ---- type-position classes: the 5.2 rows over every annotation position -----
# Case 5: a map's key and value are cases 1 to 3.
(declare "type-map-key-int" "test/fixtures/map-record.qnt" "emit" "-" "-")
(declare "type-map-value-int" "test/fixtures/map-record.qnt" "emit" "-" "-")
(declare "type-map-key-bool" "test/fixtures/map-bool-key.qnt" "emit" "-" "-")
(declare "type-map-value-bool" "test/fixtures/map-bool-value.qnt" "emit" "-" "-")
(declare "type-map-key-sum" "test/fixtures/map-sum.qnt" "emit" "-" "-")
(declare "type-map-value-sum" "test/fixtures/map-sum.qnt" "emit" "-" "-")
(declare "type-map-key-str" "test/refusals/str-key-param.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
(declare "type-map-key-record" "test/refusals/map-record-key.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "type-map-value-str" "test/refusals/map-str-value.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "type-map-value-map" "test/refusals/map-nested.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "type-map-value-set" "test/refusals/map-set-value.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "type-map-key-set" "test/refusals/map-set-key.qnt" "refuse" "R-CONSTRUCT" "-")

# Case 7: a str position is admitted only when the module carries a value set.
(declare "type-str-state-var-closed" "test/fixtures/str-const.qnt" "emit" "-" "-")
(declare "type-str-parameter-closed" "test/fixtures/str-param-lit.qnt" "emit" "-" "-")
(declare "type-str-parameter-open" "test/refusals/str-parameter.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
(declare "type-str-record-field-closed" "test/fixtures/str-field-lit.qnt" "emit" "-" "-")
(declare "type-str-record-field-open" "test/refusals/str-record-field.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
(declare "type-str-set-element-closed" "test/fixtures/str-set-lit.qnt" "emit" "-" "-")
(declare "type-str-set-element-open" "test/refusals/set-of-str.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
(declare "type-str-map-value-open" "test/refusals/map-str-value-open.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
# The fact-source axis of case 7: a field label is a string node and not a
# value, so it cannot carry the module's closed-literal fact.
(declare "type-str-parameter-label-only" "test/refusals/str-label-only.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
(declare "type-str-record-field-label-only" "test/refusals/str-label-field.qnt" "refuse" "R-TYPE-STR-OPEN" "-")
# The declared-type container of case 5: a map reached through a record field
# type emits its helper.
(declare "type-map-declared-body" "test/fixtures/rec-map.qnt" "emit" "-" "-")

# ---- construction-site classes: the term positions the emitter types from
# context, the record-shape rules and the structural type identity.
# Every one of these positions carried a placeholder
# before the current rule, so the rows pin the resolution and the
# refusals.
(declare "construct-site-ite-branches" "test/fixtures/if-record-branches.qnt" "emit" "-" "-")
(declare "construct-site-with-operand" "test/fixtures/with-record-literal.qnt" "emit" "-" "-")
(declare "construct-site-call-argument" "test/fixtures/record-arg-order.qnt" "emit" "-" "-")
(declare "construct-site-call-argument-shared-body" "test/fixtures/duplicate-record.qnt" "emit" "-" "-")
(declare "construct-site-set-element" "test/fixtures/declared-set-var.qnt" "emit" "-" "-")
(declare "construct-site-set-argument" "test/fixtures/declared-set-arg.qnt" "emit" "-" "-")
(declare "construct-site-draw-element" "test/fixtures/declared-set-draw.qnt" "emit" "-" "-")
(declare "construct-site-record-field-set" "test/refusals/partial-record.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "construct-site-record-unknown-field" "test/refusals/unknown-field.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "construct-site-record-field-type" "test/refusals/wrong-field-type.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "construct-site-draw-unresolved" "test/refusals/unresolved-draw.qnt" "refuse" "R-CONSTRUCT" "-")
(declare "canonical-record-body" "test/fixtures/canonical-record.qnt" "emit" "-" "-")

# ---- construct classes: section 5.6's rows ---------------------------------
(declare "construct-run" "test/refusals/run.qnt" "emit" "-" "-")
(declare "construct-val-set" "test/refusals/prop-value.qnt" "emit" "-" "-")
(declare "construct-val-unselected" "test/refusals/unselected-val.qnt" "emit" "-" "-")

# ---- emitter-path classes: the emitter's own collection and label walks ----
# The domain above enumerates the grammar. It cannot see a path the EMITTER
# walks and the fixture set never writes, which is how the helper collection
# and the label-as-literal rule has stayed green across the rule's revisions. These
# rows are read out of the emitter's source: every type collection
# Emit.map_types reads, and every opcode arm of the shared literal walk
# (Strlits.literals_in). A source or an arm with no row is a gap, so a new
# emitter path fails this cell until a probe covers it.

(defn/typed source-region {:args [:string :string] :ret :string} [path opener]
  "the source text from an opener line up to the next top-level let"
  (def text (string (slurp path)))
  (def i (string/find opener text))
  (unless i (errorf "%s: no %s" path opener))
  (def j (string/find "\nlet " text (+ i (length opener))))
  (string/slice text i (or j (length text))))

(defn/typed ctx-fields {:args [:string] :ret :array} [region]
  "every ctx.<field> name the region reads, in source order, unique"
  (def out @[])
  (var i (string/find "ctx." region))
  (while i
    (def start (+ i 4))
    (var j start)
    (while (and (< j (length region))
                (let [b (get region j)]
                  (or (and (>= b 97) (<= b 122)) (= b 95))))
      (set j (+ j 1)))
    (def name (string/slice region start j))
    (unless (or (empty? name) (index-of name out)) (array/push out name))
    (set i (string/find "ctx." region j)))
  out)

(defn/typed opcode-arms {:args [:string] :ret :array} [region]
  "every named opcode the literal walk matches on, in source order, unique"
  (def out @[])
  (def opener "opcode = Ir.Other \"")
  (var i (string/find opener region))
  (while i
    (def start (+ i (length opener)))
    (def j (string/find "\"" region start))
    (def name (string/slice region start j))
    (unless (index-of name out) (array/push out name))
    (set i (string/find opener region (inc j))))
  out)

(def map-source-probes
  {"vars" ["test/refusals/map-var.qnt" "refuse" "R-CONSTRUCT"]
   "consts" ["test/refusals/map-const.qnt" "refuse" "R-CONSTRUCT"]
   "funcs" ["test/fixtures/map-record.qnt" "emit" "-"]
   "types" ["test/fixtures/rec-map.qnt" "emit" "-"]})

(each src (ctx-fields (source-region "lib/emit.ml" "let map_types ctx ="))
  (def p (get map-source-probes src))
  (if p
    (declare (string "emit-map-source-" src) (get p 0) (get p 1) (get p 2) "-")
    (declare (string "emit-map-source-" src) "" "-" "-" "-")))

(def literal-arm-probes
  {"variant" ["test/refusals/variant-payload.qnt" "refuse" "R-CONSTRUCT"]
   "Rec" ["test/fixtures/str-field-lit.qnt" "emit" "-"]
   "field" ["test/refusals/str-label-field.qnt" "refuse" "R-TYPE-STR-OPEN"]
   "with" ["test/refusals/str-label-only.qnt" "refuse" "R-TYPE-STR-OPEN"]})

(each arm (opcode-arms (source-region "lib/strlits.ml" "let rec literals_in"))
  (def p (get literal-arm-probes arm))
  (if p
    (declare (string "emit-literal-arm-" arm) (get p 0) (get p 1) (get p 2) "-")
    (declare (string "emit-literal-arm-" arm) "" "-" "-" "-")))

# ---- shared-fact enforcement: the facts both components consume -------------
# Each row names a grammatical fact classification and emission both read, the
# shared home each component calls, the local derivations that must not
# reappear, and a probe whose verdict exercises the fact. The checks read both
# components' source, so a fact re-derived on one side is a gap, never a
# silent agreement by coincidence.

(defn/typed contains-sub? {:args [:string :string] :ret :boolean} [hay needle]
  "true when a substring occurs"
  (not (nil? (string/find needle hay))))

(defn/typed any-present? {:args [:array :string] :ret :boolean} [needles hay]
  "true when any substring occurs"
  (var found false)
  (each n needles (when (contains-sub? hay n) (set found true)))
  found)

(def classify-src (string (slurp "lib/classify.ml")))
(def emit-src (string (slurp "lib/emit.ml")))
(def shared-gaps @[])

(defn/typed shared-fact
  {:args [:string :string :string :array :array :string :string :string :string]
   :ret :nil}
  [name classify-ref emit-ref classify-forbidden emit-forbidden probe verdict code covered]
  "record one shared-fact row and its single-derivation checks"
  (def row-name (string "shared-fact-" name))
  (def ok
    (and (contains-sub? classify-src classify-ref)
         (contains-sub? emit-src emit-ref)
         (not (any-present? classify-forbidden classify-src))
         (not (any-present? emit-forbidden emit-src))))
  (declare row-name probe verdict code covered)
  (unless ok (array/push shared-gaps row-name))
  nil)

(shared-fact "strlit-value-set" "Strlits.closed_present" "Strlits.literals_in"
  @["let rec literals_in"] @["let rec literals_in"]
  "test/fixtures/str-field-lit.qnt" "emit" "-" "-")
(shared-fact "decl-lookup" "Grammar.decl_by_name" "Grammar.decl_by_name"
  @["let decl_by_name "] @["let decl_by_name "]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "action-name" "Grammar.is_action_named" "Grammar.is_action_named"
  @["let is_action_named "] @["let is_action_named "]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "body-elements" "Grammar.body_elements" "Grammar.body_elements"
  @["let body_elements" "let rec strip_lets"] @["match strip_lets body with" "let rec strip_lets"]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "assignment-shape" "Grammar.is_assignment" "Grammar.is_assignment"
  @["let is_assignment"] @["opcode = Ir.Assign; _ -> false"]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "assign-pair" "Grammar.assign_pair" "Grammar.assign_pair"
  @["opcode = Ir.Assign; args = [ Ir.Name"] @["opcode = Ir.Assign; args = [ Ir.Name"]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "body-elements" "Grammar.body_elements" "Grammar.body_elements"
  @["let body_elements"] @["match strip_lets body with"]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "membership-order" "Grammar.membership_operands" "Grammar.membership_operands"
  @["Ir.Other \"contains\", [ s; x ]" "Ir.Other \"in\", [ x; s ]"]
  @["Ir.Other \"contains\", [ s; x ]" "Ir.Other \"in\", [ x; s ]"]
  "test/fixtures/membership-forms.qnt" "emit" "-" "-")
# The membership spellings are one predicate too: a local copy of the triple in
# either component is a gap.
(shared-fact "membership-spellings" "Grammar.is_membership_op" "Grammar.is_membership_op"
  @["Some (\"in\" | \"contains\""] @["\"contains\" | \"in\" | \"inM\""]
  "test/fixtures/membership-forms.qnt" "emit" "-" "-")
(shared-fact "type-body" "Grammar.resolve_body" "Grammar.resolve_body"
  @["List.assoc_opt name env.tys"] @["Option.value (Grammar.type_body types name)"]
  "test/fixtures/rec-map.qnt" "emit" "-" "-")
# The recursive resolution has one home too: a local fuel-capped descent in
# either component would be the same fact derived twice with a different
# termination (the shared-fact check).
(shared-fact "type-resolve" "Grammar.resolve_deep" "Grammar.resolve_body"
  @["let rec go fuel t" "go 16 t"]
  @["TConst name -> Option.value (Grammar.type_body types name)"]
  "test/refusals/deep-alias.qnt" "refuse" "R-TYPE-SET-ELEM" "-")
(shared-fact "opcode-alias" "Grammar.canonical" "Grammar.canonical"
  @[]
  @["Ir.Other \"add\"" "Ir.Other \"sub\"" "Ir.Other \"mul\"" "Ir.Other \"ineg\""
    "Ir.Other \"neg\"" "Ir.Other \"lt\"" "Ir.Other \"le\"" "Ir.Other \"gt\""
    "Ir.Other \"ge\"" "Ir.Other \"inM\""]
  "" "-" "-" "expr-iadd")

# The result-type opcode families, the state-variable predicate and the bundle
# name are single-homed the same way: each component reads the grammar's one
# derivation, and the local spelling of the fact is a gap (the shared-fact
# check).
(shared-fact "int-ops" "Grammar.int_ops" "Grammar.int_ops"
  @["[ \"iadd\"; \"isub\"; \"imul\"; \"iuminus\" ]"]
  @["[ \"iadd\"; \"isub\"; \"imul\"; \"iuminus\" ]"]
  "test/fixtures/operators.qnt" "emit" "-" "-")
(shared-fact "bool-ops" "Grammar.bool_ops" "Grammar.bool_ops"
  @["[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"length\" ]"
    "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"subseteq\"; \"oneOf\" ]"]
  @["[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"length\" ]"
    "[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\"; \"contains\"; \"in\"; \"subseteq\"; \"oneOf\" ]"]
  "test/fixtures/operators.qnt" "emit" "-" "-")
(shared-fact "cmp-ops" "Grammar.cmp_ops" "Grammar.bool_ops"
  @["[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\" ]"]
  @["[ \"ilt\"; \"ilte\"; \"igt\"; \"igte\" ]"]
  "test/fixtures/operators.qnt" "emit" "-" "-")
(shared-fact "state-var" "Grammar.is_state_var" "Grammar.is_state_var"
  @["d.Ir.kind = Ir.Var"] @["| Ir.Var, Some"]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "bundle-name" "Grammar.bundle_name" "Grammar.bundle_name"
  @["\"inv\""] @["\"inv\""]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")
(shared-fact "phase-names" "Grammar.init_name" "Grammar.init_name"
  @["\"init\"" "\"step\""] @["\"init\"" "\"step\""]
  "test/fixtures/invariant-basics.qnt" "emit" "-" "-")

# The alias table is the operator function's own source: a second mapping in
# the shared module would be the same fact derived twice.
(def grammar-src (string (slurp "lib/grammar.ml")))
(unless (contains-sub? grammar-src "List.assoc_opt op aliases")
  (array/push shared-gaps "shared-fact-opcode-alias-derived"))

# Every alias spelling the shared table carries is an accepted spelling, and
# its canonical form is too: the classifier's accept list and the emitter's
# translation table cannot drift apart without a row here.
(defn/typed grammar-alias-pairs {:args [:string] :ret :array} [path]
  "the (legacy, canonical) pairs read out of the shared grammar module"
  (def text (string (slurp path)))
  (def i (string/find "let aliases =" text))
  (unless i (errorf "%s: no aliases table" path))
  (def toks (quoted-tokens (string/slice text i (length text))))
  (def pairs @[])
  (var k 0)
  (while (< (+ k 1) (length toks))
    (array/push pairs @[(get toks k) (get toks (inc k))])
    (set k (+ k 2)))
  pairs)

(def accepted (accepted-ops "lib/classify.ml"))
(each pair (grammar-alias-pairs "lib/grammar.ml")
  (each spelling pair
    (unless (index-of spelling accepted)
      (array/push shared-gaps (string "shared-fact-opcode-alias-spelling-" spelling)))))

# ---- the run ---------------------------------------------------------------
(def cache @{})
(defn/typed cells {:args [:string] :ret :array} [path]
  "the report line's cells for one probe, read once"
  (def full (probe-path path))
  (unless (get cache full)
    (def out (sh-capture (string qocq " report " (sh-quote full))))
    (put cache full (string/split "\t" (string/trim out))))
  (get cache full))

(def failures @[])
(def gaps @[])
(each g shared-gaps (array/push gaps g))
(def rows @["class\tprobe\tverdict\tcode\tresult"])

(each name (sorted (pairs classes))
  (def k (get name 0))
  (def entry (get name 1))
  (def probe (entry :probe))
  (def covered-by (entry :covered-by))
  (cond
    (not (or (empty? covered-by) (= covered-by "-")))
    (array/push rows (string k "\t" "-" "-" "-" "\tcovered-by " covered-by))
    (empty? probe)
    (do (array/push gaps k)
        (array/push rows (string k "\t-" "-" "-" "\tgap")))
    (do
      (def got (cells probe))
      (def verdict (get got 1))
      (def code (get got 2))
      (def ok (and (= verdict (entry :verdict)) (= code (entry :code))))
      (unless ok (array/push failures (string k " expected " (entry :verdict) "/" (entry :code)
                                             " got " verdict "/" code)))
      (array/push rows (string k "\t" probe "\t" verdict "\t" code "\t" (if ok "pass" "fail"))))))

(spit "node-classes.tsv" (string (string/join rows "\n") "\n"))

(def total (length (pairs classes)))
(def covered
  (length (filter |(or (not (empty? ((get $ 1) :probe)))
                        (let [cb ((get $ 1) :covered-by)]
                          (not (or (empty? cb) (= cb "-")))))
                  (pairs classes))))
(print (string "NODE-CLASSES total=" total " covered=" covered " gaps=" (length gaps)))
(each g gaps (print (string "NODE-CLASS-GAP " g)))
(if (and (empty? failures) (empty? gaps))
  (do (print "RESULT: pass") (print "END-MARKER-NODE-CLASSES pass"))
  (do (each f failures (print (string "NODE-CLASS-FAIL " f)))
      (print "RESULT: fail")
      (print "END-MARKER-NODE-CLASSES fail")
      (os/exit 1)))
