#!/usr/bin/env janet
# Qocq emitted-shape cells: the record and map emission (requirements 5.2
# cases 5 and 6), the identifier escape (2.1), membership in a bool context
# (5.3), the draw-parameterised init check (5.4, 6.1), the pin-line order
# and the corpus's guard-carrying emit rows (AC-1).
# Usage: strict scripts/emitted-cells.janet \
#          [CORPUS_ROOT] [QOCQ_BIN]
# Prints END-MARKER-EMITTED-CELLS. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def corpus
  (or (get (script-args) 0)
      (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def qocq*
  (or (get (script-args) 1) "_build/default/bin/main.exe"))
(def qocq (if (string/has-prefix? "/" qocq*) qocq* (string (os/cwd) "/" qocq*)))
(def rocq (or (get (os/environ) "QOCQ_ROCQ") "rocq"))
(def dir (string "/tmp/qocq-emitted-" (string (os/clock))))
(os/mkdir dir)
(def failures @[])

(defn/typed check {:args [:string :boolean] :ret :nil} [name ok]
  "record one cell's verdict"
  (unless ok (array/push failures name))
  (print (string "EMITTED " name " " (if ok "pass" "fail"))))

(defn/typed content {:args [:string] :ret :string} [name]
  "the emitted file's text, empty when absent"
  (def p (string dir "/" name))
  (if (os/stat p) (string (slurp p)) ""))

(defn/typed emit {:args [:string] :ret :number} [path]
  "emit one spec into the cell directory"
  (sh (string (sh-quote qocq) " emit --out " (sh-quote dir) " " (sh-quote path)
              " > " (sh-quote (string dir "/emit.log")) " 2>&1")))

(defn/typed compile {:args [:string] :ret :number} [name]
  "compile one emitted file with the library root mapped"
  (sh (string (sh-quote rocq) " compile -Q lib \"\" " (sh-quote (string dir "/" name))
              " > " (sh-quote (string dir "/compile-" name ".log")) " 2>&1")))

(def fixtures
  [["test/fixtures/map-record.qnt" "map_record.v"]
   ["test/fixtures/keywords.qnt" "keywords.v"]
   ["test/fixtures/bool-membership.qnt" "bool_membership.v"]
   ["test/fixtures/drawn-init.qnt" "drawn_init.v"]
   ["test/fixtures/pin-order.qnt" "pin_order.v"]
   ["test/fixtures/pure-def-params.qnt" "pure_def_params.v"]
   ["test/fixtures/untyped-const.qnt" "untyped_const.v"]
   ["test/fixtures/set-bool.qnt" "set_bool.v"]
   ["test/fixtures/stutter-only.qnt" "stutter_only.v"]
   ["test/fixtures/empty-set.qnt" "empty_set.v"]
   ["test/fixtures/dup-step.qnt" "dup_step.v"]
   ["test/fixtures/rec-update.qnt" "rec_update.v"]
   ["test/fixtures/init-in-step.qnt" "init_in_step.v"]
   ["test/fixtures/str-const.qnt" "str_const.v"]
   ["test/fixtures/str-field-lit.qnt" "str_field_lit.v"]
   ["test/fixtures/str-set-lit.qnt" "str_set_lit.v"]
   ["test/fixtures/str-param-lit.qnt" "str_param_lit.v"]
   ["test/fixtures/map-bool-key.qnt" "map_bool_key.v"]
   ["test/fixtures/map-bool-value.qnt" "map_bool_value.v"]
   ["test/fixtures/map-sum.qnt" "map_sum.v"]
   ["test/fixtures/rec-map.qnt" "rec_map.v"]
   ["test/fixtures/operators.qnt" "operators.v"]
   ["test/fixtures/record-arg-order.qnt" "record_arg_order.v"]
   ["test/fixtures/declared-set-arg.qnt" "declared_set_arg.v"]
   ["test/fixtures/declared-set-var.qnt" "declared_set_var.v"]
   ["test/fixtures/declared-set-draw.qnt" "declared_set_draw.v"]
   ["test/fixtures/with-record-literal.qnt" "with_record_literal.v"]
   ["test/fixtures/if-record-branches.qnt" "if_record_branches.v"]
   ["test/fixtures/duplicate-record.qnt" "duplicate_record.v"]
   ["test/fixtures/canonical-record.qnt" "canonical_record.v"]
   # one collision fixture per generated-name family. Each spec
   # declares a user identifier whose rendered form equals a name the emitter
   # generates; the fixture emits, compiles, and the escaped name is asserted
   # below.
   ["test/fixtures/collision-map-read.qnt" "collision_map_read.v"]
   ["test/fixtures/collision-map-domain.qnt" "collision_map_domain.v"]
   ["test/fixtures/collision-map-guard.qnt" "collision_map_guard.v"]
   ["test/fixtures/collision-map-set.qnt" "collision_map_set.v"]
   ["test/fixtures/collision-projection.qnt" "collision_projection.v"]
   ["test/fixtures/collision-type-constant.qnt" "collision_type_constant.v"]
   ["test/fixtures/collision-type-eqb.qnt" "collision_type_eqb.v"]
   ["test/fixtures/collision-sum-eqb.qnt" "collision_sum_eqb.v"]
   ["test/fixtures/collision-record-ctor.qnt" "collision_record_ctor.v"]
   ["test/fixtures/collision-ctor-name.qnt" "collision_ctor_name.v"]
   ["test/fixtures/collision-str-constructor.qnt" "collision_str_constructor.v"]
   ["test/fixtures/collision-strlit-type.qnt" "collision_strlit_type.v"]
   ["test/fixtures/collision-machine-name.qnt" "collision_machine_name.v"]
   ["test/fixtures/collision-next-constructor.qnt" "collision_next_constructor.v"]
   ["test/fixtures/collision-property-lemma.qnt" "collision_property_lemma.v"]
   ["test/fixtures/collision-anon-type.qnt" "collision_anon_type.v"]
   ["test/fixtures/collision-anon-siblings.qnt" "collision_anon_siblings.v"]
   # the closure class. An escape output can collide with another user
   # rendering or with a generated name, so the fixpoint runs to a fixed point
   # over the whole name space.
   ["test/fixtures/collision-escape-user.qnt" "collision_escape_user.v"]
   ["test/fixtures/collision-escape-generated.qnt" "collision_escape_generated.v"]
   ["test/fixtures/collision-escape-chain.qnt" "collision_escape_chain.v"]
   ["test/fixtures/collision-escape-ctor-user.qnt" "collision_escape_ctor_user.v"]
   ["test/fixtures/collision-escape-type.qnt" "collision_escape_type.v"]
   ["test/fixtures/collision-escape-var.qnt" "collision_escape_var.v"]
   # the cross-role collisions. The earlier role keeps the contested
   # spelling and the later role takes the suffix; the controls carry no
   # rendering equality and keep every spelling.
   ["test/fixtures/type-var.qnt" "type_var.v"]
   ["test/fixtures/type-var-control.qnt" "type_var_control.v"]
   ["test/fixtures/type-ctor.qnt" "type_ctor.v"]
   ["test/fixtures/type-ctor-control.qnt" "type_ctor_control.v"]
   ["test/fixtures/var-ctor.qnt" "var_ctor.v"]
   ["test/fixtures/var-ctor-control.qnt" "var_ctor_control.v"]
   # the reserved-name class. A user identifier that renders an
   # imported Gallina name takes the escape; each member carries a fixture and
   # the compile loop below compiles it.
   ["test/fixtures/gallina-z-var.qnt" "gallina_z_var.v"]
   ["test/fixtures/gallina-z-ctor.qnt" "gallina_z_ctor.v"]
   ["test/fixtures/gallina-list-var.qnt" "gallina_list_var.v"]
   ["test/fixtures/gallina-list-ctor.qnt" "gallina_list_ctor.v"]
   ["test/fixtures/gallina-nil-var.qnt" "gallina_nil_var.v"]
   ["test/fixtures/gallina-nil-ctor.qnt" "gallina_nil_ctor.v"]
   ["test/fixtures/gallina-in-var.qnt" "gallina_in_var.v"]
   ["test/fixtures/gallina-in-ctor.qnt" "gallina_in_ctor.v"]
   ["test/fixtures/gallina-true-ctor.qnt" "gallina_true_ctor.v"]
   ["test/fixtures/gallina-false-ctor.qnt" "gallina_false_ctor.v"]
   ["test/fixtures/gallina-false-var.qnt" "gallina_false_var.v"]
   ["test/fixtures/gallina-repeat-ctor.qnt" "gallina_repeat_ctor.v"]
   ["test/fixtures/gallina-vocabulary.qnt" "gallina_vocabulary.v"]])

(each [spec out] fixtures
  (def rc (emit spec))
  (check (string "emit_" (string/slice out 0 (- (length out) 2))) (zero? rc)))

# The strengthening clause family takes the --strengthen path.
(check "emit_collision_clause_def"
       (zero?
         (sh (string (sh-quote qocq) " emit --strengthen "
                     (sh-quote "test/fixtures/collision-clause-def-strength.qnt")
                     " --out " (sh-quote dir) " "
                     (sh-quote "test/fixtures/collision-clause-def.qnt")
                     " > " (sh-quote (string dir "/emit.log")) " 2>&1"))))

# two companion invariants whose reserved-word escape renders one
# clause spelling. The clause role is inside the closure, so both definitions
# take a suffix and the emitted file compiles.
(check "emit_collision_clause_pair"
       (zero?
         (sh (string (sh-quote qocq) " emit --strengthen "
                     (sh-quote "test/fixtures/collision-clause-pair-strength.qnt")
                     " --out " (sh-quote dir) " "
                     (sh-quote "test/fixtures/collision-clause-pair.qnt")
                     " > " (sh-quote (string dir "/emit.log")) " 2>&1"))))

# the escaped identifier is present and the generated name it would
# have collided with is untouched, one pair per generated-name family.
(defn/typed has {:args [:string :string] :ret :boolean} [file needle]
  "the emitted file carries the string"
  (not (nil? (string/find needle (content file)))))

(each [name file needle]
  [["map_read_escaped" "collision_map_read.v" "Definition read_map_Z_Z_q (k : Z) : Z :="]
   ["map_read_helper" "collision_map_read.v" "Definition read_map_Z_Z (m : Z -> Z) (k : Z) : Z :="]
   ["map_domain_escaped" "collision_map_domain.v" "Definition map_domain_Z_Z_q (k : Z) : Z :="]
   ["map_guard_escaped" "collision_map_guard.v" "Definition read_map_Z_Z_guard_q (k : Z) : Z :="]
   ["map_set_escaped" "collision_map_set.v" "Definition setMap_Z_Z_q (k : Z) : Z :="]
   ["projection_escaped" "collision_projection.v" "Definition f_R_q_x_q (k : Z) : Z :="]
   ["projection_kept" "collision_projection.v" "f_R_q_x : Z;"]
   ["type_constant_escaped" "collision_type_constant.v" "Definition T_R_q_q (k : Z) : Z :="]
   ["type_constant_kept" "collision_type_constant.v" "Record T_R_q : Type"]
   ["type_eqb_escaped" "collision_type_eqb.v" "Record T_R_q_eqb_q : Type"]
   ["type_eqb_kept" "collision_type_eqb.v" "Definition T_R_q_eqb (a b : T_R_q) : bool :="]
   ["sum_eqb_escaped" "collision_sum_eqb.v" "Definition T_R_q_eqb_q (k : Z) : Z :="]
   ["record_ctor_escaped" "collision_record_ctor.v" "Definition mk_R_q_q (k : Z) : Z :="]
   ["ctor_name_escaped" "collision_ctor_name.v" "| Next_tick_q"]
   ["ctor_name_kept" "collision_ctor_name.v" "| Next_tick : forall s, Next s (tick s)."]
   ["str_constructor_escaped" "collision_str_constructor.v" "Definition str_hi_q (k : Z) : Z :="]
   ["strlit_type_escaped" "collision_strlit_type.v" "Definition StrLit_q (k : Z) : Z :="]
   ["machine_name_escaped" "collision_machine_name.v" "Definition Reachable_init_q (k : Z) : Z :="]
   ["next_constructor_escaped" "collision_next_constructor.v" "Definition Next_tick_q (k : Z) : Z :="]
   ["property_lemma_escaped" "collision_property_lemma.v" "Definition cap_init_q (k : Z) : Z :="]
   ["property_var_escaped" "collision_property_lemma.v" "cap_holds_q : Z;"]
   ["property_lemma_kept" "collision_property_lemma.v" "Lemma cap_init : cap init_state."]
   ["anon_type_kept" "collision_anon_type.v" "Record T_Rec_vh : Type"]
   ["anon_type_derived" "collision_anon_type.v" "Record T_Rec_vh1 : Type"]
   ["anon_siblings_projection" "collision_anon_siblings.v" "f_Rec_a_b_c1 :"]
   ["clause_def_escaped" "collision_clause_def.v" "Definition st_cap_q (k : Z) : Z :="]
   ["clause_def_kept" "collision_clause_def.v" "Definition st_cap (s : State) : Prop :="]
   # the closure class. The escaped spelling is asserted one suffix
   # past the collision it met, and both cases stay green.
   ["escape_user_escaped" "collision_escape_user.v" "Definition f_Pair_x_q (k : Z) : Z :="]
   ["escape_user_closure" "collision_escape_user.v" "Definition f_Pair_x_q_q (k : Z) : Z :="]
   ["escape_generated_closure" "collision_escape_generated.v" "Definition T_X_q_q (k : Z) : Z :="]
   ["escape_generated_kept" "collision_escape_generated.v" "Record T_X_q : Type"]
   ["escape_chain_first" "collision_escape_chain.v" "Definition f_Pair_x_q (k : Z) : Z :="]
   ["escape_chain_second" "collision_escape_chain.v" "Definition f_Pair_x_q_q (k : Z) : Z :="]
   ["escape_chain_third" "collision_escape_chain.v" "Definition f_Pair_x_q_q_q (k : Z) : Z :="]
   ["escape_ctor_kept" "collision_escape_ctor_user.v" "| Next_tick_q"]
   ["escape_ctor_user_closure" "collision_escape_ctor_user.v" "Definition Next_tick_q_q (k : Z) : Z :="]
   ["escape_type_escaped" "collision_escape_type.v" "Record T_R_q_q : Type"]
   ["escape_type_closure" "collision_escape_type.v" "Record T_R_q_q_q : Type"]
   ["escape_var_escaped" "collision_escape_var.v" "cap_holds_q : Z;"]
   ["escape_var_closure" "collision_escape_var.v" "cap_holds_q_q : Z;"]]
  (check (string "collision_" name) (has file needle)))

# The invariant proves: no obligation artefact, so the lemma family is intact.
(check "collision_property_lemma_no_obligation"
       (nil? (os/stat (string dir "/collision_property_lemma.obligations.v"))))

# the clause role's rendering reaches the definition and the property's
# conjunct, one spelling per clause, and no bare duplicate survives. An
# unproved property is written to the obligations artefact, so the conjunct is
# asserted there (section 6.3, SP-28).
(def clause-pair (content "collision_clause_pair.v"))
(def clause-pair-obl (content "collision_clause_pair.obligations.v"))
(check "clause_pair_first_definition"
       (= 1 (length (filter |(not (nil? (string/find "Definition st_end_q_q " $)))
                            (string/split "\n" clause-pair)))))
(check "clause_pair_second_definition"
       (= 1 (length (filter |(not (nil? (string/find "Definition st_end_q_q_q " $)))
                            (string/split "\n" clause-pair)))))
(check "clause_pair_no_bare_definition"
       (nil? (string/find "Definition st_end_q (s" clause-pair)))
(check "clause_pair_property_conjunct"
       (and (not (nil? (string/find "st_end_q_q s)" clause-pair-obl)))
            (not (nil? (string/find "st_end_q_q_q s)" clause-pair-obl)))))
# The strengthened property carries the standard per-strengthening obligation
# (section 6.3, SP-28), as the committed strengthened tree does.
(check "clause_pair_obligation_is_the_property"
       (not (nil? (string/find "cap_obligation"
                               (content "collision_clause_pair.pin")))))

# the clause role collides with a state variable and with a
# constructor. Both earlier roles keep the contested spelling, so the clause
# takes the suffix.
(check "emit_clause_var"
       (zero?
         (sh (string (sh-quote qocq) " emit --strengthen "
                     (sh-quote "test/fixtures/clause-var-strength.qnt")
                     " --out " (sh-quote dir) " "
                     (sh-quote "test/fixtures/clause-var.qnt")
                     " > " (sh-quote (string dir "/emit.log")) " 2>&1"))))
(check "emit_clause_var_control"
       (zero?
         (sh (string (sh-quote qocq) " emit --strengthen "
                     (sh-quote "test/fixtures/clause-var-control-strength.qnt")
                     " --out " (sh-quote dir) " "
                     (sh-quote "test/fixtures/clause-var-control.qnt")
                     " > " (sh-quote (string dir "/emit.log")) " 2>&1"))))
(check "emit_clause_ctor"
       (zero?
         (sh (string (sh-quote qocq) " emit --strengthen "
                     (sh-quote "test/fixtures/clause-ctor-strength.qnt")
                     " --out " (sh-quote dir) " "
                     (sh-quote "test/fixtures/clause-ctor.qnt")
                     " > " (sh-quote (string dir "/emit.log")) " 2>&1"))))
(check "emit_clause_ctor_control"
       (zero?
         (sh (string (sh-quote qocq) " emit --strengthen "
                     (sh-quote "test/fixtures/clause-ctor-control-strength.qnt")
                     " --out " (sh-quote dir) " "
                     (sh-quote "test/fixtures/clause-ctor-control.qnt")
                     " > " (sh-quote (string dir "/emit.log")) " 2>&1"))))

# every closure fixture proves, so none writes an obligations artefact.
(each s
  ["collision_escape_user" "collision_escape_generated" "collision_escape_chain"
   "collision_escape_ctor_user" "collision_escape_type" "collision_escape_var"]
  (check (string "no_obligation_" s)
         (nil? (os/stat (string dir "/" s ".obligations.v")))))
(check "escape_generated_bare_absent"
       (nil? (string/find "Definition T_X (k : Z)" (content "collision_escape_generated.v"))))

# the earlier role keeps the contested spelling, the later role takes
# one suffix, and the control renderings are unchanged.
(check "cross_type_var_type_kept" (has "type_var.v" "Record T_X : Type"))
(check "cross_type_var_var_escaped" (has "type_var.v" "T_X_q : Z"))
(check "cross_type_var_control_var" (has "type_var_control.v" "T_X_q : Z"))
(check "cross_type_ctor_type_kept" (has "type_ctor.v" "Record T_X : Type"))
(check "cross_type_ctor_ctor_escaped" (has "type_ctor.v" "| T_X_q."))
(check "cross_type_ctor_control_ctor" (has "type_ctor_control.v" "| T_X_q."))
(check "cross_var_ctor_ctor_kept" (has "var_ctor.v" "| end_q."))
(check "cross_var_ctor_var_escaped" (has "var_ctor.v" "end_q_q : Z"))
(check "cross_var_ctor_control_var" (has "var_ctor_control.v" "end_x : Z"))
(check "cross_clause_var_var_kept" (has "clause_var.v" "st_end_q : Z"))
(check "cross_clause_var_clause_escaped"
       (has "clause_var.v" "Definition st_end_q_q (s : State) : Prop :="))
(check "cross_clause_var_control_var" (has "clause_var_control.v" "st_end : Z"))
(check "cross_clause_var_control_clause"
       (has "clause_var_control.v" "Definition st_end_q (s : State) : Prop :="))
(check "cross_clause_ctor_ctor_kept" (has "clause_ctor.v" "| st_end_q."))
(check "cross_clause_ctor_clause_escaped"
       (has "clause_ctor.v" "Definition st_end_q_q (s : State) : Prop :="))
(check "cross_clause_ctor_control_ctor" (has "clause_ctor_control.v" "| st_end."))
(check "cross_clause_ctor_control_clause"
       (has "clause_ctor_control.v" "Definition st_end_q (s : State) : Prop :="))

# the imported Gallina names stay resolvable and the user identifier
# takes the escape, one rendering per member of the derived set.
(each [name file needle]
  [["reserved_z_var" "gallina_z_var.v" "Z_q : Z;"]
   ["reserved_z_ctor" "gallina_z_ctor.v" "| Z_q"]
   ["reserved_list_var" "gallina_list_var.v" "list_q : Z;"]
   ["reserved_list_ctor" "gallina_list_ctor.v" "| list_q"]
   ["reserved_list_use" "gallina_list_ctor.v" "s_q : (list T_K)"]
   ["reserved_nil_var" "gallina_nil_var.v" "nil_q : Z;"]
   ["reserved_nil_ctor" "gallina_nil_ctor.v" "| nil_q"]
   ["reserved_nil_use" "gallina_nil_ctor.v" "(mkState (A :: nil))"]
   ["reserved_in_var" "gallina_in_var.v" "In_q : Z;"]
   ["reserved_in_ctor" "gallina_in_ctor.v" "| In_q"]
   ["reserved_true_ctor" "gallina_true_ctor.v" "| True_q"]
   ["reserved_true_use" "gallina_true_ctor.v"
    "Definition witness (s : State) : Prop :="]
   ["reserved_false_ctor" "gallina_false_ctor.v" "| False_q"]
   ["reserved_false_var" "gallina_false_var.v" "False_q : Z;"]
   ["reserved_repeat_ctor" "gallina_repeat_ctor.v" "| repeat_q"]
   ["reserved_vocabulary_prop" "gallina_vocabulary.v" "| Prop_q"]
   ["reserved_vocabulary_in_range" "gallina_vocabulary.v" "| quint_in_range_q"]
   ["reserved_vocabulary_n" "gallina_vocabulary.v" "| N_q"]]
  (check (string "reserved_" name) (has file needle)))

# a refutable property keeps its kernel-checked refutation when a user
# identifier renders False, so no obligation artefact is written.
(each s ["gallina_false_var" "gallina_false_ctor"]
  (check (string "reserved_refutation_" s)
         (and (has (string s ".v") " -> False.")
              (has (string s ".v") "_refuted :")))
  (check (string "reserved_refutation_no_obligation_" s)
         (nil? (os/stat (string dir "/" s ".obligations.v")))))

(def map-record (content "map_record.v"))
(check "record_literal" (not (nil? (string/find "f_Outer_inner :=" map-record))))
(check "record_projection" (not (nil? (string/find "f_Pair_a" map-record))))
(check "map_helper" (not (nil? (string/find "Definition setMap_Z_Z" map-record))))
(check "map_read" (not (nil? (string/find "Definition readAt (m : (Z -> Z)) (k : Z)" map-record))))
# the read carries the domain guard and every read goes through it.
(check "map_guard" (not (nil? (string/find "Definition map_domain_Z_Z" map-record))))
(check "map_guard_lemma" (not (nil? (string/find "Lemma read_map_Z_Z_guard" map-record))))
(check "map_read_guarded" (not (nil? (string/find "(read_map_Z_Z m k)" map-record))))

# a map reached through a declared record type emits its read helper,
# its domain guard and its setMap helper, and the file compiles (the loop below).
(def rec-map (content "rec_map.v"))
(check "declared_type_map_helper"
       (not (nil? (string/find "Definition read_map_Z_Z" rec-map))))
(check "declared_type_map_guard"
       (not (nil? (string/find "Definition map_domain_Z_Z" rec-map))))
(check "declared_type_map_read"
       (not (nil? (string/find "(read_map_Z_Z (f_R_q_m r) 0)" rec-map))))

# the construction positions take the expected type. A call argument
# carries the callee's parameter type, a `with` operand and the branches of an
# `if` carry the update's type, and an empty set literal and a draw take the
# declared set element type.
(check "call_argument_record_field_set"
       (not (nil? (string/find
                    "(geta {| f_R_q_b := (f_R_q_b (r s)); f_R_q_a := (f_R_q_a (r s)); |})"
                    (content "record_arg_order.obligations.v")))))
(check "call_argument_shared_body"
       (not (nil? (string/find
                    "(geta {| f_R_q_a := (f_R_q_a (r s)); f_R_q_b := (f_R_q_b (r s)); |})"
                    (content "duplicate_record.obligations.v")))))
(check "with_operand_record_literal"
       (not (nil? (string/find "f_R_q_a := (f_R_q_a {| f_R_q_a :="
                               (content "with_record_literal.v")))))
(check "if_branch_record_literals"
       (not (nil? (string/find "(if (Z.ltb 1 2) then {| f_R_q_a := 1"
                               (content "if_record_branches.v")))))
(check "declared_set_state_var"
       (not (nil? (string/find "(mkState (nil : list bool))"
                               (content "declared_set_var.v")))))
(check "declared_set_call_argument"
       (not (nil? (string/find "(f (nil : list bool))"
                               (content "declared_set_arg.v")))))
(check "declared_set_draw_element"
       (not (nil? (string/find "Definition init_state (x : bool)"
                               (content "declared_set_draw.v")))))

# one structural record body emits one Record, and a declaration that
# shares it resolves to that name.
(def canonical (content "canonical_record.v"))
(check "canonical_record_one_declaration"
       (and (= 1 (length (filter |(not (nil? (string/find "Record T_R_q" $)))
                                (string/split "\n" canonical))))
            (nil? (string/find "T_S_q" canonical))))
(check "canonical_record_state_field"
       (not (nil? (string/find "s_q : T_R_q" canonical))))

# a stutter-only step writes a closed Next declaration.
(def stutter-only (content "stutter_only.v"))
(check "stutter_only_closed_next"
       (not (nil? (string/find "Inductive Next : State -> State -> Prop := ." stutter-only))))

# an empty set literal takes the declared element type.
(check "empty_set_typed_nil"
       (not (nil? (string/find "(nil : list bool)" (content "empty_set.v")))))

# a repeated step disjunct emits one Definition and one constructor.
(def dup-step (content "dup_step.v"))
(check "dup_step_one_definition"
       (= 1 (length (filter |(string/find "Definition bump" $)
                            (string/split "\n" dup-step)))))
(check "dup_step_one_constructor"
       (= 1 (length (filter |(string/find "| Next_bump" $)
                            (string/split "\n" dup-step)))))

# a record update rebuilds through the record constructor.
(check "record_update"
       (not (nil? (string/find "f_Point_x := ((f_Point_x (p s)) + 1)"
                              (content "rec_update.v")))))

# the init action in the step disjunction takes the pinned shape.
(def init-in-step (content "init_in_step.v"))
(check "init_in_step_constructor"
       (not (nil? (string/find "| Next_init : forall s, Next s init_state" init-in-step))))
(check "init_in_step_no_definition"
       (nil? (string/find "Definition init " init-in-step)))

# string constants key by literal value.
(def str-const (content "str_const.v"))
(check "str_const_literal_key"
       (and (not (nil? (string/find "Definition Annotated : StrLit := str_a." str-const)))
            (not (nil? (string/find "Definition Alias : StrLit := str_a." str-const)))))
(check "str_const_guard_true"
       (not (nil? (string/find "(Annotated = str_a)" str-const))))

(def keywords (content "keywords.v"))
(check "keyword_escape" (not (nil? (string/find "end_q : Z" keywords))))
(check "state_parameter_escape" (not (nil? (string/find "(s_q s)" keywords))))

(def bool-membership (content "bool_membership.v"))
(check "membership_bool" (not (nil? (string/find "quint_mem_b" bool-membership))))

(def drawn (content "drawn_init.v"))
(check "drawn_init_quantifier"
       (not (nil? (string/find "countNonNegative_init : forall (m : Z)" drawn))))
(check "drawn_reachable_quantifier"
       (not (nil? (string/find "Reachable_init : forall (m : Z)" drawn))))

(def pin-lines
  (filter |(not (empty? $))
          (string/split "\n" (string/trim (content "pin_order.pin")))))
(check "pin_order_proved_first"
       (and (= (length pin-lines) 2)
            (not (nil? (string/find "taut_holds" (get pin-lines 0))))
            (not (nil? (string/find "neverOne_obligation" (get pin-lines 1))))))

# The corpus's three guard-carrying emit rows compile (AC-1).
(each [rel out]
  [["real/janet-stats/specs/iterative-solver.qnt" "iterative_solver.v"]
   ["real/janet-num/specs/impl-resolution.qnt" "impl_resolution.v"]
   ["real/mark-task/specs/default_values.qnt" "default_values.v"]]
  (def rc (emit (string corpus "/" rel)))
  (check (string "corpus_emit_" out) (zero? rc)))

(def semantics-rc (sh (string (sh-quote rocq) " compile -Q lib \"\" lib/quint_semantics.v")))
(check "semantics_module" (zero? semantics-rc))

(var obligations 0)
(each f (sorted (os/dir dir))
  (cond
    (string/has-suffix? ".obligations.v" f)
    (do
      (++ obligations)
      (def copy-name (string "Obligations" obligations ".v"))
      (spit (string dir "/" copy-name) (content f))
      (check (string "compile_obligations_" (string obligations))
             (zero? (compile copy-name))))
    (string/has-suffix? ".v" f)
    (check (string "compile_" f) (zero? (compile f)))))

(each f (os/dir dir)
  (def p (string dir "/" f))
  (os/rm p))
(os/rmdir dir)

(if (empty? failures)
  (do (print "END-MARKER-EMITTED-CELLS pass"))
  (do (each f failures (print (string "EMITTED-FAIL " f)))
      (print "END-MARKER-EMITTED-CELLS fail")
      (os/exit 1)))
