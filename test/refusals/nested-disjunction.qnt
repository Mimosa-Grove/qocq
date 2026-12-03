// Refusal fixture: a nested disjunctive group in a non-init action body.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 admits a non-init action body that is a
// conjunction of assignments, state guards and nondet bindings, and refuses
// a boolean disjunct inside the body's all { } block, with R-CONSTRUCT; this
// module is the section 12 rule 7 subject for that refusal (section 9.3).
// The shape is the corpus's consumeBlock (ecdf-ks), minimised: a conjunction
// whose member is a nested any { } group whose branches assign every
// variable, so R-CONSTRUCT is the only entry code that applies.

module nestedDisjunction {
  var x: int

  action init = all { x' = 0 }

  action move = all {
    x < 3,
    any {
      all { x == 0, x' = 2 },
      all { x > 0, x' = 1 },
    },
  }

  action step = any { move }
}
