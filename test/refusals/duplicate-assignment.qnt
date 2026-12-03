// Refusal fixture: a non-init action body that writes two updates of one
// variable.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 admits a non-init action body that is a
// conjunction of assignments, state guards and nondet bindings, one
// assignment per variable, and refuses a body that writes two updates of one
// variable, with R-CONSTRUCT; this module is the subject section 9.3 names
// for that refusal. Quint refuses the shape at typecheck (QNT202, multiple
// updates of one variable) while the parse tree carries both updates, so the
// shape is parse-carried (the parameterised-properties precedent, QNT200).
// The action assigns x twice and y once, so R-CONSTRUCT is the only entry
// code that applies.

module duplicateAssignment {
  var x: int
  var y: int

  action init = all { x' = 0, y' = 0 }

  action inc = all { x' = x + 1, y' = y, x' = x + 2 }

  action step = any { inc }
}
