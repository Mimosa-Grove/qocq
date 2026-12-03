// Refusal fixture: an init action whose body reads a state variable.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 admits an init action body that is a
// conjunction of assignments, state guards and nondet bindings, each assigns
// every variable with one assignment per variable, and refuses a body that
// reads a state variable, with R-CONSTRUCT; this module is the subject
// section 9.3 names for that refusal. Quint accepts the shape at typecheck
// (rc 0 under both pinned 0.34.0 binaries), so the shape typechecks and the
// refusal is the classification's. The init body reads x, and the step
// action ranges over inc, which assigns every variable, so R-CONSTRUCT is
// the only entry code that applies.

module initRead {
  var x: int
  var y: int

  action init = all { x' = 0, y' = x }

  action inc = all { x' = x + 1, y' = y }

  action step = any { inc }
}
