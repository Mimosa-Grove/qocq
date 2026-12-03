// Refusal fixture: a non-init action body that does not assign every variable.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 admits a non-init action body that is a
// conjunction of assignments, state guards and nondet bindings, each assigns
// every variable, and refuses a body that leaves a variable unassigned, with
// R-CONSTRUCT; this module is the section 12 rule 7 subject for that refusal
// (section 9.3). The action assigns x and leaves y unassigned, so R-CONSTRUCT
// is the only entry code that applies.

module partialAssignment {
  var x: int
  var y: int

  action init = all { x' = 0, y' = 0 }

  action inc = all { x' = x + 1 }

  action step = any { inc }
}
