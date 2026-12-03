// Refusal fixture: an init body carrying a non-membership boolean conjunct.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 defines state guards, for an init action, as
// the membership conditions its nondet bindings carry; a boolean conjunct that
// is not an assignment, not a nondet binding and not a membership condition
// matches no row, and R-CONSTRUCT refuses the entry. This module is the
// section 12 rule 7 subject for that refusal (section 9.3). The conjunct reads
// no state variable and assigns nothing, so R-CONSTRUCT is the only entry code
// that applies.

module nonMembershipGuard {
  var x: int

  action init = all {
    x' = 0,
    1 == 2
  }

  action tick = all { x' = x + 1 }
  action step = any { tick }
}
