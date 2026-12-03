// Refusal fixture: an integer range value outside a draw.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.3 admits .to only as a nondet draw's or a
// quantifier's source; an action body carrying one is refused with
// R-EXPR-RANGE (rank 10). It is the subject section 9.3 names for that code.

module rangeFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = 1.to(3) }

  invariant nonNegative = x >= 0
}
