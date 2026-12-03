// Refusal fixture: an assume declaration.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 refuses assume with R-ASSUME (rank 6); the
// machine is otherwise admitted. It is the subject section 9.3 names for
// R-ASSUME.

module assumeFixture {
  var x: int

  assume NonNegative = x >= 0

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = x + 1 }

  invariant nonNegative = x >= 0
}
