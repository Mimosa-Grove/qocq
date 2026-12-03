// Refusal fixture: a const declaration.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 refuses const with R-CONST (rank 5); the
// machine is otherwise admitted, so the code is the only entry refusal. It is
// the subject section 9.3 names for R-CONST.

module constFixture {
  const N: int

  var x: int

  action init = x' = N
  action step = any { inc }
  action inc = all { x' = x + 1 }

  invariant nonNegative = x >= 0
}
