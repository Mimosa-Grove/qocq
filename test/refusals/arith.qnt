// Refusal fixture: an arithmetic operator.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.3 refuses /, % and ^ with R-EXPR-ARITH (rank
// 11); the machine is otherwise admitted. It is the subject section 9.3 names
// for that code.

module arithFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = x / 2 }

  invariant nonNegative = x >= 0
}
