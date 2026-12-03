// untyped-arith.qnt - an untyped nullary constant whose body is not a
// literal. Its value has no Gallina definition the constant table can carry,
// so R-CONSTRUCT refuses the entry: a constant is never silently dropped.
// Licence: AGPL-3.0-or-later.
module UntypedArith {
  var n: int

  pure val N = 1 + 2

  action init = all { n' = 0 }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant invN = n >= N
}
