// plain-def.qnt - a plain `def` declaration. The contract 5.1 plain-def row is
// a disposition row and refuses it with R-CONSTRUCT (rank 14).
// Licence: AGPL-3.0-or-later.
module PlainDef {
  var n: int

  def helper = n + 1

  action init = all { n' = 0 }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
