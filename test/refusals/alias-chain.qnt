// alias-chain.qnt - a type alias whose body names another declared type. The
// section 5.1 rows admit a sum, a record and `str` written out; an alias name
// matches none of them, so R-CONSTRUCT refuses it (D-19).
// Licence: AGPL-3.0-or-later.
module AliasChain {
  type Inner = { x: int }
  type Outer = Inner

  var p: Outer

  action init = all { p' = { x: 0 } }
  action a = all { p' = { x: p.x + 1 } }
  action step = any { a }

  invariant inv0 = p.x >= 0
}
