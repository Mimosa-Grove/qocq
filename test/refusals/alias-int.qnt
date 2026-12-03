// alias-int.qnt - a type alias that resolves to an integer. No section 5.1
// type row admits it, so R-CONSTRUCT refuses it (D-19).
// Licence: AGPL-3.0-or-later.
module AliasInt {
  type Count = int

  var n: Count

  action init = all { n' = 0 }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
