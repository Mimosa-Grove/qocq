// set-eq-guard.qnt - equality between set values in a guard. Refused with
// R-EXPR-COLLECTION (section 5.3, rank 9; D-10 states sets have no order).
// Licence: AGPL-3.0-or-later.
module SetEqGuard {
  var n: int
  var s: Set[bool]

  action init = all { n' = 0, s' = Set(true) }
  action a = all { Set(true) == s, n' = n + 1, s' = s }
  action step = any { a }

  invariant inv0 = n >= 0
}
