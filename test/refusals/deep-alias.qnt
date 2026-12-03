// deep-alias.qnt - a 17-deep alias chain ending in a record, used as a declared
// Set element. Refused with R-TYPE-SET-ELEM: the element type resolves to a
// record whatever the chain length, so the rank-12 code applies at every depth.
// Licence: AGPL-3.0-or-later.
// min_quint: 0.34.0

module DeepAlias {
  type A17 = { x: int }
  type A16 = A17
  type A15 = A16
  type A14 = A15
  type A13 = A14
  type A12 = A13
  type A11 = A12
  type A10 = A11
  type A9 = A10
  type A8 = A9
  type A7 = A8
  type A6 = A7
  type A5 = A6
  type A4 = A5
  type A3 = A4
  type A2 = A3
  type A1 = A2
  type A0 = A1

  var s: Set[A0]
  var n: int

  action init = all { s' = Set(), n' = 0 }
  action bump = all { s' = s, n' = n + 1 }
  action step = any { bump }
  invariant ok = n >= 0
}
