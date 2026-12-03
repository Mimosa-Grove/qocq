// map-set-key.qnt - a map keyed by a set . Section 5.2 case 5 admits
// a key that is case 1 to 3, and a set key states no enumerable domain. Refused
// with R-CONSTRUCT.
// Licence: AGPL-3.0-or-later.
module MapSetKey {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: Set[bool] -> int): int = 0
}
