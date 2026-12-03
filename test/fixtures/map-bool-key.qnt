// map-bool-key.qnt - a map keyed by bool (section 5.2 case 5, key case 2).
// Emitted as a total function with the two-value domain guard.
// Licence: AGPL-3.0-or-later.
module MapBoolKey {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def g(m: bool -> int): int = m.get(true)
}
