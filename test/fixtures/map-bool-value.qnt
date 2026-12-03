// map-bool-value.qnt - a map whose value type is bool (section 5.2 case 5,
// value case 2). Emitted as a total function over the integer domain.
// Licence: AGPL-3.0-or-later.
module MapBoolValue {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def g(m: int -> bool): bool = m.get(0)
}
