// map-str-value-open.qnt - a map whose value type is str and whose module
// carries no string literal . The str position is outside the
// closed-literal rule, and rank 13 outranks the map row. Refused with
// R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module MapStrValueOpen {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: int -> str): int = 0
}
