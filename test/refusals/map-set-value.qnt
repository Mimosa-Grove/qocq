// map-set-value.qnt - a map whose value type is a set . Section 5.2
// case 5 admits a value that is case 1 to 3, and a set is case 4. Refused
// with R-CONSTRUCT.
// Licence: AGPL-3.0-or-later.
module MapSetValue {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: int -> Set[bool]): int = 0
}
