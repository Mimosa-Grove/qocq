// map-nested.qnt - a map whose value is itself a map . Section 5.2
// case 5 admits a value that is case 1 to 3, and a map is case 5, not case 1
// to 3. Refused with R-CONSTRUCT.
// Licence: AGPL-3.0-or-later.
module MapNested {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: int -> int -> int): int = 0
}
