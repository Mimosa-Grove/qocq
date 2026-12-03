// map-str-value.qnt - a map whose value type is str . Section 5.2
// case 5 admits a map whose key and value are cases 1 to 3; a str value is
// case 7, and the module carries a closed literal set, so the map row is the
// refusal that reports. Refused with R-CONSTRUCT.
// Licence: AGPL-3.0-or-later.
module MapStrValue {
  pure val Tag: str = "a"

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: int -> str): int = 0
}
