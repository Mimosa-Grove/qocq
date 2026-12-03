// map-record-key.qnt - a map keyed by a record . Section 5.2 case 5
// admits a key that is case 1 to 3; a record key states no enumerable domain.
// Refused with R-CONSTRUCT.
// Licence: AGPL-3.0-or-later.
module MapRecordKey {
  type Pair = { a: int, b: bool }

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: Pair -> int): int = 0
}
