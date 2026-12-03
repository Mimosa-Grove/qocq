// map-sum.qnt - maps over a declared nullary sum type (section 5.2 case 5,
// key and value case 3). Emitted as total functions with the enumeration
// guard.
// Licence: AGPL-3.0-or-later.
module MapSum {
  type Mode = | On | Off

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def byMode(m: Mode -> int): int = m.get(On)
  pure def toMode(m: int -> Mode): Mode = m.get(0)
}
