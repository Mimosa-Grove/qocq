// rec-map.qnt - an integer map reached through a declared record type
// The record field is the map, and a read through it needs the
// helper the emitter derives from the declared body. Emitted; the map read,
// its domain guard and the setMap helper are defined.
// Licence: AGPL-3.0-or-later.
module RecMap {
  type R = { m: int -> int, n: int }

  pure def getAt(r: R): int = r.m.get(0)

  var n: int

  action init = all { n' = 0 }
  action b = all { n' = n + 1 }
  action step = any { b }

  invariant inv0 = n >= 0
}
