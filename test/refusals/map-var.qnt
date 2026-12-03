// map-var.qnt - a state variable whose type is a map. The subset admits a map
// type, and no admitted expression denotes a map value, so the init write is
// refused with R-CONSTRUCT. The emitter's variable source therefore carries no
// admitted map.
// Licence: AGPL-3.0-or-later.
module MapVar {
  var m: int -> int
  var n: int

  action init = all { m' = Map(), n' = 0 }
  action a = all { m' = m, n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
