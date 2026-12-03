// map-const.qnt - a constant whose type is a map. The subset admits a map
// type, and no admitted expression denotes a map value, so the constant body
// is refused with R-CONSTRUCT. The emitter's constant source therefore carries
// no admitted map.
// Licence: AGPL-3.0-or-later.
module MapConst {
  pure val C: int -> int = Map()

  var n: int

  action init = n' = 0
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
