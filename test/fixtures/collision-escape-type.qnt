// collision-escape-type.qnt - two declared types whose rendered stems collide
// because the first takes the reserved-word suffix. Licence: AGPL-3.0-or-later.
module CollisionEscapeType {
  type R = { x: int }
  type R_q = { w: bool }

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
