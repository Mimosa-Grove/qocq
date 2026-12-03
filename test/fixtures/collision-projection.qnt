// collision-projection.qnt - a user definition whose rendered name equals a
// generated record projection. Licence: AGPL-3.0-or-later.
module CollisionProjection {
  type R = { x: int, y: int }

  pure def f_R_q_x(k: int): int = 1

  var r: R
  var n: int

  action init = all { r' = { x: 0, y: 0 }, n' = 0 }
  action tick = all { r' = { x: r.x + 1, y: r.y }, n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
