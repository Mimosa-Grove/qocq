// collision-ctor-name.qnt - a sum constructor whose rendered name equals a
// generated Next constructor. Licence: AGPL-3.0-or-later.
module CollisionCtorName {
  type S = | Next_tick | idle

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
