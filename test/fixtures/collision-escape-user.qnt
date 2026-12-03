// collision-escape-user.qnt - an escaped definition whose escaped spelling is
// another user definition. Licence: AGPL-3.0-or-later.
module CollisionEscapeUser {
  type Pair = { x: int }

  pure def f_Pair_x(k: int): int = 1
  pure def f_Pair_x_q(k: int): int = 2

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
