// collision-type-constant.qnt - a user definition whose rendered name equals a
// generated type constant. Licence: AGPL-3.0-or-later.
module CollisionTypeConstant {
  type R = { v: int }

  pure def T_R_q(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
