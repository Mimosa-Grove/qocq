// collision-sum-eqb.qnt - a user definition whose rendered name equals a
// generated sum equality function. Licence: AGPL-3.0-or-later.
module CollisionSumEqb {
  type R = | On | Off

  pure def T_R_q_eqb(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
