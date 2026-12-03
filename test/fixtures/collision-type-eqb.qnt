// collision-type-eqb.qnt - a declared type whose rendered name equals a
// generated sum equality function. Licence: AGPL-3.0-or-later.
module CollisionTypeEqb {
  type R = | A | B
  type R_q_eqb = { v: int }

  pure def use(r: R_q_eqb): int = r.v

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
