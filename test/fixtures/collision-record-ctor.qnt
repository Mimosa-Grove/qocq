// collision-record-ctor.qnt - a user definition whose rendered name equals a
// generated record constructor. Licence: AGPL-3.0-or-later.
module CollisionRecordCtor {
  type R = { v: int }

  pure def mk_R_q(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
