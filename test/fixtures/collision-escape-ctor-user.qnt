// collision-escape-ctor-user.qnt - a definition whose spelling is the escaped
// rendering of a sum constructor. Licence: AGPL-3.0-or-later.
module CollisionEscapeCtorUser {
  type S = | Next_tick | idle

  pure def Next_tick_q(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
