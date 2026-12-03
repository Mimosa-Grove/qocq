// collision-escape-chain.qnt - three user definitions whose escaped spellings
// chain, so each takes one more suffix. Licence: AGPL-3.0-or-later.
module CollisionEscapeChain {
  type Pair = { x: int }

  pure def f_Pair_x(k: int): int = 1
  pure def f_Pair_x_q(k: int): int = 2
  pure def f_Pair_x_q_q(k: int): int = 3

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
