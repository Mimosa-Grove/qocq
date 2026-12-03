// collision-escape-var.qnt - a state variable whose escaped spelling is another
// state variable. Licence: AGPL-3.0-or-later.
module CollisionEscapeVar {
  pure def cap_init(k: int): int = 1

  var cap_holds: int
  var cap_holds_q: int
  var q: int
  var n: int

  action init = all { cap_holds' = 0, cap_holds_q' = 0, q' = 0, n' = 0 }
  action tick = all {
    cap_holds' = cap_holds,
    cap_holds_q' = cap_holds_q,
    q' = q + 1,
    n' = n + 1
  }
  action step = any { tick }

  invariant cap = q >= 0
  invariant nNonNegative = n >= 0
}
