// collision-escape-generated.qnt - an escaped definition whose escaped spelling
// is a generated type constant. Licence: AGPL-3.0-or-later.
module CollisionEscapeGenerated {
  type X = { v: int }
  type X_q = { w: bool }

  pure def T_X(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
