// collision-strlit-type.qnt - a user definition whose rendered name equals the
// fixed string literal type. Licence: AGPL-3.0-or-later.
module CollisionStrLitType {
  pure def StrLit(k: int): int = 1

  var s: str
  var n: int

  action init = all { s' = "hi", n' = 0 }
  action tick = all { s' = "hi", n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
