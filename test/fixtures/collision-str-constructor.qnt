// collision-str-constructor.qnt - a user definition whose rendered name equals
// a generated string literal constructor. Licence: AGPL-3.0-or-later.
module CollisionStrConstructor {
  pure def str_hi(k: int): int = 1

  var s: str
  var n: int

  action init = all { s' = "hi", n' = 0 }
  action tick = all { s' = "hi", n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
