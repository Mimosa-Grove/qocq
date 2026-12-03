// type-var.qnt - a type constant rendering and a state-variable rendering that
// collide on one spelling. Licence: AGPL-3.0-or-later.
module TypeVar {
  type X = { a: int }

  var n: int
  var T_X: int

  action init = all { n' = 0, T_X' = 0 }
  action tick = all { n' = n + 1, T_X' = T_X + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
