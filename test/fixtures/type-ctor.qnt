// type-ctor.qnt - a type constant rendering and a constructor rendering that
// collide on one spelling. Licence: AGPL-3.0-or-later.
module TypeCtor {
  type X = { a: int }
  type K = | T_X

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
