// type-ctor-control.qnt - the control beside the type/constructor collision:
// the type renders T_X and the constructor renders T_X_q.
// Licence: AGPL-3.0-or-later.
module TypeCtorControl {
  type X = { a: int }
  type K = | T_X_q

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
