// type-var-control.qnt - the control beside the type/variable collision: the
// type renders T_X and the variable renders T_X_q, so no two roles collide.
// Licence: AGPL-3.0-or-later.
module TypeVarControl {
  type X = { a: int }

  var n: int
  var T_X_q: int

  action init = all { n' = 0, T_X_q' = 0 }
  action tick = all { n' = n + 1, T_X_q' = T_X_q + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
