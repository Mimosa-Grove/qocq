// var-ctor-control.qnt - the control beside the constructor/variable
// collision: the constructor renders end_q and the variable renders end_x.
// Licence: AGPL-3.0-or-later.
module VarCtorControl {
  type K = | end

  var n: int
  var end_x: int

  action init = all { n' = 0, end_x' = 0 }
  action tick = all { n' = n + 1, end_x' = end_x + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
