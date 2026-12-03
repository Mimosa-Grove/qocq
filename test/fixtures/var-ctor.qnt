// var-ctor.qnt - a constructor rendering and a state-variable rendering that
// collide through the reserved-word escape. Licence: AGPL-3.0-or-later.
module VarCtor {
  type K = | end

  var n: int
  var end_q: int

  action init = all { n' = 0, end_q' = 0 }
  action tick = all { n' = n + 1, end_q' = end_q + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
