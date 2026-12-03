// clause-var.qnt - a strengthening-clause rendering and a state-variable
// rendering that collide on one spelling. Licence: AGPL-3.0-or-later.
module ClauseVar {
  var n: int
  var st_end_q: int

  action init = all { n' = 0, st_end_q' = 0 }
  action tick = all { n' = n + 1, st_end_q' = st_end_q + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
