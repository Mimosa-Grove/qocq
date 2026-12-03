// clause-var-control.qnt - the control beside the clause/variable collision:
// the variable renders st_end and the clause renders st_end_q.
// Licence: AGPL-3.0-or-later.
module ClauseVarControl {
  var n: int
  var st_end: int

  action init = all { n' = 0, st_end' = 0 }
  action tick = all { n' = n + 1, st_end' = st_end + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
