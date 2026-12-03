// clause-ctor-control.qnt - the control beside the clause/constructor
// collision: the constructor renders st_end and the clause renders st_end_q.
// Licence: AGPL-3.0-or-later.
module ClauseCtorControl {
  type K = | st_end

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
