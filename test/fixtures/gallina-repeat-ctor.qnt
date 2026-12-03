// gallina-repeat-ctor.qnt - a sum constructor whose rendering is the imported
// repeat name the proof scripts use as a tactic (section 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaRepeatCtor {
  type K = | repeat | A
  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant witness = true
}
