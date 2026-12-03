// dup-step.qnt - a step action that disjoins one action twice. The disjunction
// is a set of actions, so the action emits one Definition and one Next
// constructor. Licence: AGPL-3.0-or-later.
module DupStep {
  var n: int

  action init = all { n' = 0 }
  action bump = all { n' = n + 1 }
  action step = any { bump, bump }

  invariant inv0 = n >= 0
}
