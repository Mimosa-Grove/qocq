// bool-membership.qnt - membership in a bool context (requirements 5.3).
// Licence: AGPL-3.0-or-later.
module BoolMembership {
  type Phase = Running | Done

  var phase: Phase
  var flag: bool

  action init = all { phase' = Running, flag' = true }
  action tick = all {
    phase' = Done,
    flag' = Set(Running, Done).contains(phase)
  }
  action step = any { tick }

  // A trivially true invariant is the shape-A subject beside the bool-context
  // membership one.
  invariant flagHolds = flag == flag
  invariant flagAgrees = flag == Set(Running, Done).contains(phase)
}
