// init-in-step.qnt - a step action that disjoins the init action. The init
// action takes no Definition and its Next constructor concludes
// `Next s (init_state ...)` (section 5.4, SP-15).
// Licence: AGPL-3.0-or-later.
module InitInStep {
  var n: int

  action init = all { n' = 0 }
  action bump = all { n' = n + 1 }
  action step = any { init, bump }

  invariant inv0 = n >= 0
}
