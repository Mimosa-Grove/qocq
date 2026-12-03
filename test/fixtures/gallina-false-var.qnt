// gallina-false-var.qnt - a state variable whose rendering is the imported
// False proposition, beside a refutable invariant whose counterexample statement
// spells False (section 2.1, AC-1). The refutation must survive the escape.
// Licence: AGPL-3.0-or-later.
module GallinaFalseVar {
  var False: int
  var queued: int
  var capacity: int

  action init = all { False' = 0, queued' = 5, capacity' = 3 }
  action serve = all { False' = False, queued' = if (0 < queued) queued - 1 else 0, capacity' = capacity }
  action step = any { serve }

  invariant queueWithinCapacity = queued <= capacity
}
