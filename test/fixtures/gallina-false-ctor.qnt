// gallina-false-ctor.qnt - a sum constructor whose rendering is the imported
// False proposition, beside a refutable invariant whose counterexample
// statement spells False (section 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaFalseCtor {
  type K = | False | A
  var queued: int
  var capacity: int

  action init = all { queued' = 5, capacity' = 3 }
  action serve = all { queued' = if (0 < queued) queued - 1 else 0, capacity' = capacity }
  action step = any { serve }

  invariant queueWithinCapacity = queued <= capacity
}
