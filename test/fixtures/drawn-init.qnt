// drawn-init.qnt - the draw-parameterised init check (requirements 5.4, 6.1).
// Licence: AGPL-3.0-or-later.
module DrawnInit {
  pure def MAXIT: int = 3

  var count: int
  var limit: int

  action init =
    nondet m = Set(1, 2).oneOf();
    all { count' = 0, limit' = m }

  action bump = all { count' = count + 1, limit' = limit }
  action step = any { bump }

  invariant countNonNegative = count >= 0
  invariant limitBelowMax = limit <= MAXIT
}
