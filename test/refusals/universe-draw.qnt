// universe-draw.qnt - a nondet draw over a constructed integer range. The
// section 5.1 nondet row admits a set literal or a declared constant set, so
// the constructed universe is refused with R-EXPR-UNIVERSE (rank 8).
// Licence: AGPL-3.0-or-later.
module UniverseDraw {
  var n: int

  action init =
    nondet m = 0.to(3).oneOf();
    all { n' = m }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
