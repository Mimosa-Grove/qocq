// Refusal fixture: the catch-all construct.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.3 states that a map literal has no enumerated
// key domain at parse time, so it falls to R-CONSTRUCT (rank 14). Every corpus
// entry carrying Map(...) is refused at a higher rank, so this fixture is the
// subject section 9.3 names for the catch-all.

module constructFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = Map(0 -> 1) }

  invariant nonNegative = x >= 0
}
