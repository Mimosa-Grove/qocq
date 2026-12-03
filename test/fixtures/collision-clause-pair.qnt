// collision-clause-pair.qnt - the target of the clause-pair fixture: two
// strengthening invariants whose reserved-word escape renders one clause
// spelling. Licence: AGPL-3.0-or-later.
module CollisionClausePair {
  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
