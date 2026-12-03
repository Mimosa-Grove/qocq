// tuple.qnt - a tuple expression. Section 5.3 admits no tuple expression and
// section 5.2 admits no tuple type, so R-CONSTRUCT refuses the entry (D-19).
// Licence: AGPL-3.0-or-later.
module Tuple {
  var n: int

  action init = all { n' = 0 }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant invPair = (1, 2) == (1, 2)
}
