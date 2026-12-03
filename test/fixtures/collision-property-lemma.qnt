// collision-property-lemma.qnt - a user definition and a user state variable
// whose rendered names equal generated property lemmas.
// Licence: AGPL-3.0-or-later.
module CollisionPropertyLemma {
  pure def cap_init(k: int): int = 1

  var cap_holds: int
  var q: int
  var n: int

  action init = all { cap_holds' = 0, q' = 0, n' = 0 }
  action tick = all { cap_holds' = cap_holds, q' = q + 1, n' = n + 1 }
  action step = any { tick }

  invariant cap = q >= 0
  invariant nNonNegative = n >= 0
}
