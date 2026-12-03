// collision-clause-pair-strength.qnt - the companion of the clause-pair
// fixture: `end` renders `st_end_q` and `end_q` renders `st_end_q`, so the
// clause role must escape through the fixed point. Licence: AGPL-3.0-or-later.
module CollisionClausePairStrength {
  import CollisionClausePair.* from "./collision-clause-pair"

  invariant end = n >= 0
  invariant end_q = n >= 1
}
