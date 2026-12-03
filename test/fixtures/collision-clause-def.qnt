// collision-clause-def.qnt - a user definition whose rendered name equals a
// generated strengthening clause definition. Licence: AGPL-3.0-or-later.
module CollisionClauseDef {
  pure def st_cap(k: int): int = 1

  var q: int

  action init = all { q' = 0 }
  action tick = all { q' = q + 1 }
  action step = any { tick }

  invariant qNonNegative = q >= 0
}
