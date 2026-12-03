// collision-anon-type.qnt - a declared type whose rendered name equals the
// anonymous type name derived from a state variable. Licence: AGPL-3.0-or-later.
module CollisionAnonType {
  var vh: { a: int }
  var n: int

  type Rec_vh = { b: int }

  pure def getb(r: Rec_vh): int = r.b

  action init = all { vh' = { a: 0 }, n' = 0 }
  action tick = all { vh' = { a: vh.a + 1 }, n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
