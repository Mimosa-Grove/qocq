// collision-anon-siblings.qnt - two anonymous record types whose derived names
// coincide: one variable's nested field and another variable's nested field.
// Licence: AGPL-3.0-or-later.
module CollisionAnonSiblings {
  var a: { b_c: { x: int } }
  var a_b: { c: { y: int } }
  var n: int

  action init = all { a' = { b_c: { x: 0 } }, a_b' = { c: { y: 0 } }, n' = 0 }
  action tick = all { a' = { b_c: { x: a.b_c.x + 1 } }, a_b' = { c: { y: a_b.c.y } }, n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
