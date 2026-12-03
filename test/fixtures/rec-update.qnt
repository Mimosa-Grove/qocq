// rec-update.qnt - record field update with `with`. Section 5.3 admits record
// field access and update; the emitter rebuilds the record through its
// constructor. Licence: AGPL-3.0-or-later.
module RecUpdate {
  type Point = { x: int, y: int }

  var p: Point

  action init = all { p' = { x: 0, y: 0 } }
  action a = all { p' = p.with("x", p.x + 1) }
  action step = any { a }

  invariant inv0 = p.x >= 0
}
