// str-label-only.qnt - a str parameter whose module's only string nodes are a
// `with` field label. The label is not a value, so the module has no
// closed-literal value set. Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module StrLabelOnly {
  type Point = { x: int, y: int }

  pure def id(x: str): str = x

  var p: Point
  var n: int

  action init = all { p' = { x: 0, y: 0 }, n' = 0 }
  action a = all { p' = p.with("x", p.x + 1), n' = n }
  action step = any { a }

  invariant inv0 = p.x >= 0
}
