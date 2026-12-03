module WrongFieldType {
  type R = { a: int, b: bool }
  var r: R

  action init = all { r' = { a: 1, b: true } }
  action inc = all { r' = { a: (r.a) + 1, b: r.a } }
  action step = any { inc }

  invariant ok = r.a >= 0
}
