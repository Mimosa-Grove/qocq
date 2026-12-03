module Branch {
  type R = { a: int, b: int }
  type S = { a: int, b: int }
  var r: R

  action init = all { r' = if (1 < 2) { a: 1, b: 2 } else { a: 0, b: 0 } }
  action inc = all { r' = { a: (r.a) + 1, b: r.b } }
  action step = any { inc }

  invariant ok = r.a >= 0
}
