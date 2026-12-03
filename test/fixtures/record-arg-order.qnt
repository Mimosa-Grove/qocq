module Order {
  type R = { a: int, b: int }
  var r: R
  pure def geta(x: R): int = x.a

  action init = all { r' = { a: 1, b: 2 } }
  action inc = all { r' = { a: (r.a) + 1, b: r.b } }
  action step = any { inc }

  invariant ok = geta({ b: r.b, a: r.a }) >= 0
}
