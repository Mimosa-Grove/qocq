module Nominal {
  type R = { a: int, b: int }
  type S = { a: int, b: int }
  var r: R
  var s: S
  pure def fa(x: R): int = x.a

  action init = all { r' = { a: 1, b: 2 }, s' = { a: 3, b: 4 } }
  action inc = all { r' = { a: (r.a) + 1, b: r.b }, s' = s }
  action step = any { inc }

  invariant ok = fa(s) >= 0
}
