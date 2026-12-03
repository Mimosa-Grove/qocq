module W {
  type R = { a: int, b: int }
  var r: R

  action init = all { r' = { a: 1, b: 2 } }
  action inc = all { r' = ({ a: r.a, b: r.b }).with("b", 3) }
  action step = any { inc }

  invariant ok = r.a >= 0
}
