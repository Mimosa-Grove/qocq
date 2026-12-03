module UnresolvedDraw {
  var n: int

  action init = nondet x = Set().oneOf(); all { n' = 0 }
  action noop = all { n' = n }
  action step = any { noop }
}
