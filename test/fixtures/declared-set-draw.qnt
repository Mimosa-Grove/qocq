module Draw2 {
  type Flags = Set[bool]
  pure val S: Flags = Set(true, false)
  var b: bool

  action init = nondet x = S.oneOf(); all { b' = x }
  action noop = all { b' = b }
  action step = any { noop }

  invariant ok = b
}
