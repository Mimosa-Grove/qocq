module SetVar {
  type Flags = Set[bool]
  var s: Flags

  action init = all { s' = Set() }
  action noop = all { s' = s }
  action step = any { noop }
}
