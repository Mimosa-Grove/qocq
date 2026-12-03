module Args2 {
  type Flags = Set[bool]
  var n: int
  pure def f(x: Flags): int = 0

  action init = all { n' = 0 }
  action inc = all { n' = n + 1 }
  action step = any { inc }

  invariant ok = f(Set()) >= 0
}
