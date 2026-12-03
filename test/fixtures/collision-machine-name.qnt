// collision-machine-name.qnt - a user definition whose rendered name equals a
// generated machine constant. Licence: AGPL-3.0-or-later.
module CollisionMachineName {
  pure def Reachable_init(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
