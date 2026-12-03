// collision-map-guard.qnt - a user definition whose rendered name equals the
// generated map read guard lemma. Licence: AGPL-3.0-or-later.
module CollisionMapGuard {
  pure def bump(m: int -> int): int -> int = m.set(0, m.get(0) + 1)
  pure def read_map_Z_Z_guard(k: int): int = 1

  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant nNonNegative = n >= 0
}
