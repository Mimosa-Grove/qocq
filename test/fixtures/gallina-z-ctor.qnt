// gallina-z-ctor.qnt - a sum constructor whose rendering is the imported type Z
// (the reserved-name class, section 2.1, AC-1). The escape must render it
// Z_q so every later Z annotation keeps resolving.
// Licence: AGPL-3.0-or-later.
module GallinaZCtor {
  type K = | Z | A
  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
