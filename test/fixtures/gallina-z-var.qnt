// gallina-z-var.qnt - a state variable whose rendering is the imported type Z
// (the reserved-name class, section 2.1, AC-1). The escape must render it
// Z_q so the emitted file keeps resolving the imported name.
// Licence: AGPL-3.0-or-later.
module GallinaZVar {
  var Z: int
  var n: int

  action init = all { Z' = 0, n' = 0 }
  action tick = all { Z' = Z + 1, n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
