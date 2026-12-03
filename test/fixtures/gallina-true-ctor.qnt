// gallina-true-ctor.qnt - a sum constructor whose rendering is the imported True
// proposition, beside an invariant whose definition spells True (requirements
// 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaTrueCtor {
  type K = | True | A
  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant witness = true
}
