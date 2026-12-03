// gallina-list-var.qnt - a state variable whose rendering is the imported list
// type, beside a set field that spells (list K) (section 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaListVar {
  type K = | A
  var list: int
  var s: Set[K]

  action init = all { list' = 0, s' = Set(A) }
  action noop = all { list' = list, s' = s }
  action step = any { noop }

  invariant cap = list >= 0
}
