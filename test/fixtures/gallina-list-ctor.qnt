// gallina-list-ctor.qnt - a sum constructor whose rendering is the imported list
// type, beside a set field that spells (list K) (section 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaListCtor {
  type K = | list | A
  var s: Set[K]

  action init = all { s' = Set(A) }
  action noop = all { s' = s }
  action step = any { noop }

  invariant witness = true
}
