// gallina-nil-ctor.qnt - a sum constructor whose rendering is the imported nil
// constructor, beside a set term that spells nil (section 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaNilCtor {
  type K = | nil | A
  var s: Set[K]

  action init = all { s' = Set(A) }
  action noop = all { s' = s }
  action step = any { noop }

  invariant witness = true
}
