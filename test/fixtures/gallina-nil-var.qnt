// gallina-nil-var.qnt - a state variable whose rendering is the imported nil
// constructor, beside a set term that spells nil (section 2.1, AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaNilVar {
  type K = | A
  var nil: int
  var s: Set[K]

  action init = all { nil' = 0, s' = Set(A) }
  action noop = all { nil' = nil, s' = s }
  action step = any { noop }

  invariant cap = nil >= 0
}
