// empty-set.qnt - an empty set literal written into a declared Set[bool]
// field. The literal takes the declared element type (section 5.2 case 4).
// Licence: AGPL-3.0-or-later.
module EmptySet {
  var s: Set[bool]

  action init = s' = Set()
  action step = any { grow }
  action grow = all { s' = Set(true) }

  invariant witness = true
}
