// set-eq-collapse.qnt - equality between set values in an assignment.
// Refused with R-EXPR-COLLECTION (section 5.3, rank 9; D-10).
// Licence: AGPL-3.0-or-later.
module SetEqCollapse {
  var s: Set[bool]
  var flag: bool

  action init = all { s' = Set(true), flag' = true }
  action a = all { flag' = s == Set(true), s' = s }
  action step = any { a }

  invariant inv0 = flag == flag
}
