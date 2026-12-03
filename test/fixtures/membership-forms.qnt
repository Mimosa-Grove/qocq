// membership-forms.qnt - the two membership spellings Quint 0.34 writes, the
// infix receiver form and the contains call, over a literal receiver
// (section 5.3).
// Licence: AGPL-3.0-or-later.
module MembershipForms {
  var n: int
  var flag: bool

  action init = all { n' = 0, flag' = true }
  action a = all { n' = n + 1, flag' = n.in(Set(0, 1, 2)) }
  action step = any { a }

  invariant inv0 = Set(0, 1, 2).contains(n)
  invariant inv1 = n.in(Set(0, 1, 2))
}
