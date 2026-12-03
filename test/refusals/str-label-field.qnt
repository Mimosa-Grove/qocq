// str-label-field.qnt - a record whose field type is str, with the module's
// only string nodes being record-literal labels and field-access names
// None of them is a value, so the module has no closed-literal
// value set. Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module StrLabelField {
  type Q = { s: str, n: int }

  pure def rebuild(q: Q): Q = { s: q.s, n: q.n }

  var n: int

  action init = n' = 0
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
