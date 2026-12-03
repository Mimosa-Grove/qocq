// str-record-field.qnt - a record whose field type is str with no string
// literal in the module . The closed-literal rule of section 5.2
// case 7 has no value set to carry. Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module StrRecordField {
  type R = { s: str, n: int }

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }
}
