// set-of-str.qnt - a declared set whose element type is str with no string
// literal in the module . The element position is section 5.2 case 4
// over case 7, and the value set is empty. Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module SetOfStr {
  type Tags = Set[str]

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }
}
