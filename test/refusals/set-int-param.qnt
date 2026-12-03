// set-int-param.qnt - a Set[int] parameter (a refused parameter shape). Refused with
// R-TYPE-SET-ELEM.
// Licence: AGPL-3.0-or-later.
module SetIntParam {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def h(s: Set[int]): bool = true
}
