// alias-list-param.qnt - a List[int] parameter reached through a type alias
// (a refused parameter shape). Refused with R-TYPE-LIST.
// Licence: AGPL-3.0-or-later.
module AliasListParam {
  type L = List[int]

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def g(xs: L): int = 0
}
