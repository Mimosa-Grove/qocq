// str-key-param.qnt - a str map key inside a pure definition's annotation
// (a refused parameter shape). Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module StrKeyParam {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: str -> int): int = 0
}
