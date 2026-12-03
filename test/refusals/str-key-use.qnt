// str-key-use.qnt - a str map key reached through m.get(k) in a pure
// definition's body (a refused parameter shape). Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module StrKeyUse {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def f(m: str -> int, k: str): int = m.get(k)
}
