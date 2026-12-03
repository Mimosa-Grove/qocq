// str-set-lit.qnt - a declared set whose element type is str, with the
// module's closed-literal value set carrying it (section 5.2 case 4 over
// case 7). Emitted; the StrLit enumeration precedes the set declaration.
// Licence: AGPL-3.0-or-later.
module StrSetLit {
  type Tags = Set[str]

  pure val Tag: str = "a"

  var s: Tags
  var n: int

  action init = all { s' = Set(Tag), n' = 0 }
  action tick = all { s' = Set("a"), n' = n + 1 }
  action step = any { tick }

  invariant nonneg = n >= 0
}
