// str-param-lit.qnt - a pure definition whose parameter and result types are
// str, with the module's closed-literal value set carrying them (section 5.2
// case 7). Emitted; the StrLit enumeration precedes the type declarations.
// Licence: AGPL-3.0-or-later.
module StrParamLit {
  pure val Tag: str = "a"
  pure def echo(x: str): str = x

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  invariant nonneg = n >= 0
}
