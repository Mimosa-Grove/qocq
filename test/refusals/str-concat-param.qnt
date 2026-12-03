// str-concat-param.qnt - string concatenation on str parameters (a refused parameter shape). Refused with R-TYPE-STR-OPEN.
// Licence: AGPL-3.0-or-later.
module StrConcatParam {
  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def cat(a: str, b: str): str = a + b
}
