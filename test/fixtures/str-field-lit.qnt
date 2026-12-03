// str-field-lit.qnt - a record whose field type is str, with the module's
// closed-literal value set carrying it (section 5.2 case 6 over case 7).
// Emitted; the StrLit enumeration precedes the record declaration.
// Licence: AGPL-3.0-or-later.
module StrFieldLit {
  type R = { s: str, n: int }

  pure val Tag: str = "a"

  var r: R
  var flag: bool

  action init = all { r' = { s: "a", n: 0 }, flag' = true }
  action a = all { flag' = r.s == Tag, r' = r }
  action step = any { a }

  invariant invFlag = flag == (r.s == "a")
}
