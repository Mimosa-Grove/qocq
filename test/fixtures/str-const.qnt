// str-const.qnt - string constants that share one literal, and a constant
// whose body names another constant. The StrLit table keys by literal value,
// so equal literals share one constructor (section 5.2 case 7).
// Licence: AGPL-3.0-or-later.
module StrConst {
  var s: str
  var flag: bool

  pure val Annotated = "a"
  pure val Alias: str = Annotated

  action init = all { s' = "a", flag' = true }
  action a = all { Annotated == "a", flag' = Annotated == "a", s' = Annotated }
  action step = any { a }

  invariant invFlag = flag == (s == Alias)
}
