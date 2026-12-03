// untyped-const.qnt - an untyped nullary pure val constant beside an
// annotated one (a refused parameter shape). Both are closed-literal str sources and
// both emit.
// Licence: AGPL-3.0-or-later.
module UntypedConst {
  pure val Annotated: str = "a"
  pure val Untyped = "b"

  var s: str

  action init = s' = Annotated
  action step = any { swap }
  action swap = all { s' = Untyped }
}
