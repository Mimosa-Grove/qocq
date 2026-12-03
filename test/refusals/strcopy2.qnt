// strcopy2.qnt - the open-string write refusal subject (requirements 5.2 case 7).
// Licence: AGPL-3.0-or-later.
module Strcopy2 {
  var a: str
  var b: str

  action init = all { a' = "x", b' = "y" }
  action copy = all { a' = b, b' = b }
  action step = any { copy }

  // a is written from another str location, so its value set is not the
  // module's literal set.
  invariant same = a == b
}
