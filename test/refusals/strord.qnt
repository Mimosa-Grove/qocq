// strord.qnt - the string-ordering refusal subject (requirements 5.3).
// Licence: AGPL-3.0-or-later.
module Strord {
  var s: str

  action init = all { s' = "a" }
  action bump = all { s' = "b" }
  action step = any { bump }

  // String ordering is not an accepted string operation.
  invariant ordered = s < "b"
}
