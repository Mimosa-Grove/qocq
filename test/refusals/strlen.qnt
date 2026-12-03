// strlen.qnt - the string-length refusal subject (requirements 5.3).
// Licence: AGPL-3.0-or-later.
module Strlen {
  var s: str

  action init = all { s' = "a" }
  action bump = all { s' = "b" }
  action step = any { bump }

  // String length is not an accepted string operation.
  invariant sized = s.length() == 1
}
