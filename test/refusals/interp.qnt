// interp.qnt - the interpolation refusal subject (requirements 5.3).
// Licence: AGPL-3.0-or-later.
module Interp {
  var n: int

  action init = all { n' = 0 }
  action bump = all { n' = 1 }
  action step = any { bump }

  // String interpolation has no admission row: the literal's value set is open.
  invariant rendered = "${n}" == "0"
}
