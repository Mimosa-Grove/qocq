// step-inline-disjunct.qnt - a step action whose disjunct is an inline
// action, not a named action. Refused with R-CONSTRUCT (the step row of
// section 5.1).
// Licence: AGPL-3.0-or-later.
module StepInlineDisjunct {
  var n: int

  action init = n' = 0
  action step = any { all { n' = n + 1 } }
}
