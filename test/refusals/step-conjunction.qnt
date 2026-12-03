// step-conjunction.qnt - a step action whose body is a conjunction, not a
// disjunction of named actions. Refused with R-CONSTRUCT (the step row of
// section 5.1).
// Licence: AGPL-3.0-or-later.
module StepConjunction {
  var n: int

  action init = n' = 0
  action step = all { n' = n + 1 }
}
