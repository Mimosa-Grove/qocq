// Refusal fixture: a disjunctive init body.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.1 admits the pilot's conjunctive init block and
// refuses a disjunctive body, any { } or a top-level disjunction, with
// R-CONSTRUCT; this module is the section 12 rule 7 subject for that refusal
// (section 9.3). Each init disjunct assigns every variable and reads no state
// variable, so the disjunctive body is the only refused construct.

module disjunctiveInit {
  var x: int
  var y: int

  action initA = all { x' = 0, y' = 1 }
  action initB = all { x' = 2, y' = 3 }
  action init = any { initA, initB }

  action step = any { inc }

  action inc = all { x' = x + 1, y' = y }
}
