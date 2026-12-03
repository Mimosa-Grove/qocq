// Fixture: a run declaration is a construct refusal, not an entry refusal.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.6 item 1 records R-RUN in the report's
// constructs field and still emits the entry. It is the subject section 9.3
// names for R-RUN.

module runFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = x + 1 }

  invariant nonNegative = x >= 0

  run smoke = init.then(inc)
}
