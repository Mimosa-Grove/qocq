// Fixture: a plain val that no bundle and no command-line name selects.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.6 item 3 records R-VAL-UNSELECTED and still
// emits the entry. It is the subject section 9.3 names for that code.

module unselectedValFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = x + 1 }

  invariant nonNegative = x >= 0

  val helper = x >= 0
}
