// Fixture: a property used as a value in a plain val body.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.6 item 2 records R-VAL-SET for the Set(...)
// use and still emits the entry; item 3 records R-VAL-UNSELECTED because no
// bundle selects this val. Both codes are reported. It is the subject section
// 9.3 names for R-VAL-SET.

module propValueFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = x + 1 }

  invariant nonNegative = x >= 0
  invariant small = x <= 10

  val both = Set(nonNegative, small)
}
