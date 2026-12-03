// Fixture: a command-line name no property declaration provides.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.5 gives EMIT-UNKNOWN-PROPERTY to a name that no
// property declaration provides; the run writes nothing. This module is the
// subject section 9.3 names for that gate code.

module unknownPropertyFixture {
  var x: int

  action init = x' = 0
  action step = any { inc }
  action inc = all { x' = x + 1 }

  invariant nonNegative = x >= 0
}
