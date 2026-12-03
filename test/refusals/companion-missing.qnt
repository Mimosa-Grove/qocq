// Fixture target: a strengthened entry whose companion can be absent.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5.5 gives R-COMPANION-MISSING to a strengthened
// entry whose companion is absent on the --check path. This target and
// test/refusals/companion-missing-strength.qnt are the pair section 9.3 names
// for that code.

module companionMissing {
  var count: int

  action init = count' = 0
  action increment = all { count' = count + 1 }
  action step = any { increment }

  invariant countNonNegative = count >= 0
}
