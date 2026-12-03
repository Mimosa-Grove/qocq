// Fixture companion: the strengthening clauses for companion-missing.qnt.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 6.3 makes a companion an input that shapes the
// committed tree; its absence on the --check path is R-COMPANION-MISSING.

module companionMissingStrength {
  import companionMissing.* from "./companion-missing"

  invariant countWithinBound = count <= 100
}
