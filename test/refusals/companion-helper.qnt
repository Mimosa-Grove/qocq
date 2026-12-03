// Fixture helper: the second module an out-of-exemption companion imports.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5 refuses a companion that imports anything else
// besides the target; this module supplies that other import.

module helperConstant {
  pure val limit = 10
}
