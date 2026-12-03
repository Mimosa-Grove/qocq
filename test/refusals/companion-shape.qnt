// Refusal fixture: an out-of-exemption strengthening companion.
// Licence: AGPL-3.0-or-later.
// Why: requirements section 5 refuses a companion that imports anything else
// or declares anything other than invariant clauses, with R-MODULE on the
// target's report line; this companion does both. It is the section 12 rule 7
// subject for that refusal (section 9.3).

module companionShape {
  import companionTarget.* from "./companion-target"
  import helperConstant.* from "./companion-helper"

  val countBounded = count <= limit
}
