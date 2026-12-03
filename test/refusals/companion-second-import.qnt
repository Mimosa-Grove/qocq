// companion-second-import.qnt - a strengthening companion that imports the
// target and a second module. The section 5 exemption is an exclusive import
// shape, so the run is refused with R-MODULE on the offending import .
// Licence: AGPL-3.0-or-later.
module companionSecondImport {
  import companionMissing.* from "./companion-missing"
  import companionSecondHelper.* from "./companion-second-helper"

  invariant countWithinBound2 = count <= 100
}
