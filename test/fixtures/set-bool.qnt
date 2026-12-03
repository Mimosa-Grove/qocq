// set-bool.qnt - a declared Set[bool] state variable.
// The admission stands under section 5.2 case 4 as amended; the emitted file
// is a list bool.
// Licence: AGPL-3.0-or-later.
module SetBool {
  var s: Set[bool]

  action init = s' = Set(true, false)
  action step = any { grow }
  action grow = all { s' = Set(true) }

  invariant witness = true
}
