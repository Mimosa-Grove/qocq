// pure-def-reads-state.qnt - a nullary pure def that reads a state variable.
// Refused with R-CONSTRUCT (section 5.1: the nullary form is accepted only
// when it reads no state variable). Licence: AGPL-3.0-or-later.
module PureDefReadsState {
  var n: int

  pure def current: int = n

  action init = all { n' = 0 }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
