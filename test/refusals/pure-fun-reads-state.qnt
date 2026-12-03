// pure-fun-reads-state.qnt - a parameterised pure def that reads a state
// variable. Refused with R-CONSTRUCT: the emitted Definition carries no state
// argument (section 5.1, section 5.4). Licence: AGPL-3.0-or-later.
module PureFunReadsState {
  var n: int

  pure def add(x: int): int = n + x

  action init = all { n' = 0 }
  action a = all { n' = n + 1 }
  action step = any { a }

  invariant inv0 = n >= 0
}
