// pure-def-params.qnt - an accepted pure definition with typed parameters
// (the accepted entry whose emitted .v the compile cell checks).
// Licence: AGPL-3.0-or-later.
module PureDefParams {
  pure def add(a: int, b: int): int = a + b

  var n: int

  action init = n' = add(1, 2)
  action step = any { bump }
  action bump = all { n' = add(n, 1) }

  invariant nonneg = n >= 0
}
