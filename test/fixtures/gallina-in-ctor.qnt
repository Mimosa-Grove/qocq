// gallina-in-ctor.qnt - a sum constructor whose rendering is the imported In
// predicate, beside a map read whose domain guard spells In (section 2.1,
// AC-1).
// Licence: AGPL-3.0-or-later.
module GallinaInCtor {
  type K = | In | A

  var n: int

  pure def g(m: bool -> int): int = m.get(true)

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant cap = n >= 0
}
