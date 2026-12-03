// rec-eq-param.qnt - record equality on record parameters (a refused parameter shape). Refused with R-CONSTRUCT.
// Licence: AGPL-3.0-or-later.
module RecEqParam {
  type P = { a: int }

  var n: int

  action init = n' = 0
  action step = any { bump }
  action bump = all { n' = n + 1 }

  pure def same(p: P, q: P): bool = p == q
}
