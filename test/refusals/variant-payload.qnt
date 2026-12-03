// variant-payload.qnt - a constructor applied to a payload. The contract 5.1
// sum row admits nullary constructors only, so the shape matches no row and
// R-CONSTRUCT refuses the entry (D-19).
// Licence: AGPL-3.0-or-later.
module VariantPayload {
  type Opt = None | Some(int)

  var o: Opt

  action init = all { o' = None }
  action a = all { o' = Some(1) }
  action step = any { a }

  invariant inv0 = o == o
}
