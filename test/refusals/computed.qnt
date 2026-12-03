// computed.qnt - the computed-collection membership refusal subject
// (requirements 5.3). Licence: AGPL-3.0-or-later.
module Computed {
  var S: Set[str]
  var x: str

  action init = all { S' = Set("a", "b"), x' = "a" }
  action keep = all { S' = S, x' = "a" }
  action step = any { keep }

  // S is a state-variable read, so the receiver is a computed collection.
  invariant member = S.contains(x)
}
