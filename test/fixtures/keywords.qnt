// keywords.qnt - the reserved-word and fixed-parameter escape subject
// (section 2.1, AC-1). Licence: AGPL-3.0-or-later.
module Keywords {
  var end: int
  var s: int

  action init = all { end' = 0, s' = 0 }
  action bump = all { end' = end + 1, s' = s }
  action step = any { bump }

  invariant bounded = end == end
}
