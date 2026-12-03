// stutter-only.qnt - a step action that disjoins only a stutter action. The
// stutter transition is dropped (D-12), so `Next` carries no constructor and
// must be written as a closed declaration. Licence: AGPL-3.0-or-later.
module StutterOnly {
  var n: int

  action init = all { n' = 0 }
  action stay = all { n' = n }
  action step = any { stay }

  invariant inv0 = n >= 0
}
