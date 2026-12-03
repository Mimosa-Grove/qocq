// Fixture target: an emit-shaped machine a companion imports.
// Licence: AGPL-3.0-or-later.
// Why: test/refusals/companion-shape.qnt imports this spec, so the companion
// refusal of requirements section 5 has a target whose report line carries the
// code. Within the translated subset: one var, init and step, one val inv
// bundle.

module companionTarget {
  var count: int

  action init = count' = 0
  action increment = count' = count + 1
  action step = any { increment }

  val inv = and { count >= 0 }
}
