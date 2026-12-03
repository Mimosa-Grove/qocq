// pin-order.qnt - the pin-line order cell . Licence: AGPL-3.0-or-later.
module PinOrder {
  var n: int

  action init = all { n' = 0 }
  action bump = all { n' = n + 1 }
  action step = any { bump }

  // No attempted proof closes this one: it becomes an obligation, first in
  // source order.
  val neverOne = n != 1
  // Shape A closes this one: it is second in source order.
  val taut = 1 == 1

  val inv = and { neverOne, taut }
}
