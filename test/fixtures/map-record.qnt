// map-record.qnt - record and map emission subject (requirements 5.2 cases 5
// and 6). Licence: AGPL-3.0-or-later.
module MapRecord {
  type Pair = { a: int, b: bool }
  type Outer = { inner: Pair, n: int }

  // A map value is a total function; a read is an application and a write is
  // the generated setMap helper.
  pure def bump(m: int -> int): int -> int = m.set(0, m.get(0) + 1)
  pure def readAt(m: int -> int, k: int): int = m.get(k)

  var box: Outer
  var count: int

  action init = all {
    box' = { inner: { a: 1, b: true }, n: 0 },
    count' = 0
  }

  action tick = all {
    box' = { inner: { a: box.inner.a + 1, b: box.inner.b }, n: box.n },
    count' = count + 1
  }

  action step = any { tick }

  invariant countNonNegative = count >= 0
  invariant boxNonNegative = box.inner.a >= 0
}
