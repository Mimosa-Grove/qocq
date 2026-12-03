// operators.qnt - the accepted operator families in one machine: integer
// arithmetic, comparisons, equality and disequality, the boolean connectives
// and `if`/`else`. The node-class coverage cell reads this fixture for those
// classes.
// Licence: AGPL-3.0-or-later.
module Operators {
  var n: int
  var m: int
  var b: bool

  action init = all { n' = 0, m' = 2, b' = true }
  action a = all {
    n' = (n + 1 - 1 * 2),
    m' = (-m + 1),
    b' = ((if (n < m) ((n <= m) and (m > n)) else ((n >= m) or not(b))) implies (b iff b))
  }
  action step = any { a }

  invariant inv0 = (n >= 0) and (m >= 0) and (n == n) and (m != 1)
}
