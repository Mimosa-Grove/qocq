// clause-ctor-strength.qnt - the companion of the clause/constructor collision:
// the clause `end` renders st_end_q beside the constructor of that spelling.
// Licence: AGPL-3.0-or-later.
module ClauseCtorStrength {
  import ClauseCtor.* from "./clause-ctor"

  invariant end = n >= 0
}
