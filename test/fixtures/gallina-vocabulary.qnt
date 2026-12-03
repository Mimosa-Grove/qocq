// gallina-vocabulary.qnt - one constructor per emitter and semantics name the
// emitted text uses unqualified (the reserved-name class, section 2.1,
// AC-1). Every name already takes the escape, and the emitted file must compile.
// Licence: AGPL-3.0-or-later.
module GallinaVocabulary {
  type K = | N | Prop | Type | quint_and | quint_eqb_Z | quint_eqb_bool
           | quint_iff | quint_impl | quint_in_range | quint_mem | quint_mem_b
           | quint_not | quint_or | A
  var n: int

  action init = all { n' = 0 }
  action tick = all { n' = n + 1 }
  action step = any { tick }

  invariant witness = true
}
