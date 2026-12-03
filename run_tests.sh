#!/bin/sh
# Qocq test suite. Licence: AGPL-3.0-or-later.
# Why: one command proves the tree green against the acceptance contract, the
# specification set and the corpus.
# Usage: ./run_tests.sh
# Environment (all required unless noted):
#   QOCQ_CONTRACT      the acceptance contract file (the acceptance criteria)
#   QOCQ_CONTRACT_REF  the contract's reference copy, for the drift check
#   CORPUS_ROOT        the quint corpus root
#   SPEC_SET_DIR       the specification set directory
#   PILOT_DIR          the pilot artefact directory
#   QOCQ_OPAM_SWITCH   the opam switch (default qocq)
#   TRIAD_CHECK        the triad checker script (optional; the leg is skipped
#                      when it is absent)

set -eu

SWITCH=${QOCQ_OPAM_SWITCH:-qocq}
: "${QOCQ_CONTRACT:?QOCQ_CONTRACT is not set (the acceptance contract file)}"
: "${QOCQ_CONTRACT_REF:?QOCQ_CONTRACT_REF is not set (the contract's reference copy)}"
: "${CORPUS_ROOT:?CORPUS_ROOT is not set (the quint corpus root)}"
: "${SPEC_SET_DIR:?SPEC_SET_DIR is not set (the specification set directory)}"
: "${PILOT_DIR:?PILOT_DIR is not set (the pilot artefact directory)}"
TRIAD=${TRIAD_CHECK:-}
export JANET_PATH=${JANET_PATH:-$HOME/.local/lib/janet}
export SPEC_SET_DIR
export PILOT_DIR
export QOCQ_CONTRACT
export QOCQ_CONTRACT_REF

eval "$(opam env --switch="$SWITCH" --set-switch)"

echo "== contract drift (the copy's pin must be the reference's, or the gates refuse)"
strict scripts/contract-drift.janet "$QOCQ_CONTRACT" --self-test

echo "== acceptance census"
strict scripts/census.janet "$CORPUS_ROOT" "$QOCQ_CONTRACT"

echo "== NOTE leg mutation (a BOGUS note must fail the census)"
strict scripts/note-leg-test.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== marker cells (plain def/val markers, and the def mutation)"
strict scripts/marker-cells.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== init-shape cell (the parameterised initial-state construction)"
strict scripts/init-shape-cell.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== init-rule cell (the init-action rule, the dependency set, the audit set)"
strict scripts/init-rule-cells.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== declared-set cell (the declared-Set scope, the witness condition, the drawn values)"
strict scripts/declared-set-cells.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== state-guard cell (state guards defined, the non-membership conjunct refused)"
strict scripts/state-guard-cells.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== next-premise cell (the Next constructor's premises, draws and subject)"
strict scripts/next-premise-cells.janet "$QOCQ_CONTRACT"

echo "== step-disjunct cell (the enumeration's step-disjunct subject, the two probe shapes)"
strict scripts/step-disjunct-cells.janet "$QOCQ_CONTRACT"

echo "== nested-disjunction cell (the nested-disjunction refusal, the precision wording)"
strict scripts/nested-disjunction-cells.janet "$QOCQ_CONTRACT"

echo "== partial-assignment cell (the partial-assignment refusal)"
strict scripts/partial-assignment-cells.janet "$QOCQ_CONTRACT"

echo "== duplicate-assignment cell (the duplicate-assignment refusal)"
strict scripts/duplicate-assignment-cells.janet "$QOCQ_CONTRACT"

echo "== revision pin and instrument manifest"
strict scripts/pin-check.janet "$QOCQ_CONTRACT"

echo "== family sweep (admit and names families, spans, count pairs, corpus shapes)"
strict scripts/family-sweep.janet "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== term census (pin and obligation vocabulary)"
strict scripts/term-census.janet "$QOCQ_CONTRACT"

echo "== style check"
strict scripts/style.janet .

echo "== corpus provenance"
strict scripts/verify-corpus.janet "$CORPUS_ROOT"

if [ -n "$TRIAD" ] && [ -f "$TRIAD" ]; then
  echo "== contract triad"
  strict "$TRIAD" doc "$QOCQ_CONTRACT"
else
  echo "== contract triad: skipped (set TRIAD_CHECK to the triad script)"
fi

echo "== build"
dune build

# The proof-carrying cells compile attempts against the semantics module, so the
# suite compiles it before any leg emits: a fresh checkout carries no .vo file.
echo "== semantics module (before every emitting leg)"
rocq compile -Q lib "" lib/quint_semantics.v

QOCQ="$PWD/_build/default/bin/main.exe"

echo "== scaffold cells"
dune exec -- test/test_qocq.exe "$QOCQ_CONTRACT"

echo "== fixture classifications (AC-7)"
strict scripts/refusal-subjects.janet "$QOCQ"

echo "== corpus sweep (AC-5)"
strict scripts/sweep.janet "$CORPUS_ROOT" "$QOCQ_CONTRACT" "$QOCQ"

echo "== node-class coverage cell (the admitted grammar's classes)"
strict scripts/node-classes.janet "$CORPUS_ROOT" "$QOCQ"

echo "== golden fixtures (AC-4)"
strict scripts/golden-check.janet "$CORPUS_ROOT" "$QOCQ"

echo "== spec-mirror cells (property-selection, pin-drift, report-contract)"
strict scripts/spec-mirror.janet "$CORPUS_ROOT" "$QOCQ"

echo "== pin gate (AC-3)"
strict scripts/pin-gate.janet "$QOCQ"

echo "== emitted shape cells (records, maps, identifiers, bool membership, draws, pin order)"
strict scripts/emitted-cells.janet "$CORPUS_ROOT" "$QOCQ"

echo "== CLI boundary cells (the fail-closed prover, the comment pin)"
strict scripts/cli-cells.janet "$QOCQ"

echo "== spec-set leg (the specification set and its gate)"
strict scripts/spec-set-check.janet

echo "== drift and report regeneration (AC-2, AC-8)"
"$QOCQ" emit --check --out test/golden test/fixtures/invariant-basics.qnt

echo "== drift of the strengthened tree with its companion (AC-2, AC-3)"
"$QOCQ" emit --check --strengthen test/refusals/companion-missing-strength.qnt \
  --out test/strengthened test/refusals/companion-missing.qnt

echo "== emitted build and assumptions (AC-1, AC-6)"
strict scripts/compile-emitted.janet

echo "== rocq toolchain wiring"
strict scripts/compile-pilot.janet

echo "RESULT: pass"
echo "END-MARKER-QOCQ-SUITE"
