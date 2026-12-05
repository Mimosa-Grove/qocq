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

set -eu

SWITCH=${QOCQ_OPAM_SWITCH:-qocq}
: "${QOCQ_CONTRACT:?QOCQ_CONTRACT is not set (the acceptance contract file)}"
: "${QOCQ_CONTRACT_REF:?QOCQ_CONTRACT_REF is not set (the contract's reference copy)}"
: "${CORPUS_ROOT:?CORPUS_ROOT is not set (the quint corpus root)}"
: "${SPEC_SET_DIR:?SPEC_SET_DIR is not set (the specification set directory)}"
: "${PILOT_DIR:?PILOT_DIR is not set (the pilot artefact directory)}"
export SPEC_SET_DIR
export PILOT_DIR
export QOCQ_CONTRACT
export QOCQ_CONTRACT_REF

eval "$(opam env --switch="$SWITCH" --set-switch)"

echo "== build"
dune build

GATE="$PWD/_build/default/harness/qocq_gate.exe"
QOCQ="$PWD/_build/default/bin/main.exe"

# The proof-carrying cells compile attempts against the semantics module, so the
# suite compiles it before any leg emits: a fresh checkout carries no .vo file.
echo "== semantics module (before every emitting leg)"
rocq compile -Q lib "" lib/quint_semantics.v

echo "== contract drift (the copy's pin must be the reference's, or the gates refuse)"
"$GATE" contract-drift "$QOCQ_CONTRACT" --self-test

echo "== census family (acceptance census, term census, node-class coverage)"
"$GATE" census-family "$CORPUS_ROOT" "$QOCQ_CONTRACT" "$QOCQ"

echo "== NOTE leg mutation (a BOGUS note must fail the census)"
"$GATE" note-leg-test "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== marker cells (plain def/val markers, and the def mutation)"
"$GATE" mirror-cells --cell marker-cells "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== init-shape cell (the parameterised initial-state construction)"
"$GATE" mirror-cells --cell init-shape-cell "$QOCQ_CONTRACT" "$CORPUS_ROOT" "$PILOT_DIR"

echo "== init-rule cell (the init-action rule, the dependency set, the audit set)"
"$GATE" mirror-cells --cell init-rule-cells "$QOCQ_CONTRACT" "$CORPUS_ROOT" "$PILOT_DIR"

echo "== declared-set cell (the declared-Set scope, the witness condition, the drawn values)"
"$GATE" mirror-cells --cell declared-set-cells "$QOCQ_CONTRACT" "$CORPUS_ROOT" "$PILOT_DIR"

echo "== state-guard cell (state guards defined, the non-membership conjunct refused)"
"$GATE" mirror-cells --cell state-guard-cells "$QOCQ_CONTRACT" "$CORPUS_ROOT" "$PILOT_DIR"

echo "== next-premise cell (the Next constructor's premises, draws and subject)"
"$GATE" mirror-cells --cell next-premise-cells "$QOCQ_CONTRACT" "$PILOT_DIR"

echo "== step-disjunct cell (the enumeration's step-disjunct subject, the two probe shapes)"
"$GATE" mirror-cells --cell step-disjunct-cells "$QOCQ_CONTRACT"

echo "== nested-disjunction cell (the nested-disjunction refusal, the precision wording)"
"$GATE" mirror-cells --cell nested-disjunction-cells "$QOCQ_CONTRACT"

echo "== partial-assignment cell (the partial-assignment refusal)"
"$GATE" mirror-cells --cell partial-assignment-cells "$QOCQ_CONTRACT"

echo "== duplicate-assignment cell (the duplicate-assignment refusal)"
"$GATE" mirror-cells --cell duplicate-assignment-cells "$QOCQ_CONTRACT"

echo "== revision pin and instrument manifest"
"$GATE" pin-check "$QOCQ_CONTRACT"

echo "== family sweep (admit and names families, spans, count pairs, corpus shapes)"
"$GATE" family-sweep "$QOCQ_CONTRACT" "$CORPUS_ROOT"

echo "== style check"
"$GATE" style .

echo "== corpus provenance"
"$GATE" verify-corpus "$CORPUS_ROOT"

echo "== scaffold cells"
dune exec -- test/test_qocq.exe "$QOCQ_CONTRACT"

echo "== fixture classifications (AC-7)"
"$GATE" refusal-subjects "$QOCQ"

echo "== corpus sweep (AC-5)"
"$GATE" sweep "$CORPUS_ROOT" "$QOCQ_CONTRACT" "$QOCQ"

echo "== golden fixtures (AC-4)"
"$GATE" golden "$CORPUS_ROOT" "$QOCQ"

echo "== spec-mirror cells (property-selection, pin-drift, report-contract)"
"$GATE" spec-mirror "$CORPUS_ROOT" "$QOCQ"

echo "== pin gate (AC-3)"
"$GATE" pin-gate "$QOCQ"

echo "== emitted shape cells (records, maps, identifiers, bool membership, draws, pin order)"
"$GATE" emitted-cells "$CORPUS_ROOT" "$QOCQ"

echo "== CLI boundary cells (the fail-closed prover, the comment pin)"
"$GATE" cli-cells "$QOCQ"

echo "== spec-set leg (the specification set and its gate)"
"$GATE" spec-set-check

echo "== drift and report regeneration (AC-2, AC-8)"
"$QOCQ" emit --check --out test/golden test/fixtures/invariant-basics.qnt

echo "== drift of the strengthened tree with its companion (AC-2, AC-3)"
"$QOCQ" emit --check --strengthen test/refusals/companion-missing-strength.qnt \
  --out test/strengthened test/refusals/companion-missing.qnt

echo "== emitted build and assumptions (AC-1, AC-6)"
"$GATE" compile-emitted

echo "== rocq toolchain wiring"
"$GATE" compile-pilot

echo "RESULT: pass"
echo "END-MARKER-QOCQ-SUITE"
