# Qocq

Qocq turns a [Quint](https://quint.sh/) specification into a Rocq file that
the proof checker verifies. A test only checks one run of a system. A proof checks
every run that the specification allows. Qocq provides that second kind of
assurance for the part of Quint it can translate, and it states when it cannot
translate something.

## The record, prove, use loop

A program records its state snapshots as a trace. That trace is evidence of
what one run did. Qocq turns a Quint specification into Gallina code, the
language of the [Rocq](https://rocq-prover.org/) proof assistant. The Rocq
kernel checks the proofs Qocq generates, so every proved fact holds for every
run the specification allows. A checker then compares a recorded trace against
those facts. Qocq builds the middle link. It turns a written specification into
kernel-checked code.

Qocq does not trust itself. Each property takes one of five output shapes and
Qocq chooses the shape by compiling small proof attempts with Rocq. If no
attempt closes the goal, Qocq writes the statement into a separate obligations
file and marks it unproved. A proved file never contains an admitted lemma.

## Quick start

Build the tool and the small semantics module that every emitted file imports,
then emit one specification:

```sh
dune build
rocq compile -Q lib "" lib/quint_semantics.v
./_build/default/bin/main.exe emit --out out test/fixtures/type-var.qnt
rocq compile -Q lib "" out/type_var.v
```

The emit writes `out/type_var.v`, `out/type_var.pin` and `out/type_var.report`.
The pin file records one hash for each generated statement. The report holds
one line for each entry. The small fixture takes about eight seconds and the
progress line on stderr marks the start of the proof search.

## When Qocq refuses

Qocq translates a documented subset of Quint and refuses everything else. A
refused entry reports a ranked code and the position of the offending
declaration:

```sh
$ ./_build/default/bin/main.exe classify test/refusals/tuple.qnt
test/refusals/tuple.qnt	refuse	R-CONSTRUCT	1
```

A refused entry writes a report line and no proof file. A missing file
therefore never looks like a proof. Omitting some constructs cannot make a
proof stronger than the specification, for example a `run` declaration or an
unselected `val`. Qocq records those in the report and still emits.

## When a name collides

The output is Gallina, and Gallina has reserved words and imported names such
as `Z`, `bool`, `list`, `In`, `True` and `False`. A user identifier that would
collide with one of those names, or with a name that Qocq generates, takes a
`_q` suffix. The suffix repeats until every name in the file is distinct. In
the quick-start output the variable `T_X` collides with its own type and
renders as `T_X_q`. If the escape cannot settle, Qocq refuses with a named
error and writes nothing.

## The translated subset

The subset covers these families of Quint declarations:

- integers with addition, subtraction, multiplication and comparison
- booleans with the connectives
- enums with nullary constructors
- records with non-recursive fields
- sets of booleans, enums or fixed strings
- maps keyed and valued by integers, booleans or enums
- strings as fixed literals
- one init action and one step action, built from named sub-actions
- non-deterministic choice from a constant set
- invariants and observations as state predicates
- pure constants and pure definitions with non-recursive bodies

Qocq refuses dynamic strings, computed collections, set algebra, general
functions, quantifiers, temporal operators, floats, sequences, bags,
recursive types, parameterised types and string map keys. It also refuses more
than one step action and recursive record references. The classifier decides
on every construct in the file, so nothing is dropped silently.

## Runtime

An emit runs a proof search, so expect minutes for a full entry. On the idle
development machine (Linux) the largest fixture took 281,013 ms in the
cleanest of two recorded runs. The method is the settled one. Rebuild, discard
one cold run, record two runs and report the minimum. The machine held no
other work, and the two runs agreed within 1.3 percent. Quoted times come from
one machine and one run pair; they are not a promise for other hardware.

## Install

The opam package is
[`qocq`](https://github.com/ocaml/opam-repository/tree/master/packages/qocq).
Version 0.2.1 is in the opam repository:

```sh
opam install qocq
```

Qocq needs the Rocq prover, installed as the `rocq-prover` 9.0.0 meta package and
run as `rocq` 9.3.0, and Quint 0.34.0 on `PATH`.

To build from a checkout instead, you need dune, at least OCaml 5.3 and the
`yojson` library:

```sh
git clone https://github.com/Mimosa-Grove/qocq
cd qocq
dune build
```

Run the commands in the opam switch that holds this toolchain. The
[Quint](https://github.com/quint-co/quint) decoder is vendored from
quint-audit; see `vendor/PROVENANCE.md`.

## Tests

The suite is the project's release check. It builds the tree, compiles the
semantics module and runs every gate in the native harness. The suite needs
the OCaml toolchain: dune and the opam switch that holds it. It reads inputs
that are not distributed with this repository. Set these variables before the
run:

```sh
export QOCQ_CONTRACT=/path/to/contract.md
export QOCQ_CONTRACT_REF=/path/to/contract.md
export CORPUS_ROOT=/path/to/quint-corpus/corpus
export SPEC_SET_DIR=/path/to/specification-set
export PILOT_DIR=/path/to/pilot-artefacts
./run_tests.sh
```

`QOCQ_OPAM_SWITCH` selects the opam switch and defaults to `qocq`. The
specification set's gate also needs `quint-audit` 0.2.2 or later on
`PATH`. The suite
prints `RESULT: pass` and `END-MARKER-QOCQ-SUITE`. It refuses when one of the
five inputs is absent or a digest differs.

## Licence

Qocq is licensed under AGPLv3. The full licence text is in `LICENSE`. The
vendored decoder files come from
[quint-audit](https://github.com/Mimosa-Grove/quint-audit) at commit
`062bc72`; see `vendor/PROVENANCE.md`.

## AI assistance

The code in this repository was written with the assistance of a large language model and reviewed by its maintainer.
