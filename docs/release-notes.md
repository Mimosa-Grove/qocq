# Release notes

## 0.2.1

The test harness skips the decoder cells when the `quint` binary is not on `PATH`.

Compatibility. No interface change. The committed artefacts change only in the version line of their headers.

## 0.2.0

Qocq 0.2.0 replaces the Janet test harness with a native OCaml harness. The
emitter and the acceptance checks keep the 0.1.0 behaviour.

Changes in this release:

- The test harness is native. The 29 Janet scripts are removed. The suite
  drives the gate binary at `harness/qocq_gate.exe`. The README's Tests
  section names the OCaml toolchain. The gate binary dispatches every
  instrument the suite runs.
- The census instrument moved from `scripts/census.janet` to
  `harness/census.ml`. Four citations carry its new digest. One citation is
  the acceptance contract's section 9.3 record. Three citations are
  specification-set rows: `slot-table.md` row GOT-S14, `00-scope.md` row D-S8
  and `01-contract.md` section 8. The instrument digest is in
  `instruments.jdn`, and the three rows are in `spec-set.jdn`.
- Compatibility. A consumer that pins the specification-set digest must
  re-pin. The changed files are `slot-table.md`, `00-scope.md` and
  `01-contract.md`. The new values are in `spec-set.jdn`.
- No behaviour changes beyond the version string. The emitter, the classifier
  and the acceptance core are byte-identical to 0.1.0 apart from the version
  constant. The committed artefacts regenerate byte-identical apart from the
  version line in their headers.
