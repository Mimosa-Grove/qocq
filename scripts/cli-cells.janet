#!/usr/bin/env janet
# Qocq CLI boundary cells: the default output directory, the
# fail-closed toolchain and the comment inside a pinned statement.
# Usage: strict scripts/cli-cells.janet [QOCQ_BIN]
# Prints END-MARKER-CLI-CELLS. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def qocq*
  (or (get (script-args) 0) "_build/default/bin/main.exe"))
(def qocq (if (string/has-prefix? "/" qocq*) qocq* (string (os/cwd) "/" qocq*)))
(def tmp (string "/tmp/qocq-cli-" (string (os/clock))))
(os/mkdir tmp)
(def failures @[])

(defn/typed check {:args [:string :boolean] :ret :nil} [name ok]
  "record one cell's verdict"
  (unless ok (array/push failures name))
  (print (string "CLI " name " " (if ok "pass" "fail"))))

(defn/typed copy {:args [:string :string] :ret :nil} [from to]
  "copy one file's bytes"
  (spit to (string (slurp from))))

(defn/typed run-in {:args [:string :string] :ret :number} [dir cmd]
  "run a command with dir as the working directory, output to out.log"
  (sh (string "cd " (sh-quote dir) " && " cmd " > " (sh-quote (string dir "/out.log"))
              " 2>&1")))

(defn/typed read-out {:args [:string] :ret :string} [dir]
  "the last run's captured output"
  (string (slurp (string dir "/out.log"))))

# ---- the default output directory -----------------------------
(def spec-dir (string tmp "/spec"))
(os/mkdir spec-dir)
(spit (string spec-dir "/mix.qnt")
      `module Mix {
  var n: int

  action init = all { n' = 0 }
  action bump = all { n' = n + 1 }
  action step = any { bump }

  invariant nonNegative = n >= 0
}
`)
(def spec-rc
  (sh (string (sh-quote qocq) " emit " (sh-quote (string spec-dir "/mix.qnt"))
              " > " (sh-quote (string tmp "/default_out.log")) " 2>&1")))
(check "default_out_exit" (zero? spec-rc))
(check "default_out_v" (not (nil? (os/stat (string spec-dir "/mix.v")))))
(check "default_out_pin" (not (nil? (os/stat (string spec-dir "/mix.pin")))))
(check "default_out_report" (not (nil? (os/stat (string spec-dir "/mix.report")))))

# ---- a prover that cannot run writes no artefact ----------------
(def noproc-dir (string tmp "/noproc"))
(os/mkdir noproc-dir)
(def noproc-log (string tmp "/noproc.log"))
(def noproc-rc
  (sh (string "QOCQ_ROCQ=/nonexistent/rocq " (sh-quote qocq) " emit --out "
              (sh-quote noproc-dir) " " (sh-quote "test/fixtures/invariant-basics.qnt")
              " > " (sh-quote noproc-log) " 2>&1")))
(check "prover_missing_nonzero" (not (zero? noproc-rc)))
(check "prover_missing_no_artefact" (empty? (os/dir noproc-dir)))

# ---- a comment inside a pinned statement is drift, not a move ---
# The spec path stays the committed one, so the header and the pins still
# match: the only difference is the injected comment.
(def pin-dir (string tmp "/pin"))
(os/mkdir pin-dir)
(copy "test/golden/invariant_basics.v" (string pin-dir "/invariant_basics.v"))
(copy "test/golden/invariant_basics.pin" (string pin-dir "/invariant_basics.pin"))
(copy "test/golden/invariant_basics.report" (string pin-dir "/invariant_basics.report"))
(def original (string (slurp (string pin-dir "/invariant_basics.v"))))
(spit (string pin-dir "/invariant_basics.v")
      (string/replace-all "reviewedByHand s." "reviewedByHand (* note *) s." original))
(def pin-log (string pin-dir "/out.log"))
(def pin-rc
  (sh (string (sh-quote qocq) " emit --check --out " (sh-quote pin-dir)
              " test/fixtures/invariant-basics.qnt > " (sh-quote pin-log) " 2>&1")))
(def pin-out (string (slurp pin-log)))
(check "comment_drift_drift" (and (not (zero? pin-rc)) (not (nil? (string/find "DRIFT" pin-out)))))
(check "comment_drift_no_move" (nil? (string/find "PIN-STATEMENT-MOVED" pin-out)))

# ---- the semantics artefact is a prerequisite -----------
# The suite compiles lib/quint_semantics.vo before any emitting leg, so the
# artefact is present here in a fresh clone: its absence is the ordering defect.
# With the artefact absent one emit fails hard, never degrading its proofs to
# obligations, and writes no artefact.
(def sem "lib/quint_semantics.vo")
(def sem-bak (string tmp "/quint_semantics.vo.bak"))
(def tc-dir (string tmp "/toolchain"))
(def tc-log (string tmp "/toolchain.log"))
(check "semantics_present_artefact_present" (not (nil? (os/stat sem))))
(if (nil? (os/stat sem))
  nil
  (do
    (os/mkdir tc-dir)
    (copy sem sem-bak)
    (os/rm sem)
    (def tc-rc
      (sh (string (sh-quote qocq) " emit --out " (sh-quote tc-dir)
                  " test/fixtures/pin-order.qnt > " (sh-quote tc-log) " 2>&1")))
    (copy sem-bak sem)
    (os/rm sem-bak)
    (check "semantics_missing_exit2" (= tc-rc 2))
    (check "semantics_missing_no_artefact" (empty? (os/dir tc-dir)))
    (check "semantics_missing_names_the_class"
           (not (nil? (string/find "required library not on the load path"
                                   (string (slurp tc-log))))))))

# ---- escape exhaustion is a named diagnostic on every path -------
# The settlement bound is overridden so a cross-role fixture is driven past it.
# Every command reports the named reason, exits 2 and writes no artefact.
(def esc-dir (string tmp "/escape"))
(os/mkdir esc-dir)
(defn/typed escape-run {:args [:string :string] :ret :array} [tag cmd]
  "run one command under the overridden bound; return [rc output]"
  (def log (string esc-dir "/" tag ".log"))
  (def rc (sh (string "QOCQ_ESCAPE_BOUND=0 " cmd " > " (sh-quote log) " 2>&1")))
  @[rc (string (slurp log))])
(each [tag cmd]
  [["emit" (string (sh-quote qocq) " emit --out " (sh-quote (string esc-dir "/emit-out"))
                              " test/fixtures/type-var.qnt")]
   ["check" (string (sh-quote qocq) " emit --check --out "
                               (sh-quote (string esc-dir "/check-out"))
                               " test/fixtures/type-var.qnt")]
   ["classify" (string (sh-quote qocq) " classify test/fixtures/type-var.qnt")]
   ["report" (string (sh-quote qocq) " report test/fixtures/type-var.qnt")]]
  (def [rc out] (escape-run tag cmd))
  (check (string "escape_bound_" tag "_exit2") (= rc 2))
  (check (string "escape_bound_" tag "_named")
         (and (not (nil? (string/find "qocq: identifier escape did not settle within" out)))
              (not (nil? (string/find "rounds" out))))))
(check "escape_bound_emit_no_artefact"
       (or (nil? (os/stat (string esc-dir "/emit-out")))
           (empty? (os/dir (string esc-dir "/emit-out")))))

(sh (string "rm -rf " (sh-quote tmp)))

(if (empty? failures)
  (do (print "END-MARKER-CLI-CELLS pass"))
  (do (each f failures (print (string "CLI-FAIL " f)))
      (print "END-MARKER-CLI-CELLS fail")
      (os/exit 1)))
