#!/usr/bin/env janet
# Qocq golden gate (AC-4, AC-8): each fixture matches its artefact kind.
# Usage: strict scripts/golden-check.janet \
#          [CORPUS_ROOT] [QOCQ_BIN]
# Prints END-MARKER-GOLDEN. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")

(def corpus (or (get (script-args) 0) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def qocq* (or (get (script-args) 1) "_build/default/bin/main.exe"))
(def qocq (if (string/has-prefix? "/" qocq*) qocq* (string (os/cwd) "/" qocq*)))
(def dir (string "/tmp/qocq-golden-" (os/clock)))
(os/mkdir dir)
(def failures @[])

# The fixture copy is the golden test's pinned input, byte for byte.
(def contract-digest "b8231466d608c860f058b6a0198147a7ebf0ec0d4c532c75d9f80a6ee6c8344a")
(def fixture-digest (string (sh-capture (string "sha256sum test/fixtures/invariant-basics.qnt"))))
(unless (string/find contract-digest fixture-digest)
  (array/push failures "test/fixtures/invariant-basics.qnt digest differs from the contract pin"))

(each f [["invariant_basics.v" "emit"] ["invariant_basics.pin" "emit"] ["invariant_basics.report" "emit"]]
  (unless (os/stat (string "test/golden/" (get f 0)))
    (array/push failures (string "missing golden " (get f 0)))))

(def cases
  [["real/quint-audit/spec/rundisc.qnt" "rundisc" "refuse"]
   ["third-party/quint/two_phase_commit_modules.qnt" "two_phase_commit_modules" "refuse"]])

(each [rel stem kind] cases
  (def rc (sh (string "cd " (sh-quote corpus) " && " (sh-quote qocq) " emit --out "
                       (sh-quote dir) " " (sh-quote rel) " > " (sh-quote (string dir "/emit.log")) " 2>&1")))
  (def report-path (string dir "/" stem ".report"))
  (def want-path (string "test/golden/" stem ".report"))
  (def got (if (os/stat report-path) (string (slurp report-path)) ""))
  (def want (string (slurp want-path)))
  (unless (= got want)
    (array/push failures (string stem ": report differs; got " got "want " want)))
  (when (= kind "refuse")
    (when (os/stat (string dir "/" stem ".v"))
      (array/push failures (string stem ": a refused entry wrote a .v"))))
  (print (string "GOLDEN " stem " kind=" kind " rc=" rc))
  (each f (os/dir dir) (os/rm (string dir "/" f))))

(os/rmdir dir)

(if (empty? failures)
  (do (print "GOLDEN fixtures=3 reports=2") (print "END-MARKER-GOLDEN pass"))
  (do (each f failures (print (string "GOLDEN-FAIL " f)))
      (print "END-MARKER-GOLDEN fail")
      (os/exit 1)))
