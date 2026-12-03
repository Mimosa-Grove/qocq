#!/usr/bin/env janet
# Qocq pin gate: a moved statement and a missing pin are refused.
# Usage: strict scripts/pin-gate.janet [QOCQ_BIN]
# Prints END-MARKER-PIN-GATE. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")

(def qocq (or (get (script-args) 0) "_build/default/bin/main.exe"))
(def dir (string "/tmp/qocq-pin-gate-" (os/clock)))
(os/mkdir dir)
(def failures @[])

(defn copy [from to] (spit to (string (slurp from))))

(copy "test/fixtures/invariant-basics.qnt" (string dir "/invariant-basics.qnt"))
(copy "test/golden/invariant_basics.v" (string dir "/invariant_basics.v"))
(copy "test/golden/invariant_basics.pin" (string dir "/invariant_basics.pin"))
(copy "test/golden/invariant_basics.report" (string dir "/invariant_basics.report"))

# One run; the output goes to a file because sh-capture blanks a failing run.
(defn check [&opt extra]
  (def log (string dir "/check.log"))
  (def rc
    (sh (string qocq " emit --check " (or extra "") " --out " (sh-quote dir) " "
                (sh-quote (string dir "/invariant-basics.qnt"))
                " > " (sh-quote log) " 2>&1")))
  @[(string (slurp log)) rc])

(defn expect-code [out code what]
  (unless (string/find code out)
    (array/push failures (string what ": expected " code " in " out))))

# 1. A pin whose hash moved.
(copy "test/refusals/pin-moved.pin" (string dir "/invariant_basics.pin"))
(def [out1 rc1] (check))
(expect-code out1 "PIN-STATEMENT-MOVED" "moved pin")
(unless (not= rc1 0) (array/push failures (string "moved pin: expected non-zero exit, got " rc1)))

# 2. A pinned statement with no pin record.
(copy "test/refusals/pin-missing.pin" (string dir "/invariant_basics.pin"))
(def [out2 rc2] (check))
(expect-code out2 "PIN-MISSING" "missing pin")
(unless (not= rc2 0) (array/push failures (string "missing pin: expected non-zero exit, got " rc2)))

# 3. A hand-edited statement: the text moves, the pin does not.
(copy "test/golden/invariant_basics.pin" (string dir "/invariant_basics.pin"))
(def v-path (string dir "/invariant_basics.v"))
(def v (string (slurp v-path)))
(spit v-path
      (string/replace-all "Reachable s -> capacityNonNegative s."
                          "Reachable s -> servedBound s." v))
(def [out3 rc3] (check))
(expect-code out3 "PIN-STATEMENT-MOVED" "hand-edited statement")
(unless (not= rc3 0) (array/push failures (string "hand-edited statement: expected non-zero exit, got " rc3)))

# 4. A shifted statement in the strengthened tree, checked with its companion.
(def sdir (string dir "/strengthened"))
(os/mkdir sdir)
(copy "test/refusals/companion-missing.qnt" (string dir "/companion-missing.qnt"))
(copy "test/refusals/companion-missing-strength.qnt" (string dir "/companion-missing-strength.qnt"))
(each f (os/dir "test/strengthened")
  (copy (string "test/strengthened/" f) (string sdir "/" f)))
(def spin (string (slurp (string sdir "/companion_missing.pin"))))
(def scells (string/split " " (string/trim spin)))
(def sflip (string (if (= (get (get scells 1) 0) 48) "1" "0") (string/slice (get scells 1) 1)))
(spit (string sdir "/companion_missing.pin") (string (get scells 0) " " sflip "\n"))
(def slog (string dir "/strengthened-check.log"))
(def src
  (sh (string qocq " emit --check --strengthen " (sh-quote (string dir "/companion-missing-strength.qnt"))
              " --out " (sh-quote sdir) " " (sh-quote (string dir "/companion-missing.qnt"))
              " > " (sh-quote slog) " 2>&1")))
(def sout (string (slurp slog)))
(expect-code sout "PIN-STATEMENT-MOVED" "strengthened pin")
(unless (not= src 0) (array/push failures (string "strengthened pin: expected non-zero exit, got " src)))

(each f (os/dir dir)
  (def st (os/stat (string dir "/" f)))
  (when (and st (not= (get st :mode) :directory)) (os/rm (string dir "/" f))))
(each f (os/dir sdir) (os/rm (string sdir "/" f)))
(os/rmdir sdir)
(os/rmdir dir)

(if (empty? failures)
  (do (print "PIN-GATE moved=refused missing=refused edit=refused strengthened=refused")
      (print "END-MARKER-PIN-GATE pass"))
  (do (each f failures (print (string "PIN-GATE-FAIL " f)))
      (print "END-MARKER-PIN-GATE fail")
      (os/exit 1)))
