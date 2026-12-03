#!/usr/bin/env janet
# Qocq emitted-tree build and assumptions gate (AC-1, AC-6).
# Usage: strict scripts/compile-emitted.janet \
#          [GOLDEN_DIR]
# Prints per-file rc lines, END-MARKER-QOCQ-BUILD worst_rc=0 and
# END-MARKER-ASSUMPTIONS. Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")

(def golden (or (get (script-args) 0) "test/golden"))
(def rocq (or (get (os/environ) "QOCQ_ROCQ") "rocq"))
(def q (string " -Q lib \"\""))
(def dir (string "/tmp/qocq-build-" (os/clock)))
(os/mkdir dir)
(def failures @[])
(var worst 0)

(defn rc-of [cmd]
  (sh cmd))

(defn compile-file [src &opt name]
  (def out (string dir "/" (or name (let [parts (string/split "/" src)] (get parts (dec (length parts)))))))
  (spit out (string (slurp src)))
  (def rc (rc-of (string rocq " compile" q " " (sh-quote out))))
  (def vo (string/replace-all ".v" ".vo" out))
  (def vo-ok (os/stat vo))
  (unless (zero? rc) (array/push failures (string src ": rc=" rc)))
  (unless vo-ok (array/push failures (string src ": no .vo")))
  (set worst (if (> rc worst) rc worst))
  (print (string "rocq compile rc=" rc " vo=" (if vo-ok "present" "absent") " file=" src))
  out)

(def sem-rc (rc-of (string rocq " compile -Q lib \"\" lib/quint_semantics.v")))
(unless (zero? sem-rc) (array/push failures (string "quint_semantics.v: rc=" sem-rc)))
(print (string "rocq compile rc=" sem-rc " semantics=" "lib/quint_semantics.v"))
(def proved (compile-file (string golden "/invariant_basics.v")))

# The strengthened tree: the proved file and its obligation file. Rocq takes a
# file name as a module identifier, so the dotted obligation name is compiled
# through a copy with a valid identifier.
(var n 0)
(each f (os/dir "test/strengthened")
  (def src (string "test/strengthened/" f))
  (cond
    (string/has-suffix? ".obligations.v" f)
    (do (++ n) (compile-file src (string "Obligations" n ".v")))
    (string/has-suffix? ".v" f)
    (compile-file src)))

(def text (string (slurp proved)))

# AC-6: neither token appears anywhere in the emitted tree, not just in the
# proved file.
(each d ["test/golden" "test/strengthened"]
  (each f (os/dir d)
    (when (string/has-suffix? ".v" f)
      (def body (string (slurp (string d "/" f))))
      (when (string/find "Admitted" body)
        (array/push failures (string d "/" f ": Admitted token")))
      (when (string/find "Axiom" body)
        (array/push failures (string d "/" f ": Axiom token"))))))

# Every pinned shape statement's theorem must be closed under the global
# context. The refutation shape's counterexample lemma is a generated
# artefact of the proved file, so it is a subject too (section 6.5).
(def names @[])
(each line (string/split "\n" text)
  (def t (string/trim line))
  (when (or (string/has-prefix? "Lemma " t) (string/has-prefix? "Theorem " t))
    (def name (get (string/split " " t) 1))
    (when (or (string/has-suffix? "_reachable" name)
              (string/has-suffix? "_refuted" name)
              (string/has-suffix? "_holds" name)
              (string/has-suffix? "_counterexample" name)
              (string/has-suffix? "_obligation" name))
      (array/push names name))))
(when (empty? names) (array/push failures "no pinned statements found"))

(def assumption-file (string dir "/Assumptions.v"))
(def assumption-scratch (buffer/new (length text)))
(buffer/push assumption-scratch text)
(each n names
  (buffer/push assumption-scratch (string "\nPrint Assumptions " n ".")))
(spit assumption-file (string assumption-scratch))
(def a-log (string dir "/assumptions.log"))
(def a-rc (rc-of (string rocq " compile" q " " (sh-quote assumption-file) " > " (sh-quote a-log) " 2>&1")))
(def a-out (string (slurp a-log)))
(def closed (length (filter |(= $ "Closed under the global context") (string/split "\n" a-out))))
(unless (zero? a-rc) (array/push failures (string "assumptions compile rc=" a-rc)))
(unless (= closed (length names))
  (array/push failures (string "Closed under the global context " closed "/" (length names))))

(each f (os/dir dir) (os/rm (string dir "/" f)))
(os/rmdir dir)

(if (empty? failures)
  (do (print (string "ROCQ-BUILD worst_rc=" worst))
      (print "END-MARKER-QOCQ-BUILD worst_rc=0")
      (print (string "ASSUMPTIONS closed=" closed " statements=" (length names)))
      (print "END-MARKER-ASSUMPTIONS"))
  (do (each f failures (print (string "BUILD-FAIL " f)))
      (print "END-MARKER-QOCQ-BUILD fail")
      (print "END-MARKER-ASSUMPTIONS fail")
      (os/exit 1)))
