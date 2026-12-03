#!/usr/bin/env janet
# Qocq corpus sweep: the emitter's classification against requirements 9.3.
# Usage: strict scripts/sweep.janet \
#          [CORPUS_ROOT] [REQUIREMENTS] [QOCQ_BIN]
# Defaults: CORPUS_ROOT=$HOME/development/quint-corpus/corpus,
#           REQUIREMENTS=the contract file, QOCQ_BIN=_build/default/bin/main.exe.
# Writes sweep.tsv beside the repository root and prints END-MARKER-SWEEP.
# Licence: AGPL-3.0-or-later.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def root (or (get (script-args) 0) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def req-path (or (get (script-args) 1) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def qocq (or (get (script-args) 2) "_build/default/bin/main.exe"))

(defn/typed trim-pipes {:args [:string] :ret :array} [line]
  (def cells @[])
  (each c (string/split "|" line)
    (def t (string/trim c))
    (unless (empty? t) (array/push cells t)))
  cells)

(defn/typed table-rows {:args [:string] :ret :array} [text]
  (def rows @[])
  (each line (string/split "\n" text)
    (def t (string/trim line))
    (when (or (string/has-prefix? "| real/" t)
              (string/has-prefix? "| synthetic/" t)
              (string/has-prefix? "| third-party/" t))
      (array/push rows (trim-pipes t))))
  rows)

(defn/typed classify {:args [:string] :ret :array} [path]
  (def out (sh-capture (string qocq " classify " (sh-quote path))))
  (def cells (string/split "\t" (string/trim out)))
  (if (>= (length cells) 3)
    @[(get cells 1) (get cells 2)]
    @["error" out]))

(def rows (table-rows (slurp-string req-path)))
(var mismatches 0)
(def tsv @["path\tverdict\tcode"])
(each row rows
  (def rel (get row 0))
  (def want-verdict (get row 1))
  (def want-code (get row 2))
  (def path (string root "/" rel))
  (def got (classify path))
  (array/push tsv (string rel "\t" (get got 0) "\t" (get got 1)))
  (unless (and (= (get got 0) want-verdict) (= (get got 1) want-code))
    (++ mismatches)
    (print (string "SWEEP-MISMATCH " rel " want=" want-verdict "/" want-code
                   " got=" (get got 0) "/" (get got 1)))))
(spit "sweep.tsv" (string (string/join tsv "\n") "\n"))
(print (string "SWEEP rows=" (length rows) " mismatches=" mismatches))
(if (zero? mismatches)
  (do (print "RESULT: pass") (print "END-MARKER-SWEEP pass"))
  (do (print "RESULT: fail") (print "END-MARKER-SWEEP fail") (os/exit 1)))
