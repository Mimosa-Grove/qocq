#!/usr/bin/env janet
# Qocq marker cells: the plain `def` and plain `val` census markers, and a
# mutation proving the plain `def` marker decides a table cell, plus a mutation
# proving the nested-`any` marker decides the `ecdf-ks` cell.
# Licence: AGPL-3.0-or-later.
# Why: section 9.3's markers decide table cells. A curated cell could pass while
# the derivation read nothing, so the cells assert both the marker lines and the
# derived verdict, and one mutation makes the def marker's absence visible and
# another makes the nested-`any` marker's absence visible.
# Usage: strict scripts/marker-cells.janet \
#          [REQUIREMENTS] [CORPUS_ROOT]
# Prints MARKER-CELL lines, MUTATION, END-MARKER-MARKERS; exit 1 on any miss.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def args (script-args))
(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def corpus-root (or (get args 1) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(var failures 0)

(defn/typed census {:args [:string] :ret :tuple} [req]
  "the census exit code and its combined output for one contract file"
  (def log (string "/tmp/qocq-markers-" (string (gensym)) ".log"))
  (def cmd (string "strict scripts/census.janet "
                   (sh-quote corpus-root) " " (sh-quote req)
                   " > " (sh-quote log) " 2>&1"))
  (def rc (sh cmd))
  (def out (string (slurp log)))
  (os/rm log)
  [rc out])

(defn/typed has-line? {:args [:string :string] :ret :boolean} [out pat]
  "true when out carries a line containing pat"
  (not (nil? (string/find pat out))))

(defn/typed cells {:args [:string] :ret :array} [line]
  "markdown row cells, trimmed"
  (def out @[])
  (each c (string/split "|" line)
    (def t (string/trim c))
    (unless (empty? t) (array/push out t)))
  out)

(defn/typed mutate-row {:args [:string] :ret :string} [text]
  "requirements text with the identifier-edges row flipped to emit"
  (def out (buffer/new (length text)))
  (var done false)
  (each line (string/split "\n" text)
    (def cs (cells line))
    (if (and (not done) (= (get cs 0) "synthetic/identifier-edges.qnt"))
      (do
        (buffer/push-string out
                            "| synthetic/identifier-edges.qnt | emit | - | 1 invariant, 1 observation |")
        (set done true))
      (buffer/push-string out line))
    (buffer/push-byte out 10))
  (unless done (error "no identifier-edges row found to mutate"))
  (string out))

(defn/typed mutate-ecdf-row {:args [:string] :ret :string} [text]
  "requirements text with the ecdf-ks row flipped to emit"
  (def out (buffer/new (length text)))
  (var done false)
  (each line (string/split "\n" text)
    (def cs (cells line))
    (if (and (not done) (= (get cs 0) "real/janet-stats/specs/ecdf-ks.qnt"))
      (do
        (buffer/push-string out
                            "| real/janet-stats/specs/ecdf-ks.qnt | emit | - | 5 |")
        (set done true))
      (buffer/push-string out line))
    (buffer/push-byte out 10))
  (unless done (error "no ecdf-ks row found to mutate"))
  (string out))

(def [clean-rc clean-out] (census req-path))
(unless (= clean-rc 0)
  (printf "FAIL clean census rc=%d" clean-rc)
  (++ failures))

# Cell 1: the plain def marker is visible on identifier-edges.
(def def-line "MARKER synthetic/identifier-edges.qnt def=2 val=3 run=0 valset=1")
(if (has-line? clean-out def-line)
  (printf "MARKER-CELL def identifier-edges ok")
  (do (printf "FAIL marker line missing: %s" def-line) (++ failures)))

# Cell 2: the plain val marker is visible on an emit row, and no def marker is.
(def val-line "MARKER real/janet-num/specs/impl-resolution.qnt def=0 val=7")
(if (has-line? clean-out val-line)
  (printf "MARKER-CELL val impl-resolution ok")
  (do (printf "FAIL marker line missing: %s" val-line) (++ failures)))

# Cell 3: the table's derived cells agree and the def refusal is counted.
# The emit count follows the census delta.
(if (has-line? clean-out "DERIVE rows=75 diff=0 emit=6")
  (printf "MARKER-CELL derive diff=0 emit=6 ok")
  (do (printf "FAIL derivation line missing: DERIVE rows=75 diff=0 emit=6")
      (++ failures)))

# Cell 4: mutation. Flip the row to emit; the def marker must fail the census.
(def text (string (slurp req-path)))
(def tmp (string "/tmp/qocq-markers-" (string (gensym)) ".md"))
(spit tmp (mutate-row text))
(def [mut-rc mut-out] (census tmp))
(os/rm tmp)
(def mut-caught (and (not= mut-rc 0)
                     (has-line? mut-out "DIFF synthetic/identifier-edges.qnt")))
(printf "MUTATION mutated=%s census_rc=%d caught=%s"
        "identifier-edges-row-emit" mut-rc (if mut-caught "yes" "no"))
(unless mut-caught
  (printf "FAIL the def-marker mutation was not caught")
  (++ failures))

# Cell 5: mutation. Flip the ecdf-ks row to emit; the nested-`any` marker must
# fail the census, so the marker decides that cell.
(def ecdf-text (string (slurp req-path)))
(def ecdf-tmp (string "/tmp/qocq-markers-" (string (gensym)) ".md"))
(spit ecdf-tmp (mutate-ecdf-row ecdf-text))
(def [na-rc na-out] (census ecdf-tmp))
(os/rm ecdf-tmp)
(def na-caught (and (not= na-rc 0)
                    (has-line? na-out "DIFF real/janet-stats/specs/ecdf-ks.qnt")))
(printf "MUTATION mutated=%s census_rc=%d caught=%s"
        "ecdf-ks-row-emit" na-rc (if na-caught "yes" "no"))
(unless na-caught
  (printf "FAIL the nested-any marker mutation was not caught")
  (++ failures))

(printf "MARKER-CELLS failures=%d" failures)
(print "END-MARKER-MARKERS")
(if (= failures 0) (print "RESULT: pass") (os/exit 1))
