#!/usr/bin/env janet
# Qocq NOTE-leg mutation test: a BOGUS refuse note must fail the census.
# Licence: AGPL-3.0-or-later.
# Why: section 9.3's refuse notes are derived cells; this cell proves the
# derivation bites, the one class a curated cell used to hide.
# Usage: strict scripts/note-leg-test.janet \
#          [REQUIREMENTS] [CORPUS_ROOT]
# Prints MUTATION mutated=<path> census_rc=<n> note_diff=<yes|no> and
# END-MARKER-NOTE-LEG; exit 1 when the mutation is not caught.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def args (script-args))
(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def corpus-root (or (get args 1) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))

(defn/typed cells {:args [:string] :ret :array} [line]
  "markdown row cells, trimmed"
  (def out @[])
  (each c (string/split "|" line)
    (def t (string/trim c))
    (unless (empty? t) (array/push out t)))
  out)

(defn/typed mutate {:args [:string] :ret :string} [text]
  "requirements text with the first refuse row's note replaced by BOGUS-NOTE"
  (def out (buffer/new (length text)))
  (var done false)
  (each line (string/split "\n" text)
    (def t (string/trim line))
    (def row? (or (string/has-prefix? "| real/" t)
                  (string/has-prefix? "| synthetic/" t)
                  (string/has-prefix? "| third-party/" t)))
    (if (and (not done) row?)
      (let [cs (cells t)]
        (if (= (get cs 1) "refuse")
          (do
            (buffer/push-string out
                                (string "| " (get cs 0) " | " (get cs 1) " | "
                                        (get cs 2) " | BOGUS-NOTE |"))
            (set done true))
          (buffer/push-string out line)))
      (buffer/push-string out line))
    (buffer/push-byte out 10))
  (unless done (error "no refuse row found to mutate"))
  (string out))

(def text (string (slurp req-path)))
(def mutated (mutate text))
(def tmp (string "/tmp/qocq-noteleg-" (string (gensym))))
(def log (string tmp ".log"))
(spit tmp mutated)
(def cmd (string "strict scripts/census.janet "
                 (sh-quote corpus-root) " " (sh-quote tmp)
                 " > " (sh-quote log) " 2>&1"))
(def rc (sh cmd))
(def out (string (slurp log)))
(def caught (not (nil? (string/find "NOTE-DIFF" out))))
(printf "MUTATION mutated=%s census_rc=%d note_diff=%s"
        tmp rc (if caught "yes" "no"))
(os/rm tmp)
(os/rm log)
(print "END-MARKER-NOTE-LEG")
(if (and (not= rc 0) caught) nil (os/exit 1))
