#!/usr/bin/env janet
# Qocq duplicate-assignment cell: the duplicate-assignment refusal and its
# fixture.
# Licence: AGPL-3.0-or-later.
# Why: section 5.1's paragraph disposed a body that assigns one variable twice
# as a Quint typecheck refusal (QNT202), but the contract's own QNT200 handling
# (the R-PARAM row) classifies parse-carried, typecheck-failing shapes as Qocq
# refusals. The contract refuses the shape at R-CONSTRUCT and states the
# paragraph clause, the rank-14 item, the fixture, the 9.3 subject and the AC-7
# clause. The cell fails while the wording is absent, a stale disposal survives,
# the fixture is missing or does not carry the shape, or the fixture does not
# parse under either Quint version.
# Usage: strict scripts/duplicate-assignment-cells.janet \
#          [REQUIREMENTS]
# Prints one line per assertion and END-MARKER-DUPLICATE-ASSIGNMENT; exit 1 on a miss.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def args (script-args))
(def req-path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))

(def text (string (slurp req-path)))

# Phrase checks read the text with every whitespace run collapsed to one
# space, so a phrase may wrap across lines.
(defn/typed normalise {:args [:string] :ret :string} [t]
  "the text with newlines flattened and space runs collapsed"
  (def flat (string/replace-all "\n" " " t))
  (string/join (filter |(not (empty? $)) (string/split " " flat)) " "))

(def flat (normalise text))

(var failures 0)

(defn/typed present? {:args [:string] :ret :boolean} [phrase]
  "true when the requirements text carries the phrase"
  (not (nil? (string/find phrase flat))))

(defn/typed absent? {:args [:string] :ret :boolean} [phrase]
  "true when the requirements text no longer carries the phrase"
  (nil? (string/find phrase flat)))

(defn/typed check {:args [:string :string] :ret :boolean} [what phrase]
  "print one assertion's result and count a miss"
  (if (present? phrase)
    (do (printf "DUPLICATE-ASSIGNMENT %s ok" what) true)
    (do (printf "FAIL %s: missing %s" what phrase) (++ failures) false)))

(defn/typed check-absent {:args [:string :string] :ret :boolean} [what phrase]
  "print one dead-phrase assertion's result and count a hit"
  (if (absent? phrase)
    (do (printf "DUPLICATE-ASSIGNMENT %s ok" what) true)
    (do (printf "FAIL %s: dead phrase survives: %s" what phrase) (++ failures) false)))

# Section 5.1: the clause that refuses the duplicate-update body.
(check "5.1-paragraph-class"
       "A body that writes two updates of one variable is a second class")
(check "5.1-paragraph-row-reading"
       "the rows admit one assignment per variable")
(check "5.1-paragraph-54"
       "section 5.4 states no next-state construction for two updates of one variable")
(check "5.1-paragraph-fixture"
       "`test/refusals/duplicate-assignment.qnt` is the subject section 9.3 names for the shape")
(check "5.1-paragraph-qnt202-evidence"
       "Quint refuses it at typecheck (`QNT202`, multiple updates of one variable)")
(check "5.1-paragraph-parse-carried"
       "the shape is parse-carried, so the refusal is the classification's")

# Section 5.5: the shape joins rank 14's including list. The rank-14 text
# reads "an action body", covering the init sibling.
(check "5.5-rank14-shape"
       "an action body that assigns one variable twice (section 5.1)")

# Section 9.3: the fixture paragraph and the parse-carried statement.
(check "9.3-fixture-paragraph"
       "The duplicate-assignment refusal of section 5.1 has its own subject")
(check "9.3-parse-carried"
       "`quint typecheck` reports QNT202 (multiple updates of one variable)")

# AC-7: the construct clause's fixture is a named subject.
(check "8-ac7-subject"
       "each `R-CONSTRUCT` construct clause that no corpus entry carries")

# The stale disposal is absent.
(check-absent "5.1-dead-disposal" "so no Qocq refusal arises")
(check-absent "5.1-dead-outside"
              "A body that assigns one variable twice is outside this decision")

(defn/typed dirname {:args [:string] :ret :string} [p]
  "the directory part of a path, '.' when there is none"
  (def parts (string/split "/" p))
  (if (> (length parts) 1)
    (string/join (slice parts 0 (dec (length parts))) "/")
    "."))

(def script-file (or (dyn :current-file) (error "duplicate-assignment: no current file")))
(def repo-root (dirname (dirname script-file)))
(def fixture-rel "test/refusals/duplicate-assignment.qnt")
(def fixture-path (string repo-root "/" fixture-rel))
(def fixture-stat (os/stat fixture-path))

# The fixture: it exists and carries the duplicate-update shape.
(when (nil? fixture-stat)
  (printf "FAIL fixture-existence: %s is missing" fixture-rel)
  (++ failures))

(when (not (nil? fixture-stat))
  (printf "DUPLICATE-ASSIGNMENT fixture-existence ok")
  (def body (string (slurp fixture-path)))
  (def shape-ok
    (and (not (nil? (string/find "var x: int" body)))
         (not (nil? (string/find "var y: int" body)))
         (not (nil? (string/find "x' = x + 1" body)))
         (not (nil? (string/find "x' = x + 2" body)))
         (not (nil? (string/find "y' = y" body)))))
  (if shape-ok
    (printf "DUPLICATE-ASSIGNMENT fixture-shape ok")
    (do (printf "FAIL fixture-shape: %s does not carry the duplicate-update shape"
                fixture-rel)
        (++ failures))))

# Parse-carried: the fixture parses and Quint refuses it at typecheck with
# QNT202 (never a parse failure). The failing typecheck exits non-zero, so its
# output is captured through a temp file, not sh-capture (which returns "" on a
# failing command).
(defn/typed parse-carried? {:args [:string :string] :ret :boolean} [bin path]
  "true when BIN parses the fixture and reports QNT202 at typecheck"
  (def tmp (string "/tmp/qocq-f22-" (string (os/clock)) "-"
                   (string (gensym)) ".log"))
  (sh (string bin " typecheck " (sh-quote path) " > " (sh-quote tmp) " 2>&1"))
  (def out (string (slurp tmp)))
  (os/rm tmp)
  (and (not (nil? (string/find "QNT202" out)))
       (nil? (string/find "parsing failed" out))))

(when (not (nil? fixture-stat))
  (each bin ["quint" "quint-0.34"]
    (if (parse-carried? bin fixture-path)
      (printf "DUPLICATE-ASSIGNMENT fixture-parse-carried %s ok" bin)
      (do (printf "FAIL fixture-parse-carried: %s does not parse to a QNT202 under %s"
                  fixture-rel bin)
          (++ failures)))))

(printf "DUPLICATE-ASSIGNMENT failures=%d" failures)
(if (= failures 0) (print "RESULT: pass") (print "RESULT: fail"))
(print "END-MARKER-DUPLICATE-ASSIGNMENT")
(if (not= failures 0) (os/exit 1))
