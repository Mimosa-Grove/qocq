#!/usr/bin/env janet
# qocq family sweep instrument.
# Licence: AGPL-3.0-or-later.
# Why: the admit family, the names family, inline-code spans, count-with-list
# pairs and corpus body shapes are one standing check (instruments.jdn pins
# it).
# Usage: strict scripts/family-sweep.janet \
#          [REQUIREMENTS] [CORPUS_ROOT]
# Inputs: QOCQ_CONTRACT (the acceptance contract file), CORPUS_ROOT=
#           $HOME/development/quint-corpus/corpus.
# Prints FAMILY <name> lines, RESULT: pass|fail and END-MARKER-FAMILY.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def raw-args (script-args))
(def home (or (get (os/environ) "HOME") (error "HOME not set")))

(defn/typed dirname {:args [:string] :ret :string} [p]
  "the directory part of a path, '.' when there is none"
  (def parts (string/split "/" p))
  (if (> (length parts) 1)
    (string/join (slice parts 0 (dec (length parts))) "/")
    "."))

(def pos-args (filter |(not (string/has-prefix? "--" $)) raw-args))
(def contract (or (get pos-args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def corpus (or (get pos-args 1) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def script-file (or (dyn :current-file) (error "family-sweep: no current file")))
(def repo-root (dirname (dirname script-file)))
(def manifest (string repo-root "/instruments.jdn"))

(defn/typed read-manifest {:args [:string] :ret :struct} [p]
  "the family-sweep manifest entry; a missing entry or table fails closed"
  (def st (os/stat p))
  (if (nil? st)
    (errorf "manifest missing: %s" p)
    (do
      (def data (parse (string (slurp p))))
      (def entry (first (filter |(= (get $ :path) "scripts/family-sweep.janet")
                                (or (get data :instruments) @[]))))
      (if (nil? entry)
        (errorf "manifest %s has no family-sweep entry" p)
        (do
          (each k [:span-continuations :count-nouns]
            (unless (or (array? (get entry k)) (tuple? (get entry k)))
              (errorf "manifest %s: family-sweep entry has no %s table" p k)))
          entry)))))

(defn/typed word-char? {:args [:number] :ret :boolean} [b]
  "true for a letter, digit or underscore byte"
  (or (and (>= b 65) (<= b 90)) (and (>= b 97) (<= b 122))
      (and (>= b 48) (<= b 57)) (= b 95)))

(defn/typed word-at? {:args [:string :number :number] :ret :boolean} [s i n]
  "true when s at i, length n, stands on word boundaries"
  (def before (if (> i 0) (get s (dec i)) -1))
  (def after (if (< (+ i n) (length s)) (get s (+ i n)) -1))
  (and (not (and (>= before 0) (word-char? before)))
       (not (and (>= after 0) (word-char? after)))))

(defn/typed family {:args [:string :any] :ret :struct} [text toks]
  "whole-word token sites, the line count and the hit lines"
  (def token-sites @[])
  (def hit-lines @[])
  (var site-count 0)
  (var line-count 0)
  (var line-no 0)
  (each line (string/split "\n" text)
    (++ line-no)
    (var hit false)
    (each t toks
      (var at 0)
      (var go true)
      (while go
        (def j (string/find t line at))
        (if (nil? j)
          (set go false)
          (do
            (when (word-at? line j (length t))
              (++ site-count)
              (set hit true)
              (array/push token-sites t))
            (set at (+ j (length t)))))))
    (when hit
      (++ line-count)
      (array/push hit-lines [line-no line])))
  {:lines line-count :sites site-count :tokens token-sites :hits hit-lines})

(defn/typed tick-count {:args [:string] :ret :number} [line]
  "backtick bytes on a line"
  (var n 0)
  (each b (string/bytes line) (when (= b 96) (++ n)))
  n)

(defn/typed fence-line? {:args [:string] :ret :boolean} [line]
  "true when a trimmed line opens or closes a fenced block"
  (string/has-prefix? "```" (string/trim line)))

(defn/typed count-word {:args [:string] :ret :number} [w]
  "the integer a number word names, or -1; the grammar covers one to
  twenty (the enumeration-grammar class sweep)"
  (def table {"one" 1 "two" 2 "three" 3 "four" 4 "five" 5 "six" 6
              "seven" 7 "eight" 8 "nine" 9 "ten" 10 "eleven" 11 "twelve" 12
              "thirteen" 13 "fourteen" 14 "fifteen" 15 "sixteen" 16
              "seventeen" 17 "eighteen" 18 "nineteen" 19 "twenty" 20})
  (if (number? (scan-number w))
    (scan-number w)
    (get table (string/ascii-lower w) -1)))

(defn/typed ticked-names {:args [:string] :ret :number} [tail]
  "the run of backticked names starting at the tail's head, separated by
  commas or `and`; 0 when the tail does not open with a backtick run."
  (var s (string/trim tail))
  (var n 0)
  (var go true)
  (while go
    (if (not (string/has-prefix? "`" s))
      (set go false)
      (let [close (string/find "`" (string/slice s 1))]
        (if (nil? close)
          (set go false)
          (do
            (++ n)
            (set s (string/trim (string/slice s (+ close 2))))
            # serial comma+and stops the count; false-red, zero live; revisit on B4 touch
            (cond
              (string/has-prefix? "," s)
              (set s (string/trim (string/slice s 1)))
              (string/has-prefix? "and " s)
              (set s (string/trim (string/slice s 4)))
              (set go false)))))))
  n)

(defn/typed colon-segments {:args [:string] :ret :number} [tail]
  "enumerated items after a colon: semicolon segments, bullet/table rows,
  or a run of backticked comma names."
  (def lines (filter |(not (empty? (string/trim $))) (string/split "\n" tail)))
  (def bullets (length (filter |(string/has-prefix? "- " (string/trim $)) lines)))
  (def table-rows (length (filter |(and (string/has-prefix? "| " (string/trim $))
                                        (not (string/find "---" $)))
                                  lines)))
  (def semis (length (string/find-all ";" tail)))
  (def ticks (ticked-names tail))
  (cond
    (> bullets 0) bullets
    (> table-rows 0) table-rows
    (> semis 0) (+ semis 1)
    (> ticks 0) ticks
    :else 0))

(def number-words
  ["one" "two" "three" "four" "five" "six" "seven" "eight"
   "nine" "ten" "eleven" "twelve" "thirteen" "fourteen" "fifteen"
   "sixteen" "seventeen" "eighteen" "nineteen" "twenty"])

(defn/typed sentence-end {:args [:string :number] :ret :number} [s from]
  "the first sentence terminator from `from` as an exclusive end: a period
  followed by whitespace, a period at the paragraph end, or a markdown
  table cell separator. The cell separator ends the scan like a period
  because a count chain that crosses into the next table row is not one
  sentence."
  (var i from)
  (var stop (length s))
  (var go true)
  (while (and go (< i (length s)))
    (def c (get s i))
    (if (or (= c 124)
            (and (= c 46)
                 (or (= (inc i) (length s))
                     (let [nxt (get s (inc i))]
                       (or (= nxt 32) (= nxt 10) (= nxt 9))))))
      (do (set stop i) (set go false))
      (++ i)))
  stop)

(defn/typed b4-matches {:args [:string :any] :ret :array} [para nouns]
  "count-phrase hits that introduce a colon list: [word noun colon-at].
  The word is a number word or a run of digits; count-word reads either form. The noun and colon scans are bounded by
  the count sentence - from the count word to the next sentence-ending
  period (sentence-end) - never by a fixed character window; a count
  sentence with no colon list yields no candidate."
  (def out @[])
  (def seen @{})
  (def low (string/ascii-lower para))
  (each w number-words
    (var at 0)
    (var go true)
    (while go
      (def pat (string w " "))
      (def j (string/find pat low at))
      (if (nil? j)
        (set go false)
        (do
          (def stop (sentence-end low j))
          (each noun nouns
            (def k (string/find noun low j))
            (when (and k (< k stop))
              (def base (+ k (length noun)))
              (when (<= base stop)
                (def rel (string/find ":" low base))
                (when (and (not (nil? rel)) (< rel stop))
                  (def key (string j ":" noun))
                  (unless (get seen key)
                    (put seen key true)
                    (array/push out [w noun rel]))))))
          (set at (+ j (length pat)))))))
  # digit numerals: a run of digits followed by a count noun in the same
  # sentence, with a colon list, is a count phrase.
  (var dat 0)
  (var dgo true)
  (while dgo
    (var d -1)
    (var i dat)
    (while (and (= d -1) (< i (length low)))
      (if (and (>= (get low i) 48) (<= (get low i) 57))
        (set d i)
        (++ i)))
    (if (= d -1)
      (set dgo false)
      (do
        (var e d)
        (while (and (< e (length low)) (>= (get low e) 48) (<= (get low e) 57))
          (++ e))
        (def w (string/slice low d e))
        (def stop (sentence-end low d))
        (each noun nouns
          (def k (string/find noun low d))
          (when (and k (< k stop))
            (def base (+ k (length noun)))
            (when (<= base stop)
              (def rel (string/find ":" low base))
              (when (and (not (nil? rel)) (< rel stop))
                (def key (string d ":" noun))
                (unless (get seen key)
                  (put seen key true)
                  (array/push out [w noun rel]))))))
        (set dat e))))
  out)

(defn/typed b4-para {:args [:number :string :any] :ret :boolean} [start para nouns]
  "the count-with-list pairs inside one paragraph"
  (var ok true)
  (each [w noun colon-at] (b4-matches para nouns)
    (def stated (count-word w))
    (def enum (colon-segments (string/slice para (inc colon-at))))
    (when (> enum 0)
      (if (= stated enum)
        (printf "B4 %s count=%d enumerated=%d ok" noun stated enum)
        (do
          (printf "B4 FAIL %s stated=%d enumerated=%d line=%d"
                  noun stated enum (+ start 1))
          (set ok false)))))
  ok)

(defn/typed check-b4 {:args [:string :any] :ret :boolean} [text nouns]
  "count-with-list pairs over every paragraph"
  (var ok true)
  (def lines (string/split "\n" text))
  (var i 0)
  (while (< i (length lines))
    (while (and (< i (length lines)) (empty? (string/trim (get lines i))))
      (++ i))
    (when (< i (length lines))
      (def start i)
      (def buf (buffer/new 512))
      (while (and (< i (length lines)) (not (empty? (string/trim (get lines i)))))
        (buffer/push buf (get lines i) "\n")
        (++ i))
      (unless (b4-para start (string buf) nouns) (set ok false))))
  ok)

(defn/typed walk {:args [:string] :ret :array} [root]
  "relative paths of every .qnt file under root"
  (def out @[])
  (defn/typed rec {:args [:string :string] :ret :nil} [d rel]
    "recurse over a directory, collecting .qnt paths"
    (each e (sorted (os/dir (string d "/")))
      (def p (string d "/" e))
      (def st (os/stat p))
      (cond
        (nil? st) nil
        (= (get st :mode) :directory) (rec p (string rel e "/"))
        (string/has-suffix? ".qnt" e) (array/push out (string rel e)))))
  (rec root "")
  (sorted out))

(defn/typed skip-space {:args [:string :number] :ret :number} [s at]
  "the first index from at that is not whitespace"
  (var i at)
  (while (and (< i (length s))
              (or (= (get s i) 32) (= (get s i) 10) (= (get s i) 9)))
    (++ i))
  i)

(defn/typed run-word {:args [:string :number] :ret :string} [s at]
  "the run of letters starting at at"
  (var i at)
  (def b (buffer/new 16))
  (while (and (< i (length s))
              (or (and (>= (get s i) 97) (<= (get s i) 122))
                  (and (>= (get s i) 65) (<= (get s i) 90))))
    (buffer/push b (get s i))
    (++ i))
  (string b))

(defn/typed top-disj? {:args [:string :number :number] :ret :boolean} [s at lim]
  "true when the first brace group from at, searched before lim, carries a
  top-level |. The first-brace search never reads past lim - the start of
  the next action declaration - so a later action's braces are never
  classified as the init body."
  (def open (string/find "{" s at))
  (if (or (nil? open) (>= open lim)) false
    (do
      (var depth 0)
      (var i open)
      (var found false)
      (var go true)
      (while (and go (< i (length s)))
        (def c (get s i))
        (cond
          (= c 123) (set depth (+ depth 1))
          (= c 125) (do
                      (set depth (- depth 1))
                      (when (= depth 0) (set go false)))
          (and (= c 124) (= depth 1)) (set found true))
        (++ i))
      found)))

(defn/typed action-init-shape {:args [:string] :ret :string} [text]
  "conj, any or disj from the init action's top-level body; none when absent.
  The anchor matches `action init` only on identifier boundaries, so a longer
  identifier (`init5m0`, `initWith`) does not collide with it. The
  classification reads only the init declaration: the next
  `action ` start after it bounds both the `=` search and the brace-group
  search, and a body that is not a braced group or an all/any block returns
  other."
  (var i (string/find "action init" text))
  (while (and (not (nil? i)) (not (word-at? text i 11)))
    (set i (string/find "action init" text (+ i 1))))
  (if (nil? i) "none"
    (do
      (def na (string/find "action " text (+ i (length "action init"))))
      (def lim (if (nil? na) (length text) na))
      (def eq (string/find "=" text (+ i (length "action init"))))
      (if (or (nil? eq) (>= eq lim)) "other"
        (do
          (def p (skip-space text (+ eq 1)))
          (def w (run-word text p))
          (cond
            (= w "all") "conj"
            (= w "any") "any"
            (top-disj? text p lim) "disj"
            :else "other"))))))

(defn/typed verdict-table {:args [:string] :ret :table} [text]
  "corpus path to accept-table verdict, from the contract's census table"
  (def out @{})
  (each line (string/split "\n" text)
    (def t (string/trim line))
    (when (string/has-prefix? "| real/" t)
      (def cells (filter |(not (empty? $))
                         (map string/trim (string/split "|" t))))
      (when (>= (length cells) 2)
        (put out (get cells 0) (get cells 1)))))
  out)

(defn/typed check-b5 {:args [:string :string] :ret :boolean} [root contract-text]
  "corpus body shapes; an accepted file with a disjunctive init fails"
  (def st (os/stat root))
  (if (nil? st)
    (do (printf "B5 FAIL corpus root missing: %s" root) false)
    (do
      (def verdicts (verdict-table contract-text))
      (def files (walk root))
      (def counts @{:conj 0 :any 0 :disj 0 :other 0 :none 0
                    :def 0 :val 0 :setelem 0})
      (var ok true)
      (each f files
        (def text (string (slurp (string root "/" f))))
        (def shape (action-init-shape text))
        (put counts (keyword shape) (+ 1 (get counts (keyword shape) 0)))
        (when (and (or (= shape "any") (= shape "disj"))
                   (= (get verdicts f) "emit"))
          (printf "B5 FAIL accepted entry with a disjunctive init: %s" f)
          (set ok false))
        (each line (string/split "\n" text)
          (def t (string/trim line))
          (when (string/has-prefix? "def " t)
            (put counts :def (+ 1 (get counts :def 0))))
          (when (string/has-prefix? "val " t)
            (put counts :val (+ 1 (get counts :val 0))))
          (when (string/find "Set[" t)
            (put counts :setelem (+ 1 (get counts :setelem 0))))))
      (printf "B5 files=%d conj=%d any=%d disj=%d other=%d none=%d"
              (length files) (counts :conj) (counts :any) (counts :disj)
              (counts :other) (counts :none))
      (printf "B5 plain-def=%d plain-val=%d set-forms=%d"
              (counts :def) (counts :val) (counts :setelem))
      ok)))

(def text (string (slurp contract)))
(def entry (read-manifest manifest))

(printf "FAMILY manifest=%s" manifest)
(def admit-tok (family text ["Admitted"]))
(def admit-prose (family text ["admitting" "admitted" "admits" "admit"]))
(printf "B1 tokens=%d token-lines=%d prose=%d prose-lines=%d"
        (admit-tok :sites) (admit-tok :lines)
        (admit-prose :sites) (admit-prose :lines))
(each h (admit-tok :hits)
  (printf "B1 token line=%v %s" (get h 0) (get h 1)))
(each h (admit-prose :hits)
  (printf "B1 prose line=%v %s" (get h 0) (get h 1)))
(def names (family text ["names" "named" "naming" "name"]))
(printf "B2 names-lines=%d names-sites=%d" (names :lines) (names :sites))
(each h (names :hits)
  (printf "B2 name line=%v %s" (get h 0) (get h 1)))

(def span-cont (or (get entry :span-continuations) @[]))
(def lines (string/split "\n" text))
(var b3-ok true)
(var odd 0)
(var listed 0)
(var fenced 0)
(for i 0 (length lines)
  (def l (get lines i))
  (when (odd? (tick-count l))
    (++ odd)
    (cond
      (fence-line? l) (++ fenced)
      (or (some |(string/find $ l) span-cont)
          (and (> i 0) (some |(string/find $ (get lines (dec i))) span-cont)))
      (++ listed)
      :else
      (do
        (printf "B3 FAIL odd span unlisted line=%d text=%s" (+ i 1) l)
        (set b3-ok false)))))
(printf "B3 odd=%d listed=%d fenced=%d" odd listed fenced)

(def count-nouns (or (get entry :count-nouns) @[]))
(def b4-ok (check-b4 text count-nouns))
(def b5-ok (check-b5 corpus text))

(var ok true)
(unless (> (admit-tok :sites) 0) (set ok false))
(unless (> (names :sites) 0) (set ok false))
(unless b3-ok (set ok false))
(unless b4-ok (set ok false))
(unless b5-ok (set ok false))
(printf "RESULT: %s" (if ok "pass" "fail"))
(print "END-MARKER-FAMILY")
(os/exit (if ok 0 1))
