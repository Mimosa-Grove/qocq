#!/usr/bin/env janet
# Qocq corpus census: the requirements' acceptance table against the corpus.
# Usage: strict scripts/census.janet \
#          [CORPUS_ROOT] [REQUIREMENTS]
# Defaults: CORPUS_ROOT=$HOME/development/quint-corpus/corpus,
#           REQUIREMENTS=the contract file beside the repository root.
# Prints END-MARKER-CENSUS and RESULT: pass|fail.
#
# Digest cells (section 9.4) are recomputed from the corpus file, never from a
# record: a digest quoted out of an earlier outcome record is not evidence.
# Marker cells (section 9.3): plain `def`, plain `val` and `run` declarations
# are census-visible facts; the construct codes of section 5.5 are never entry
# codes, so no table cell derives from them.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def raw-args (script-args))
(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def flags (filter |(string/has-prefix? "--" $) raw-args))
(def pos-args (filter |(not (string/has-prefix? "--" $)) raw-args))
(def corpus-root (or (get pos-args 0) (or (get (os/environ) "CORPUS_ROOT") (error "CORPUS_ROOT is not set"))))
(def req-path (or (get pos-args 1) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))

(def codes
  @["R-TEMPORAL" "R-MODULE" "R-NO-MACHINE" "R-PARAM" "R-CONST" "R-ASSUME"
    "R-TYPE-LIST" "R-EXPR-UNIVERSE" "R-EXPR-COLLECTION" "R-EXPR-RANGE"
    "R-EXPR-ARITH" "R-TYPE-SET-ELEM" "R-TYPE-STR-OPEN" "R-CONSTRUCT"
    "R-COMPANION-MISSING" "R-RUN" "R-VAL-SET" "R-VAL-UNSELECTED"])

(def keywords
  ["module" "import" "export" "instance" "var" "action" "temporal" "const"
   "assume" "val" "def" "pure" "invariant" "observation" "type" "run"])

(defn/typed member? {:args [:string :array] :ret :boolean} [v coll]
  "true when v is in coll"
  (not (nil? (index-of v coll))))

(defn/typed walk {:args [:string] :ret :array} [root]
  "relative paths of every .qnt file under root"
  (def out @[])
  (defn rec [d rel]
    (each e (os/dir (string d "/"))
      (def p (string d "/" e))
      (def st (os/stat p))
      (cond
        (nil? st) nil
        (= (get st :mode) :directory) (rec p (string rel e "/"))
        (string/has-suffix? ".qnt" e) (array/push out (string rel e)))))
  (rec root "")
  (sorted out))

(defn/typed trim-pipes {:args [:string] :ret :array} [line]
  "table row cells, trimmed"
  (def cells @[])
  (each c (string/split "|" line)
    (def t (string/trim c))
    (unless (empty? t) (array/push cells t)))
  cells)

(defn/typed table-rows {:args [:string] :ret :array} [text]
  "rows of the expected-result table (corpus paths only)"
  (def rows @[])
  (each line (string/split "\n" text)
    (def t (string/trim line))
    (when (or (string/has-prefix? "| real/" t)
              (string/has-prefix? "| synthetic/" t)
              (string/has-prefix? "| third-party/" t))
      (array/push rows (trim-pipes t))))
  rows)

(defn/typed strip-comments {:args [:string] :ret :string} [text]
  "text with // and /* */ comments blanked, line structure and strings kept"
  (def out (buffer/new (length text)))
  (var i 0)
  (var state :code)
  (def n (length text))
  (while (< i n)
    (def c (get text i))
    (def c2 (if (< (+ i 1) n) (get text (+ i 1)) -1))
    (case state
      :code (cond
              (and (= c 47) (= c2 47))
              (do (set state :line) (buffer/push out 32 32) (set i (+ i 2)))
              (and (= c 47) (= c2 42))
              (do (set state :block) (buffer/push out 32 32) (set i (+ i 2)))
              (= c 34) (do (buffer/push out c) (set state :str) (set i (+ i 1)))
              (do (buffer/push out c) (set i (+ i 1))))
      :line (if (= c 10)
              (do (buffer/push out c) (set state :code) (set i (+ i 1)))
              (do (buffer/push out 32) (set i (+ i 1))))
      :block (cond
               (and (= c 42) (= c2 47))
               (do (buffer/push out 32 32) (set state :code) (set i (+ i 2)))
               (= c 10) (do (buffer/push out c) (set i (+ i 1)))
               (do (buffer/push out 32) (set i (+ i 1))))
      :str (cond
             (= c 92) (do (buffer/push out c)
                          (when (< (+ i 1) n)
                            (buffer/push out (get text (+ i 1))))
                          (set i (+ i 2)))
             (= c 34) (do (buffer/push out c) (set state :code) (set i (+ i 1)))
             (do (buffer/push out c) (set i (+ i 1))))))
  (string out))

(defn/typed starts-kw? {:args [:string :string] :ret :boolean} [line kw]
  "true when line starts with kw followed by a space or end of line"
  (and (string/has-prefix? kw line)
       (let [k (length kw)]
         (or (= k (length line)) (= 32 (get line k))))))

(defn/typed has? {:args [:string :string] :ret :boolean} [text pat]
  "true when pat occurs in text"
  (not (nil? (string/find pat text))))

(defn/typed decl-lines {:args [:string] :ret :array} [text]
  "declaration-start lines of comment-stripped text, as [kind line] pairs"
  (def out @[])
  (each raw (string/split "\n" text)
    (def line (string/trim raw))
    (each kw keywords
      (when (starts-kw? line kw)
        (array/push out [kw line])))
    (when (or (starts-kw? line "pure val") (starts-kw? line "pure def"))
      (array/push out ["pure" line])))
  out)

(defn/typed count-kind {:args [:array :string] :ret :number} [decls kw]
  "number of declaration lines of one kind"
  (var n 0)
  (each d decls (when (= (get d 0) kw) (++ n)))
  n)

(defn/typed record-type-names {:args [:array] :ret :array} [decls]
  "names of record type declarations (type X = { ... })"
  (def names @[])
  (each d decls
    (when (= (get d 0) "type")
      (def line (get d 1))
      (when (has? line "= {")
        (def toks (string/split " " (string/trim (string/slice line 4))))
        (when (> (length toks) 0)
          (array/push names (string/trim (get toks 0) " ="))))))
  names)

(defn/typed param-decl? {:args [:string] :ret :boolean} [line]
  "true when a property declaration line names parameters before its ="
  (def p1 (string/find "(" line))
  (def p2 (string/find "=" line))
  (and (not (nil? p1)) (or (nil? p2) (< p1 p2))))

(defn/typed nullary-def? {:args [:string] :ret :boolean} [line]
  "true for a pure def with a return type and no parameter list"
  (def p1 (string/find "(" line))
  (def p2 (string/find ":" line))
  (def p3 (string/find "=" line))
  (and (string/has-prefix? "pure def " line)
       (not (nil? p2))
       (or (nil? p1) (and (not (nil? p3)) (< p3 p1)))
       (or (nil? p3) (< p2 p3))))

(defn/typed block-end {:args [:any :number] :ret :number} [lines start]
  "index of the line closing the { opened on line start (or the last line)"
  (var depth 0)
  (var i start)
  (var done false)
  (while (and (not done) (< i (length lines)))
    (each b (get lines i)
      (cond (= b 123) (++ depth)
            (= b 125) (do (-- depth) (when (<= depth 0) (set done true)))))
    (when (not done) (++ i)))
  (min i (dec (length lines))))

(defn/typed conjuncts {:args [:any :number] :ret :number} [lines start]
  "top-level comma-separated entries of the and { } block opened on start"
  (def last (block-end lines start))
  (var depth 0)
  (var items 0)
  (var text-item false)
  (for i start (+ last 1)
    (each b (get lines i)
      (cond
        (= b 123) (++ depth)
        (= b 125) (-- depth)
        (= b 44) (when (= depth 1)
                   (when text-item (++ items))
                   (set text-item false))
        (when (> depth 0)
          (when (not (or (= b 32) (= b 10) (= b 9))) (set text-item true))))))
  (when text-item (++ items))
  items)

(defn/typed derive-properties {:args [:string] :ret :number} [text]
  "P under section 5.7: invariants plus observations plus val inv conjuncts"
  (def raw-lines (string/split "\n" text))
  (def bytes (map |(string/bytes $) raw-lines))
  (var invariants 0)
  (var observations 0)
  (var bundle 0)
  (var i 0)
  (while (< i (length raw-lines))
    (def line (string/trim (get raw-lines i)))
    (cond
      (starts-kw? line "invariant") (++ invariants)
      (starts-kw? line "observation") (++ observations)
      (starts-kw? line "val inv")
      (if (has? line "= and {")
        (do
          (set bundle (+ bundle (conjuncts bytes i)))
          (set i (block-end bytes i)))
        (set bundle (+ bundle 1))))
    (++ i))
  (+ invariants observations bundle))

(defn/typed scan {:args [:string] :ret :struct} [path]
  "marker struct for one corpus file (comment-stripped)"
  (def text (strip-comments (string (slurp path))))
  (def decls (decl-lines text))
  (defn act? [name]
    (var found false)
    (each d decls
      (when (= (get d 0) "action")
        (when (starts-kw? (string/trim (string/slice (get d 1) 6)) name)
          (set found true))))
    found)
  (def rtypes (record-type-names decls))
  (var params 0)
  (var nullary 0)
  (var pdef 0)
  (var pval 0)
  (var valset 0)
  (each d decls
    (def kw (get d 0))
    (def line (get d 1))
    (when (or (= kw "invariant") (= kw "observation") (= kw "val"))
      (when (param-decl? line) (++ params)))
    (when (nullary-def? line) (++ nullary))
    (when (= kw "def") (++ pdef))
    (when (= kw "val")
      (++ pval)
      (when (has? line "Set(") (++ valset))))
  # The markers the derivation reads. Labels name the construct in the
  # derived note; the pattern is the literal text the scanner matches.
  (def coll-ops [["filter" "(filter("] ["map" "(map("] ["fold" "(fold("]
                 ["exists" "(exists("] ["forall" "(forall("]
                 ["size" "(size("] ["union" ".union("]
                 ["intersect" ".intersect("] ["difference" ".difference("]
                 ["exclude" ".exclude("] ["powerset" ".powerset("]
                 ["flatten" ".flatten("] ["subseteq" ".subseteq("]])
  (def coll-names @[])
  (each [lbl pat] coll-ops (when (has? text pat) (array/push coll-names lbl)))
   (def arith-names @[])
   (each [lbl pat] [["/" " / "] ["%" " % "] ["^" "^"]]
     (when (has? text pat) (array/push arith-names lbl)))
  # The non-init nested-`any` marker: a non-init action body whose
  # `all { ... }` block carries a boolean disjunct. The marker is the literal
  # text `any {` inside the block opened on the declaration line; the init
  # body's disjunctive shape has its own fixture check below.
  (def raw-lines (string/split "\n" text))
  (def byte-lines (map |(string/bytes $) raw-lines))
  (var nestedany 0)
  (var li 0)
  (while (< li (length byte-lines))
    (def line (string/trim (get raw-lines li)))
    (when (and (starts-kw? line "action")
               (has? line "all {")
               (not (has? line "action init")))
      (def last (block-end byte-lines li))
      (def block-text (string/join (slice raw-lines li (+ last 1)) " "))
      (when (has? block-text "any {") (++ nestedany)))
    (++ li))
  {:temporal (count-kind decls "temporal")
   :modules (count-kind decls "module")
   :imports (+ (count-kind decls "import") (count-kind decls "export")
               (count-kind decls "instance"))
   :vars (count-kind decls "var")
   :init (act? "init")
   :step (act? "step")
   :params params
   :consts (count-kind decls "const")
   :assumes (count-kind decls "assume")
   :nullary nullary
   :pdef pdef
   :pval pval
   :valset valset
   :runs (count-kind decls "run")
   :list (has? text "List[")
   :universe (and (has? text ".to(")
                  (or (has? text ".oneOf(") (has? text ".map(")
                      (has? text ".forall(") (has? text ".exists(")))
   :collect (length coll-names)
   :collnames coll-names
   :arithnames arith-names
   :lambda (has? text "=>")
   :range (has? text ".to(")
   :arith (or (has? text " / ") (has? text " % ") (has? text "^"))
   :setelem (or (has? text "Set[int]") (has? text "Set[Set[")
                (not (nil? (some |(has? text (string "Set[" $ "]")) rtypes))))
   :stropen (has? text "str ->")
   :maplit (has? text "Map(")
   :nestedany nestedany
   :p (derive-properties text)})

(defn/typed op-list {:args [:array] :ret :string} [xs]
  "comma-joined marker labels for a derived note, or - when empty"
  (if (empty? xs) "-" (string/join xs ",")))

(defn/typed derive {:args [:struct] :ret :tuple} [m]
  "the derived [verdict code note] under the section 9.2 rank rule"
  (cond
    (> (m :temporal) 0)
    ["refuse" "R-TEMPORAL" (string "temporal declarations=" (m :temporal))]
    (or (> (m :imports) 0) (> (m :modules) 1))
    ["refuse" "R-MODULE" (string "modules=" (m :modules)
                                 " import/export/instance=" (m :imports))]
    (or (= (m :vars) 0) (not (m :init)) (not (m :step)))
    ["refuse" "R-NO-MACHINE" (string "vars=" (m :vars)
                                      " init=" (m :init) " step=" (m :step))]
    (> (m :params) 0)
    ["refuse" "R-PARAM" (string "parameterised properties=" (m :params))]
    (> (m :consts) 0)
    ["refuse" "R-CONST" (string "const declarations=" (m :consts))]
    (> (m :assumes) 0)
    ["refuse" "R-ASSUME" (string "assume declarations=" (m :assumes))]
    (m :list) ["refuse" "R-TYPE-LIST" "List[T]"]
    (m :universe)
    ["refuse" "R-EXPR-UNIVERSE" "constructed-range draw (.to with .oneOf or .map)"]
    (or (> (m :collect) 0) (m :lambda))
    ["refuse" "R-EXPR-COLLECTION"
     (string "collection op or lambda; ops=" (op-list (m :collnames))
             " lambda=" (m :lambda))]
    (m :range) ["refuse" "R-EXPR-RANGE" ".to outside a draw"]
    (m :arith)
    ["refuse" "R-EXPR-ARITH"
     (string "arithmetic operator; ops=" (op-list (m :arithnames)))]
    (m :setelem) ["refuse" "R-TYPE-SET-ELEM" "Set of record/int/set element"]
    (m :stropen) ["refuse" "R-TYPE-STR-OPEN" "str map key"]
    (m :maplit) ["refuse" "R-CONSTRUCT" "Map literal"]
    (> (m :pdef) 0)
    ["refuse" "R-CONSTRUCT" (string "plain def declarations=" (m :pdef))]
    (> (m :nestedany) 0)
    ["refuse" "R-CONSTRUCT"
     (string "nested disjunctive group in action body; any=" (m :nestedany))]
    ["emit" "-" ""]))

(defn/typed digits-after {:args [:string :number] :ret :number} [text i]
  "the first integer at or after index i, or -1"
  (var j i)
  (while (and (< j (length text))
              (not (and (>= (get text j) 48) (<= (get text j) 57))))
    (++ j))
  (var started false)
  (var v 0)
  (while (and (< j (length text)) (>= (get text j) 48) (<= (get text j) 57))
    (set started true)
    (set v (+ (* v 10) (- (get text j) 48)))
    (++ j))
  (if started v -1))

(defn/typed number-run {:args [:string :number] :ret :number} [text i]
  "length of the digit run starting at index i, 0 when there is none"
  (var j i)
  (while (and (< j (length text)) (>= (get text j) 48) (<= (get text j) 57))
    (++ j))
  (- j i))

(defn/typed stated-count {:args [:string :string] :ret :number} [text tag]
  "the integer stated after a tag such as `R-MODULE` in the caption"
  (def i (string/find tag text))
  (if (nil? i) -1 (digits-after text (+ i (length tag)))))

(defn/typed note-p {:args [:string] :ret :number} [cell]
  "sum of the integers in a P cell"
  (var sum 0)
  (var i 0)
  (while (< i (length cell))
    (def run (number-run cell i))
    (if (= run 0)
      (++ i)
      (do
        (set sum (+ sum (digits-after cell i)))
        (set i (+ i run)))))
  sum)

(defn/typed caption-line {:args [:string] :ret :string} [text]
  "the table caption paragraph, from its header line to the next blank line"
  (def lines (string/split "\n" text))
  (def out (buffer/new 256))
  (var i 0)
  (var started false)
  (var done false)
  (while (and (not done) (< i (length lines)))
    (def line (get lines i))
    (cond
      started (if (empty? (string/trim line))
                (set done true)
                (do (buffer/push out (string/trim line)) (buffer/push out 32)))
      (has? line "Table caption. Counts:")
      (do (set started true)
          (buffer/push out (string/trim line))
          (buffer/push out 32))
      nil nil)
    (++ i))
  (string/trim (string out)))

(defn/typed carrier-files {:args [:array :string] :ret :array} [pairs pat]
  "paths whose comment-stripped text carries pat"
  (def out @[])
  (each p pairs (when (has? (get p 1) pat) (array/push out (get p 0))))
  out)

(defn/typed digest-cell? {:args [:string] :ret :boolean} [cell]
  "true when cell is a backticked 64-hex-digit digest"
  (if (not= 66 (length cell))
    false
    (do
      (var ok (and (= 96 (get cell 0)) (= 96 (get cell 65))))
      (var i 1)
      (while (and ok (< i 65))
        (def b (get cell i))
        (unless (or (and (>= b 48) (<= b 57)) (and (>= b 97) (<= b 102)))
          (set ok false))
        (++ i))
      ok)))

(defn/typed measured-digest {:args [:string] :ret :string} [file]
  "sha256 of a file, measured from its bytes"
  (def out (string/trim (sh-capture (string "sha256sum " (sh-quote file)))))
  (first (string/split " " out)))

(defn/typed digest-row-ok {:args [:string :array] :ret :boolean} [root cs]
  "true when one section 9.4 row's stated digest matches the file's bytes"
  (def spec (string/trim (get cs 0) "`"))
  (def cell (get cs 1))
  (def stated (string/trim cell "`"))
  (if (digest-cell? cell)
    (do
      (def measured (measured-digest (string root "/" spec)))
      (if (= stated measured)
        true
        (do
          (printf "FAIL 9.4 digest %s stated=%s measured=%s" spec stated measured)
          false)))
    (do
      (printf "FAIL 9.4 digest cell for %s is not 64 hex digits: %s" spec stated)
      false)))

(defn/typed dirname {:args [:string] :ret :string} [p]
  "the directory part of a path, '.' when the path names no directory"
  (def parts (string/split "/" p))
  (if (> (length parts) 1)
    (string/join (slice parts 0 (dec (length parts))) "/")
    "."))

(defn/typed run-check {:args [:string :string] :ret :boolean} [root req]
  "true when the table, its caption and the derived cells all agree"
  (def files (walk root))
  (def text (string (slurp req)))
  (def rows (table-rows text))
  (var ok true)
  (def table @{})
  (each r rows
    (def [path verdict code] r)
    (if (nil? code)
      (do (printf "FAIL row malformed: %s" (string/join r " | ")) (set ok false))
      (do
        (when (get table path)
          (printf "FAIL duplicate row: %s" path)
          (set ok false))
        (put table path r)
        (unless (or (= verdict "emit") (= verdict "refuse"))
          (printf "FAIL bad verdict %s for %s" verdict path)
          (set ok false))
        (when (= verdict "refuse")
          (unless (member? code codes)
            (printf "FAIL unknown refusal code %s for %s" code path)
            (set ok false)))
        (when (= verdict "emit")
          (unless (= code "-")
            (printf "FAIL emit row carries a code: %s" path)
            (set ok false))))))
  (each f files
    (unless (member? f (keys table))
      (printf "FAIL corpus entry with no table row: %s" f)
      (set ok false)))
  (each path (sorted (keys table))
    (unless (index-of path files)
      (printf "FAIL table row with no corpus entry: %s" path)
      (set ok false)))
  (def counts @{})
  (each [path row] (pairs table)
    (def verdict (get row 1))
    (def code (get row 2))
    (when (= verdict "refuse")
      (put counts code (+ 1 (get counts code 0)))))
  (var emits 0)
  (each [path row] (pairs table)
    (when (= (get row 1) "emit") (++ emits)))
  (printf "entries: corpus=%d table=%d" (length files) (length table))
  (var group-real 0)
  (var group-third 0)
  (var group-synth 0)
  (each f files
    (cond
      (string/has-prefix? "real/" f) (++ group-real)
      (string/has-prefix? "third-party/" f) (++ group-third)
      (string/has-prefix? "synthetic/" f) (++ group-synth)))
  (printf "groups real=%d third-party=%d synthetic=%d"
          group-real group-third group-synth)
  (printf "verdicts: emit=%d refuse=%d" emits (- (length table) emits))
  (each c (sorted (keys counts))
    (printf "code %s = %d" c (get counts c 0)))

  # The derivation leg: every table cell is recomputed from the file markers.
  (def pairs @[])
  (var derived-emits 0)
  (var derived-diffs 0)
  (var note-rows 0)
  (var note-diffs 0)
  (def derived-counts @{})
  (var run-carriers 0)
  (var valset-carriers 0)
  (var pdef-carriers 0)
  (each f files
    (def m (scan (string root "/" f)))
    (when (> (m :runs) 0) (++ run-carriers))
    (when (> (m :valset) 0) (++ valset-carriers))
    (when (> (m :pdef) 0) (++ pdef-carriers))
    (when (or (> (m :pdef) 0) (> (m :pval) 0) (> (m :runs) 0))
      (printf "MARKER %s def=%d val=%d run=%d valset=%d"
              f (m :pdef) (m :pval) (m :runs) (m :valset)))
    (array/push pairs [f (strip-comments (string (slurp (string root "/" f))))])
    (def d (derive m))
    (def row (get table f))
    (when row
      (def [path verdict code note] row)
      (when (or (not= verdict (get d 0)) (not= code (get d 1)))
        (printf "DIFF %s table=%s/%s derived=%s/%s (%s)"
                f verdict code (get d 0) (get d 1) (get d 2))
        (++ derived-diffs))
      (when (= (get d 0) "emit")
        (++ derived-emits)
        (def derived-p (m :p))
        (def stated-p (note-p (or note "")))
        (unless (= derived-p stated-p)
          (printf "P-DIFF %s derived=%d table=%d" f derived-p stated-p)
          (set ok false)))
      (when (= (get d 0) "refuse")
        (put derived-counts (get d 1) (+ 1 (get derived-counts (get d 1) 0)))
        # NOTE leg: the refuse note is generated from the marker facts.
        (++ note-rows)
        (def stated-note (or note ""))
        (unless (= stated-note (get d 2))
          (printf "NOTE-DIFF %s table=%s derived=%s" f stated-note (get d 2))
          (++ note-diffs)))))
  (printf "DERIVE rows=%d diff=%d emit=%d" (length files) derived-diffs derived-emits)
  (printf "NOTE rows=%d diff=%d" note-rows note-diffs)
  (when (or (> derived-diffs 0) (> note-diffs 0)) (set ok false))

  # The caption's counts are the derived counts, not a curated copy.
  (def caption (caption-line text))
  (if (empty? caption)
    (do (printf "FAIL table caption missing") (set ok false))
    (do
      (def stated-emit (stated-count caption "Counts:"))
      (def stated-refuse (stated-count caption "`refuse`"))
      (unless (= stated-emit derived-emits)
        (printf "FAIL caption emit=%d derived=%d" stated-emit derived-emits)
        (set ok false))
      (unless (= stated-refuse (- (length files) derived-emits))
        (printf "FAIL caption refuse=%d derived=%d" stated-refuse
                (- (length files) derived-emits))
        (set ok false))
      (unless (= (+ stated-emit stated-refuse) (length files))
        (printf "FAIL caption total=%d corpus=%d"
                (+ stated-emit stated-refuse) (length files))
        (set ok false))
      (each c codes
        (def stated (stated-count caption (string "`" c "`")))
        (def derived (get derived-counts c 0))
        (unless (= stated derived)
          (printf "FAIL caption %s stated=%d derived=%d" c stated derived)
          (set ok false)))))

  # Section 9.4's digest cells are recomputed from the corpus file, never from
  # a record: a digest quoted out of an earlier outcome record is not evidence.
  # A two-cell row inside section 9.4 must carry a 64-hex digit digest; a
  # malformed cell is a failure, not a row to skip.
  (var digest-rows 0)
  (var in-94 false)
  (each line (string/split "\n" text)
    (def t (string/trim line))
    (cond
      (string/has-prefix? "### 9.4" t) (set in-94 true)
      (string/has-prefix? "## " t) (set in-94 false))
    (when in-94
      (def cs (trim-pipes t))
      (if (and (string/has-prefix? "| `" t) (= (length cs) 2))
        (do
          (++ digest-rows)
          (unless (digest-row-ok root cs) (set ok false))))))
  (when (not= digest-rows 3)
    (printf "FAIL section 9.4 states %d digest rows, expected 3" digest-rows)
    (set ok false))
  (printf "DIGEST rows=%d" digest-rows)

  # AC-7's zero codes: no corpus instance, and the fixture paragraph names one
  # fixture per code (section 12 rule 7). The construct codes are never entry
  # codes, so their derived count is zero by construction (section 5.5).
  (each [c fixture] [["R-CONST" "test/refusals/const.qnt"]
                     ["R-ASSUME" "test/refusals/assume.qnt"]
                     ["R-EXPR-RANGE" "test/refusals/range.qnt"]
                     ["R-EXPR-ARITH" "test/refusals/arith.qnt"]
                     ["R-COMPANION-MISSING" "test/refusals/companion-missing.qnt"]
                     ["R-RUN" "test/refusals/run.qnt"]
                     ["R-VAL-SET" "test/refusals/prop-value.qnt"]
                     ["R-VAL-UNSELECTED" "test/refusals/unselected-val.qnt"]]
    (def n (get derived-counts c 0))
    (unless (= n 0)
      (printf "FAIL code %s has a corpus instance (%d); AC-7 needs no fixture" c n)
      (set ok false))
    (unless (has? text fixture)
      (printf "FAIL fixture paragraph does not name %s for %s" fixture c)
      (set ok false)))
  # R-CONSTRUCT has a corpus instance (identifier-edges' plain `def`) and keeps
  # its synthetic fixture for the Map-literal shape (section 9.3).
  (unless (>= (get derived-counts "R-CONSTRUCT" 0) 1)
    (printf "FAIL R-CONSTRUCT has no corpus instance")
    (set ok false))
  (unless (has? text "test/refusals/construct.qnt")
    (printf "FAIL fixture paragraph does not name %s for R-CONSTRUCT"
            "test/refusals/construct.qnt")
    (set ok false))
  # The disjunctive-init refusal of section 5.1 has its own named subject
  # (section 9.3) and the fixture carries the shape the paragraph describes.
  (def anyinit-fixture "test/refusals/disjunctive-init.qnt")
  (unless (has? text anyinit-fixture)
    (printf "FAIL fixture paragraph does not name %s for the disjunctive init"
            anyinit-fixture)
    (set ok false))
  (def script-file (or (dyn :current-file) (error "census: no current file")))
  (def repo-root (dirname (dirname script-file)))
  (def anyinit-path (string repo-root "/" anyinit-fixture))
  (def anyinit-stat (os/stat anyinit-path))
  (if (nil? anyinit-stat)
    (do (printf "FAIL fixture %s is missing" anyinit-fixture) (set ok false))
    (unless (has? (string (slurp anyinit-path)) "action init = any {")
      (printf "FAIL fixture %s does not carry the disjunctive init shape"
              anyinit-fixture)
      (set ok false)))
  # The nested-disjunction refusal of section 5.1 has its own named subject
  # (section 9.3) and the fixture carries the shape the paragraph describes.
  (def nested-fixture "test/refusals/nested-disjunction.qnt")
  (unless (has? text nested-fixture)
    (printf "FAIL fixture paragraph does not name %s for the nested disjunction"
            nested-fixture)
    (set ok false))
  (def nested-path (string repo-root "/" nested-fixture))
  (def nested-stat (os/stat nested-path))
  (if (nil? nested-stat)
    (do (printf "FAIL fixture %s is missing" nested-fixture) (set ok false))
    (unless (has? (string (slurp nested-path)) "any {")
      (printf "FAIL fixture %s does not carry the nested disjunctive shape"
              nested-fixture)
      (set ok false)))

  # Carrier table: measured sets behind the prose counts.
  (printf "carrier run count=%d" run-carriers)
  (printf "carrier val-set count=%d" valset-carriers)
  (printf "carrier plain-def count=%d" pdef-carriers)
  (each [lbl pat] [["division" " / "] ["modulo" " % "] ["power" "^"]
                     ["range-to" ".to("] ["subseteq" "subseteq"]
                     ["map-literal" "Map("] ["contains-method" ".contains("]
                     ["in-method" ".in("] ["const" "const "]
                     ["assume" "assume "]]
    (def c (carrier-files pairs pat))
    (printf "carrier %s count=%d" lbl (length c)))

  # Declarations the accepted subset admits but the table does not count.
  (var nullary-total 0)
  (each [f t] pairs
    (var n 0)
    (each raw (string/split "\n" t)
      (when (nullary-def? (string/trim raw)) (++ n)))
    (when (> n 0)
      (when (= (get (get table f) 1) "emit")
        (set nullary-total (+ nullary-total n))
        (printf "nullary-def %s count=%d" f n))))
  (printf "nullary-def emit-total=%d" nullary-total)
  ok)

# --notes prints the derived refuse note per row.
(when (index-of "--notes" flags)
  (each f (walk corpus-root)
    (def m (scan (string corpus-root "/" f)))
    (def d (derive m))
    (when (= (get d 0) "refuse")
      (print (string "NOTE " f " " (get d 2)))))
  (print "END-MARKER-CENSUS")
  (os/exit 0))

(printf "CENSUS requirements=%s corpus=%s" req-path corpus-root)
(def ok (run-check corpus-root req-path))
(print (if ok "RESULT: pass" "RESULT: fail"))
(print "END-MARKER-CENSUS")
(os/exit (if ok 0 1))
