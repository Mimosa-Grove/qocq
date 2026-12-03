#!/usr/bin/env janet
# Qocq style check: the mechanical text rules over the repository's own text.
# Usage: strict scripts/style.janet [ROOT]
# Prints END-MARKER-STYLE and RESULT: pass|fail.
# Excluded: LICENSE (canonical third-party text), _build, .git.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def root (or (get (script-args) 0) "."))

(def suffixes [".md" ".ml" ".mli" ".janet" ".sh" ".v" ".qnt"])
(def bare-names ["dune" "dune-project" "run_tests.sh"])
# The check's own pattern tables are data, not prose.
(def excluded ["scripts/style.janet"])

(def literals ["—" "–" "TODO" "FIXME" "TBD" "tradeoff" "corrupt by design"
               "worth noting" "what that means" "in other words"])

(def words ["honest" "honestly" "actually" "concretely" "simply" "basically"
            "essentially" "really" "truly" "arguably" "notably" "importantly"
            "clearly" "obviously" "behavior" "behavioral" "color" "colorful"])

# The American-spelling row is UNANCHORED: it catches every inflected form
# inside a longer word. The legitimate words the rule names (size, sized) are
# exempt by whole token; every other hit is a finding.
(def substrings ["ize" "ized" "izing" "ization"])
(def legit-tokens ["size" "sized" "sizes"])

(defn/typed alnum? {:args [:number] :ret :boolean} [b]
  "true for an ASCII letter, digit or underscore byte"
  (or (and (>= b 97) (<= b 122))
      (and (>= b 65) (<= b 90))
      (and (>= b 48) (<= b 57))
      (= b 95)))

(defn/typed token-at {:args [:string :number] :ret :string} [line i]
  "the identifier-shaped token of line containing index i"
  (var start i)
  (while (and (> start 0) (alnum? (get line (dec start)))) (-- start))
  (var stop (inc i))
  (while (and (< stop (length line)) (alnum? (get line stop))) (++ stop))
  (string/slice line start stop))

(defn/typed spelling-hit? {:args [:string :number] :ret :boolean} [line i]
  "true when the occurrence at i is not one of the legitimate words"
  (nil? (index-of (token-at line i) legit-tokens)))

(defn/typed want? {:args [:string :string] :ret :boolean} [name suffix]
  "true when the file name carries the suffix"
  (string/has-suffix? suffix name))

(defn/typed candidate? {:args [:string :string] :ret :boolean} [name rel]
  "true when the file is repository text this check covers"
  (and (not (string/has-prefix? "_build/" rel))
       (not (string/has-prefix? ".git/" rel))
       (not (= "LICENSE" name))
       (not (not (nil? (index-of rel excluded))))
       (or (not (nil? (index-of name bare-names)))
           (not (nil? (some |(want? name $) suffixes))))))

(defn/typed walk {:args [:string :string] :ret :array} [dir rel]
  "relative paths of text files under dir"
  (def out @[])
  (each e (sorted (os/dir (string dir "/")))
    (def p (string dir "/" e))
    (def r (string rel e))
    (def st (os/stat p))
    (cond
      (nil? st) nil
      (= (get st :mode) :directory) (each x (walk p (string r "/")) (array/push out x))
      (candidate? e r) (array/push out r)))
  out)

(defn/typed word-hits {:args [:string :string] :ret :boolean} [line word]
  "true when word occurs in line on word boundaries"
  (var hit false)
  (var i 0)
  (while true
    (def j (string/find word line i))
    (if (nil? j) (break)
      (do
        (def before (if (> j 0) (get line (dec j)) 32))
        (def k (+ j (length word)))
        (def after (if (< k (length line)) (get line k) 32))
        (when (and (not (alnum? before)) (not (alnum? after))) (set hit true))
        (set i (+ j (length word))))))
  hit)

(var hits 0)
(each rel (walk root "")
  (def path (string root "/" rel))
  (def lines (string/split "\n" (string (slurp path))))
  (var n 0)
  (each line lines
    (++ n)
    (each lit literals
      (when (string/find lit line)
        (++ hits)
        (printf "HIT %s:%d %s" rel n lit)))
    (each w words
      (when (word-hits line w)
        (++ hits)
        (printf "HIT %s:%d %s" rel n w)))
    (each sub substrings
      (var i 0)
      (while true
        (def j (string/find sub line i))
        (if (nil? j) (break)
          (do
            (when (spelling-hit? line j)
              (++ hits)
              (printf "HIT %s:%d %s" rel n (token-at line j)))
            (set i (+ j 1))))))))
(printf "style hits: %d" hits)
(print (if (= hits 0) "RESULT: pass" "RESULT: fail"))
(print "END-MARKER-STYLE")
(os/exit (if (= hits 0) 0 1))
