#!/usr/bin/env janet
# Qocq term census: the pin and obligation vocabulary, one meaning per term.
# Licence: AGPL-3.0-or-later.
# Why: section 12 rule 1 states one meaning per term: a bare pin token outside
# the statement-pin sections, or a second-sense obligation phrase, is a
# regression.
# Usage: strict scripts/term-census.janet \
#          [REQUIREMENTS]
# Prints TERM counts, every unclassified line, and END-MARKER-TERM; exit 1 on
# an unclassified line or a forbidden phrase.

(import jennystats/typed :prefix "")
(import jennystats/kit :prefix "")

(def args (script-args))
(def path (or (get args 0) (get (os/environ) "QOCQ_CONTRACT") (error "QOCQ_CONTRACT is not set")))
(def text (string (slurp path)))
(def lines (string/split "\n" text))

# Named compounds: a pin token on a line carrying one of these is classified.
(def compounds
  ["revision pin" "toolchain pin" "pinned toolchain" "pinned copy"
   "vendored, pinned" "version pin" "hash-pinned" "pin line" "pin record"
   "pin gate" "pin unit" "pin file" "spec.pin" "pinned statement"
   "statement pinning" "pin.log" "pin-statement-moved" "pin-missing"
   "pin-moved.pin" "pin-missing.pin" "spec.obligations.v" "unproved obligation"
   "obligation-only" "obligation count"])

# Sections where the bare statement-pin term is defined and used.
(def pin-sections
  ["header" "2.1" "5.5" "5.7" "6.1" "6.2" "6.3" "6.5" "7.1" "7.2" "7.3"
   "8" "10" "11"])

# Second-sense phrases the rule forbids.
(def forbidden
  ["one obligation per selected" "obligation count `P`" "`P` is the obligation"
   "per-property statement" "selected obligation" "its obligation"
   "second obligation" "obligation shape applies" "obligation's statement"
   "adds no obligation" "no second obligation"])

(defn/typed words {:args [:string] :ret :array} [line]
  "lowercase alphabetic runs of a line"
  (def out @[])
  (def buf @"")
  (each b (string/bytes (string/ascii-lower line))
    (if (or (and (>= b 97) (<= b 122)) (and (>= b 48) (<= b 57)))
      (buffer/push-byte buf b)
      (do (when (> (length buf) 0) (array/push out (string buf)))
          (buffer/clear buf))))
  (when (> (length buf) 0) (array/push out (string buf)))
  out)

(defn/typed compound? {:args [:string] :ret :boolean} [line-low]
  "true when the line carries a classified pin compound"
  (var found false)
  (each c compounds (when (not (nil? (string/find c line-low))) (set found true)))
  found)

(defn/typed section-of {:args [:string] :ret :string} [line]
  "section id from a heading line, or the empty string"
  (if (or (string/has-prefix? "## " line) (string/has-prefix? "### " line))
    (do
      (def rest (string/trim (string/slice line (if (string/has-prefix? "### " line) 4 3))))
      (def sp (string/find " " rest))
      (def head (if sp (string/slice rest 0 sp) rest))
      (string/trim head "."))
    ""))

(defn/typed run {:args [] :ret :boolean} []
  (var ok true)
  (var section "header")
  (var pin-lines 0)
  (var obligation-lines 0)
  (var unclassified 0)
  (var line-no 0)
  (each line lines
    (++ line-no)
    (def s (section-of line))
    (unless (empty? s) (set section s))
    (def ws (words line))
    (def pin? (or (index-of "pin" ws) (index-of "pins" ws)
                  (index-of "pinned" ws) (index-of "pinning" ws)))
    (def obligation? (or (index-of "obligation" ws) (index-of "obligations" ws)))
    (when pin?
      (++ pin-lines)
      (def low (string/ascii-lower line))
      (unless (or (compound? low) (index-of section pin-sections))
        (printf "UNCLASSIFIED line %d [section %s] %s" line-no section (string/trim line))
        (++ unclassified)
        (set ok false)))
    (when obligation?
      (++ obligation-lines))
    (each f forbidden
      (when (not (nil? (string/find f (string/ascii-lower line))))
        (printf "FORBIDDEN line %d: %s" line-no f)
        (set ok false))))
  # The pin definition appears once, at first use (section 2.1).
  (var defs 0)
  (each line lines
    (when (not (nil? (string/find "the sha256 of its normalised Gallina text" line)))
      (++ defs)))
  (unless (= defs 1)
    (printf "FAIL pin definition sentences=%d (expected 1)" defs)
    (set ok false))
  # SPEC.pin exists unconditionally for an emit entry (one occurrence).
  (var exists 0)
  (each line lines
    (when (not (nil? (string/find "`SPEC.pin` exists for every emit entry" line)))
      (++ exists)))
  (unless (= exists 1)
    (printf "FAIL unconditional-pin sentences=%d (expected 1)" exists)
    (set ok false))
  (printf "TERM pin-lines=%d obligation-lines=%d unclassified=%d"
          pin-lines obligation-lines unclassified)
  (if ok (print "TERM: PASS") (print "TERM: FAIL"))
  (print "END-MARKER-TERM")
  ok)

(unless (run) (os/exit 1))
