#!/usr/bin/env janet
# Qocq toolchain wiring cell: compile one pilot .v from a temporary directory
# under the pinned opam switch. Usage:
#   strict scripts/compile-pilot.janet [PILOT_DIR]
# Prints END-MARKER-ROCQ-PILOT and RESULT: pass|fail.

(import jennystats/kit :prefix "")
(import jennystats/typed :prefix "")

(def home (or (get (os/environ) "HOME") (error "HOME not set")))
(def pilot-dir
  (or (get (script-args) 0)
      (or (get (os/environ) "PILOT_DIR") (error "PILOT_DIR is not set"))))

(defn/typed fresh-dir {:args [:string] :ret :string} [base]
  "remove and recreate a work directory"
  (sh (string "rm -rf " (sh-quote base)))
  (sh (string "mkdir -p " (sh-quote base)))
  base)

(def work (fresh-dir (string "/tmp/qocq-pilot-" (math/floor (* 1000 (os/clock))))))

(def source (string pilot-dir "/invariant_basics.v"))
(def target (string work "/invariant_basics.v"))
(spit target (string (slurp source)))

(def cmd
  (string "eval $(opam env --switch=qocq --set-switch) && cd " (sh-quote work)
          " && rocq compile invariant_basics.v"))
(printf "PILOT source=%s work=%s" source work)
(def rc (sh cmd))
(def vo-exists (not (nil? (os/stat (string work "/invariant_basics.vo")))))
(printf "rocq compile rc=%d vo=%s" rc (if vo-exists "present" "missing"))
(def ok (and (= rc 0) vo-exists))
(print (if ok "RESULT: pass" "RESULT: fail"))
(print "END-MARKER-ROCQ-PILOT")
(os/exit (if ok 0 1))
