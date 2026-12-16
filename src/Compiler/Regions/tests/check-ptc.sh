#!/bin/sh
set -eu
: "${SML_LIB:?Set SML_LIB to the compiler source checkout}"
MLKIT=${MLKIT:-$SML_LIB/bin/mlkit}
scratch=$(mktemp -d "${TMPDIR:-/tmp}/mlkit-ptc.XXXXXX")
echo "Tail-call test outputs: $scratch"
cd "$scratch"
for mode in no_gc gc gengc; do
  for flag in ptc no_ptc; do
    testname=tail-$mode-$flag
    cat > "$testname.sml" <<'SML'
infix + -
infixr 5 ::
fun loop (0, n) = n
  | loop (i, n) = loop (i-1, n+1)
fun refLoop 0 = 0
  | refLoop i = let val p = ref (i-1)
                in case p of ref 0 => refLoop 0 | ref j => refLoop j end
(* The recursive argument contains two distinct result regions. *)
fun advance (0, state) = state
  | advance (n, state) = advance (n-1, (ref n, ref n))
(* sumTo may pass its list region on a jump. Its eta-expanded wrapper
 * must allocate that region on each invocation. *)
fun build 0 = []
  | build n = n :: build (n-1)
fun sum ([], acc) = acc
  | sum (x::xs, acc) = sum (xs, acc+x)
fun sumTo n = sum (build n,0)
fun choose b = if b then sumTo else fn n => n
fun pending 0 = 0
  | pending i = 1 + pending (i-1)
(* Keep the original scopes for groups that also recurse under a constructor. *)
fun mixed (0,n) = [n]
  | mixed (1,n) = n :: mixed (0,n)
  | mixed (i,n) = mixed (i-1,n+1)
(* Mixing tail and non-tail instances must preserve arrow effects. *)
fun filter p [] = []
  | filter p (x::xs) = if p x then x :: filter p xs else filter p xs
(* A recursive instance can mention a region without allocating in it.
 * Keep that region available for unification on the next iteration. *)
val z = ref 0
datatype exp = A of int ref | C of exp | B of exp * exp
fun parse n =
 let fun base 0 = one (0,A z)
       | base i = one (i-1,base (i-1))
     and one (0,e) = e
       | one (1,e) = two (0,e,base 0)
       | one (2,e) = one (1,C e)
       | one (i,e) = two (i-1,e,A z)
     and two (0,e,f) = B (e,f)
       | two (i,e,f) = one (i-1,B (e,f))
 in base n end
SML
    "$MLKIT" "-$mode" "-$flag" -no_basislib -no_unbox_funargs -max_inl_sz 0 \
      -Pcee -c "$testname.sml" > "$testname.log" 2>&1 || {
      cat "$testname.log" >&2
      exit 1
    }
    # Check the two allocations independently of region numbering and line breaks.
    if ! sed -n '/fun advance /,/fun pending /p' "$testname.log" |
         tr '(),\n' '    ' |
         awk '{
           for (i = 1; i <= NF-2; i++)
             if ($i == "ref" && $(i+2) ~ /^r[0-9]+$/) regions[$(i+2)] = 1
         }
         END {
           for (r in regions) n++
           exit (n != 2)
         }'; then
      echo "Expected separate regions for the two references in advance ($testname)" >&2
      cat "$testname.log" >&2
      exit 1
    fi
    if [ "$flag" = ptc ]; then
      if ! grep -q 'sumTo\[atbot ' "$testname.log" ||
         ! sed -n '/fun sumTo /,/fun choose /p' "$testname.log" | grep -q 'jmp sum\['; then
        echo "Expected a local region in the wrapper and a jump inside sumTo ($testname)" >&2
        cat "$testname.log" >&2
        exit 1
      fi
    fi
    for name in loop refLoop advance pending mixed; do
      expected=$flag
      if [ "$name" = pending ] || [ "$name" = mixed ]; then expected=no_ptc; fi
      if grep -q "jmp $name" "$testname.log"; then actual=ptc; else actual=no_ptc; fi
      if ! grep -q "fun $name" "$testname.log" || [ "$actual" != "$expected" ]; then
        echo "Unexpected call kind for $name in $testname" >&2
        cat "$testname.log" >&2
        exit 1
      fi
    done
  done
done
