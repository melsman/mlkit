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
fun pending 0 = 0
  | pending i = 1 + pending (i-1)
(* Mixing tail and non-tail instances must preserve arrow effects. *)
fun filter p [] = []
  | filter p (x::xs) = if p x then x :: filter p xs else filter p xs
SML
    "$MLKIT" "-$mode" "-$flag" -no_basislib -no_unbox_funargs -max_inl_sz 0 \
      -Pcee -c "$testname.sml" > "$testname.log" 2>&1 || {
      cat "$testname.log" >&2
      exit 1
    }
    for name in loop refLoop pending; do
      expected=$flag
      if [ "$name" = pending ]; then expected=no_ptc; fi
      if grep -q "jmp $name" "$testname.log"; then actual=ptc; else actual=no_ptc; fi
      if ! grep -q "fun $name" "$testname.log" || [ "$actual" != "$expected" ]; then
        echo "Unexpected call kind for $name in $testname" >&2
        cat "$testname.log" >&2
        exit 1
      fi
    done
  done
done
