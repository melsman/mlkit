#!/bin/sh
set -eu
: "${SML_LIB:?Set SML_LIB to the compiler source checkout}"
MLKIT=${MLKIT:-$SML_LIB/bin/mlkit}
scratch=$(mktemp -d "${TMPDIR:-/tmp}/mlkit-region-parameters.XXXXXX")
echo "Region parameter test outputs: $scratch"
cd "$scratch"

# The result of pair is finite. The loop overwrites its argument tuple.
# Exported functions need the general convention even with a known caller.
# The list entries use infinite storage with both incoming modes.
# Building the tail first forces the final helper to append at the top.
cat > parameters.sml <<'SML'
infix + -
infixr 5 ::
local
  fun pair 0 = (1,2)
    | pair n = pair (n-1)
  fun loop (0,x) = x
    | loop (n,x) = loop (n-1,n+x)
in
  val answer = let val (a,b) = pair 8 in loop (a,b) end
end
fun exported 0 = (3,4)
  | exported n = exported (n-1)
val other = exported 5
local
  fun entry 0 = (5,6)
    | entry n = entry (n-1)
  fun build 0 = []
    | build n = entry n :: build (n-1)
in
  val total = case build 7 of [] => 0 | (x,y)::_ => x+y
end
local
  fun next 0 = (7,8)
    | next n = next (n-1)
  fun chain 0 = []
    | chain n = let val xs = chain (n-1) in next n :: xs end
in
  val first = case chain 8 of [] => 0 | (x,y)::_ => x+y
end
SML

expect() {
  grep -Eq "$1" "$name.ir" || {
    echo "Expected $1 in $name" >&2
    cat "$name.log" >&2
    exit 1
  }
}

for mode in no_gc gc gengc; do
  for flag in specialise_region_parameters no_specialise_region_parameters; do
    name=$mode-$flag
    cp parameters.sml "$name.sml"
    "$MLKIT" "-$mode" -ptc --no_reuse_region_storage "--$flag" -no_basislib -no_unbox_funargs \
      -max_inl_sz 0 -Pccp -c "$name.sml" > "$name.log" 2>&1 || {
      cat "$name.log" >&2
      exit 1
    }
    tr -d '[:space:]' < "$name.log" > "$name.ir"
    expect '\(3,4\)sat_ff'
    if [ "$flag" = specialise_region_parameters ]; then
      expect '\(1,2\)attop_lf'
      expect '\(5,6\)sat_fi'
      expect '\(7,8\)attop_fi'
      expect '\([^(),]+,[^(),]+\)atbot_li'
    else
      expect '\(1,2\)sat_ff'
      expect '\(5,6\)sat_ff'
      expect '\(7,8\)sat_ff'
      expect '\([^(),]+,[^(),]+\)sat_fi'
    fi
  done
done

# A private accumulator can reuse one slot. A growing list and an
# exported accumulator must keep their infinite regions.
cat > reuse.sml <<'SML'
infix + -
infixr 5 ::
local
  fun loop (0,x) = x
    | loop (n,x) = loop (n-1,n+x)
  fun build 0 = []
    | build n = n :: build (n-1)
in
  val answer = loop (10,0)
  val list = build 10
end
fun public (0,x) = x
  | public (n,x) = public (n-1,n+x)
val other = public (10,0)
SML

for mode in no_gc gc gengc; do
  for flag in reuse_region_storage no_reuse_region_storage; do
    name=$mode-$flag
    cp reuse.sml "$name.sml"
    "$MLKIT" "-$mode" -ptc "--$flag" -no_basislib -no_unbox_funargs \
      -max_inl_sz 0 -Ppse -c "$name.sml" > "$name.log" 2>&1 || {
      cat "$name.log" >&2
      exit 1
    }
    tr -d '[:space:]' < "$name.log" > "$name.ir"
    expect 'funpublic\[r[0-9]+:inf\]'
    expect 'funbuild\[r[0-9]+:inf\]'
    if [ "$flag" = reuse_region_storage ]; then
      expect 'funloop\[r[0-9]+:[1-9][0-9]*\]'
    else
      expect 'funloop\[r[0-9]+:inf\]'
    fi
  done
done

# Both list results escape into the same region. The recursive call
# forwards those two handles but supplies a fresh region for the pair.
# A caller with distinct destinations or an exported entry prevents sharing.
cat > lists.sml <<'SML'
infix + -
infixr 5 ::
fun build 0 = ([],[])
  | build n = let val (xs,ys) = build (n-1)
              in (n::xs,(n+1)::ys)
              end
SML
for example in shared distinct public; do
  {
    if [ "$example" != public ]; then echo local; fi
    cat lists.sml
    if [ "$example" != public ]; then echo in; fi
    echo 'val (a,b) = build 8'
    if [ "$example" = distinct ]; then
      echo 'val c = case build 4 of (x::_,y::_) => x + y | _ => 0'
    fi
    if [ "$example" != public ]; then echo end; fi
  } > "$example.sml"
  for mode in no_gc gc gengc; do
    for flag in coalesce_region_parameters no_coalesce_region_parameters; do
      name=$mode-$flag-$example
      cp "$example.sml" "$name.sml"
      "$MLKIT" "-$mode" "--$flag" -no_basislib -max_inl_sz 0 -Pccp -c "$name.sml" > "$name.log" 2>&1 || {
        cat "$name.log" >&2
        exit 1
      }
      tr -d '[:space:]' < "$name.log" > "$name.ir"
      if [ "$example" = shared ] && [ "$flag" = coalesce_region_parameters ]; then
        expect 'reg_args=<[^,>]+,[^,>]+>'
      else
        expect 'reg_args=<[^,>]+,[^,>]+,[^,>]+>'
      fi
    done
  done
done
