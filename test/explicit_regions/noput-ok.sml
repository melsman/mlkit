(* The helper's allocation must remain local to the constrained call. *)
fun print (s:string) : unit = prim("printStringML", s)
fun show () =
    let val r = ref "ok\n"
    in print (prim("!", r) : string)
    end

val rec run `e : (unit #e -> unit) while noput e =
    fn () => show ()

val () = run ()
