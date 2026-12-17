(* Refine allocation instructions for local fix-bound functions. The caller
 * still passes the ordinary tagged handle. Neither physical sizes nor the
 * calling convention (including forwarding of region arguments) change. *)
structure RegionSpecialise =
struct
  val enabled = Flags.add_bool_entry
      {long="specialise_region_parameters", short=NONE, item=ref true, neg=true,
       menu=["Control Region Analyses", "Regions", "specialise region parameters"],
       desc="Use known region representations and storage modes at local allocation sites."}

  datatype state = Finite | Top | Bottom
  datatype node = Node of {seen:state list ref, edges:((state -> state) * node) list ref}
  fun fresh () = Node {seen=ref [], edges=ref []}
  val unknown = [Finite,Top,Bottom]

  (* Collect constraints during normalisation. Each place has a unique binder.
   * Connect the edges afterwards so mutually recursive calls need no ordering. *)
  fun collect exports =
    let
      val functions = ref Lvars.Map.empty
      val places = ref Effect.Map.empty
      val calls = ref []
      val public = ref exports
      val work = ref []
      fun send (n as Node {seen,...}) s =
          if List.exists (fn t => s = t) (!seen) then ()
          else (seen := s :: !seen; work := (n,s) :: !work)
      fun bind (r,states) =
          let val n = fresh ()
          in places := Effect.Map.add (r,n,!places)
           ; List.app (send n) states
           ; n
          end
      fun observe e =
          case e of
              MulExp.LETREGION {rhos,...} =>
              List.app (fn (r,size) =>
                           ignore (bind (r,case size of PhysSizeInf.INF => [Top]
                                                      | _ => [Finite]))) (!rhos)
            | MulExp.FIX {functions=fs,...} =>
              List.app (fn {lvar,rhos_formals,...} =>
                           let val ns = map (fn (r,_) => bind (r,[])) (!rhos_formals)
                           in functions := Lvars.Map.add (lvar,ns,!functions)
                           end) fs
            | MulExp.VAR {lvar,fix_bound=true,rhos_actuals=ref (args as _::_),...} =>
              calls := (lvar,args) :: !calls
            | MulExp.FRAME {declared_lvars,...} =>
              public := map #lvar declared_lvars @ !public
            | _ => ()

      (* Only infinite handles carry a mode bit. SAT passes it through. *)
      fun mode m Finite = Finite
        | mode m _ = m
      fun connect (arg,target) =
          let val (r,f) = case arg of
                              AtInf.ATTOP (r,_) => (r,mode Top)
                            | AtInf.ATBOT (r,_) => (r,mode Bottom)
                            | AtInf.SAT (r,_) => (r,fn s => s)
          in case Effect.Map.lookup (!places) r of
                 NONE => List.app (send target) unknown
               | SOME (Node {edges,...}) => edges := (f,target) :: !edges
          end
      fun withFormals l f =
          case Lvars.Map.lookup (!functions) l of NONE => () | SOME ns => f ns
      fun propagate () =
          case !work of
              [] => ()
            | (Node {edges,...},s)::rest =>
              (work := rest; List.app (fn (f,n) => send n (f s)) (!edges); propagate ())

      fun solve () =
          let val () = List.app (fn (l,args) =>
                                  withFormals l (fn ns => ListPair.appEq connect (args,ns))) (!calls)
              fun escape n = List.app (send n) unknown
              val () = List.app (fn l => withFormals l (List.app escape)) (!public)
              val () = propagate ()
              (* Unseeded cycles have no known entry. Keep them conservative. *)
              val () = Effect.Map.Fold (fn ((_,n as Node {seen,...}),()) =>
                                           if null (!seen) then escape n else ()) () (!places)
              val () = propagate ()
          in fn r => case Effect.Map.lookup (!places) r of
                         SOME (Node {seen,...}) => !seen
                       | NONE => unknown
          end
    in if enabled () then (observe,solve)
       else (fn _ => (),fn () => fn _ => unknown)
    end
end
