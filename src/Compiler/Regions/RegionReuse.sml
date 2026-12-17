(* A region can have unbounded multiplicity but require only one slot.
 * SMA establishes that ATBOT may discard the entire previous contents.
 * SAT has the same property if all incoming handles are bottom handles.
 * Connect actuals and formals in both directions: we change the physical
 * representation only for a complete, private component. *)
structure RegionReuse =
struct
  open MulExp
  val enabled = Flags.add_bool_entry
      {long="reuse_region_storage", short=NONE, item=ref true, neg=true,
       menu=["Control Region Analyses", "Regions", "reuse finite storage"],
       desc="Use finite storage for bounded allocations that always overwrite a private region."}
  val report = Flags.add_bool_entry
      {long="report_region_reuse", short=NONE, item=ref false, neg=false,
       menu=["Control Region Analyses", "Regions", "report region reuse"],
       desc="Report infinite region bindings and parameters converted to finite storage."}

  datatype node = N of {place:place, formal:bool, blocked:bool ref, seen:bool ref,
                        writes:bool ref, neighbours:node list ref}

  fun collect (exports,_,exportedRegions) =
    let
      val nodes = ref Effect.Map.empty
      val functions = ref Lvars.Map.empty
      val calls = ref []
      val public = ref exports
      fun bind formal (r,Mul.INF) =
          let val n = N {place=r,formal=formal,blocked=ref false,seen=ref false,
                         writes=ref false,neighbours=ref []}
          in nodes := Effect.Map.add (r,n,!nodes)
          end
        | bind _ _ = ()
      fun lookup r = Effect.Map.lookup (!nodes) r
      fun block (N {blocked,...}) = blocked := true
      fun exclude r = Option.app block (lookup r)
      fun place (AtInf.ATTOP r) = r
        | place (AtInf.ATBOT r) = r
        | place (AtInf.SAT r) = r
      fun reject a = exclude (place a)
      fun bottom (AtInf.ATBOT _,false) = true
        | bottom (AtInf.SAT _,true) = true
        | bottom _ = false
      fun write a =
          case lookup (place a) of
              SOME (n as N {formal,writes,...}) =>
                if bottom (a,formal) then writes := true else block n
            | NONE => ()

      (* The free-variable traversal visits binders before uses and skips
       * the synthetic FN wrapper of a FIX. Ignore static literals. Only
       * accept operations with known finite storage conventions. *)
      fun observe e =
          case e of
              LETREGION {rhos,...} => List.app (bind false) (!rhos)
            | FIX {functions=fs,shared_clos,...} =>
              (reject shared_clos;
               List.app (fn {lvar,rhos_formals,...} =>
                 let val rs = !rhos_formals
                 in List.app (bind true) rs;
                    functions := Lvars.Map.add (lvar,map #1 rs,!functions)
                 end) fs)
            | VAR {lvar,fix_bound=true,rhos_actuals=ref (args as _::_),...} =>
              calls := (lvar,args) :: !calls
            | VAR _ => ()
            | FRAME {declared_lvars,...} => public := map #lvar declared_lvars @ !public
            | RECORD (a,ts) => Option.app (if null ts then reject else write) a
            | BLOCKF64 (a,ts) => if null ts then reject a else write a
            | REF (a,_) => write a
            | CON0 {alloc,aux_regions,...} =>
              (Option.app write alloc; List.app reject aux_regions)
            | CON1 ({alloc,...},_) => Option.app write alloc
            | CCALL ({name="__f64_to_real",rhos_for_result=[(a,SOME i)],...},_) =>
              if i > 0 then write a else reject a
            | CCALL ({rhos_for_result,...},_) => List.app (reject o #1) rhos_for_result
            | RESET_REGIONS ({regions_for_resetting,...},_) => List.app reject regions_for_resetting
            | FN {alloc,...} => reject alloc
            | EXCEPTION (_,_,_,a,_) => reject a
            | EXCON (_,SOME (a,_)) => reject a
            | SCRATCHMEM (_,a) => reject a
            | INTEGER (_,_,a) => Option.app reject a
            | WORD (_,_,a) => Option.app reject a
            | _ => ()

      (* Calls to imported functions, exported entries, mixed multiplicities
       * and any ATTOP edge prevent conversion. This includes aliased actuals
       * for which SMA cannot establish that the old contents are dead. *)
      fun connect (a,r) =
          case (lookup (place a),lookup r) of
              (SOME (x as N {formal,neighbours=xs,...}),SOME (y as N {neighbours=ys,...})) =>
              if bottom (a,formal) then (xs := y :: !xs; ys := x :: !ys)
              else (block x; block y)
            | (src,dst) => (Option.app block src; Option.app block dst)
      fun call (l,args) =
          case Lvars.Map.lookup (!functions) l of
              NONE => List.app reject args
            | SOME rs => ListPair.appEq connect (args,rs)
      fun visit ([],acc) = acc
        | visit ((n as N {seen,neighbours,...})::todo,acc) =
          if !seen then visit (todo,acc)
          else (seen := true; visit (!neighbours @ todo,n::acc))
      fun solve declare =
          let
            val locals = ref 0
            val params = ref 0
            fun convert (N {place,formal,...}) =
                let val count = if formal then params else locals
                in declare place; count := !count + 1
                end
            fun component ((_,n),()) =
                let val ns = visit ([n],[])
                in if List.exists (fn N {blocked,...} => !blocked) ns
                      orelse not (List.exists (fn N {formal,...} => not formal) ns)
                      orelse not (List.exists (fn N {writes,...} => !writes) ns)
                   then () else List.app convert ns
                end
            val () = List.app call (!calls)
            val () = List.app exclude exportedRegions
            val () = List.app (fn l => Option.app (List.app exclude)
                                      (Lvars.Map.lookup (!functions) l)) (!public)
            val () = Effect.Map.Fold component () (!nodes)
          in
            if report () then
              TextIO.print ("Region reuse: " ^ Int.toString (!locals) ^ " bindings, " ^
                            Int.toString (!params) ^ " parameters\n")
            else ()
          end
    in
      if enabled () andalso Flags.is_on "region_inference" then (observe,solve)
      else (fn _ => (),fn _ => ())
    end
end
