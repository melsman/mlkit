(* Refine allocation paths and share identical tagged handles at private
 * calls. The logical places, storage modes and physical sizes stay intact. *)
structure RegionSpecialise =
struct
  val enabled = Flags.add_bool_entry
      {long="specialise_region_parameters", short=NONE, item=ref true, neg=true,
       menu=["Control Region Analyses", "Regions", "specialise region parameters"],
       desc="Use known region representations and storage modes at local allocation sites."}

  val coalesce = Flags.add_bool_entry
      {long="coalesce_region_parameters", short=NONE, item=ref true, neg=true,
       menu=["Control Region Analyses", "Regions", "coalesce region parameters"],
       desc="Share identical region arguments at private calls."}
  val report = Flags.add_bool_entry
      {long="report_region_coalescing", short=NONE, item=ref false, neg=false,
       menu=["Control Region Analyses", "Regions", "report region coalescing"],
       desc="Report reductions in the number of physical region parameters."}

  (* Each group lists original argument positions, with its representative
   * first. Start with one group per private function. Split it whenever a
   * call supplies different places or modes. Equality is inductive over
   * dynamic calls: even recursive forwarding must preserve each group.
   * Snapshot a call before splitting, since it may be a self-call. *)
  fun partitions candidates calls =
    let
      val reps = ref Effect.Map.empty
      val users = ref Effect.Map.empty
      val jobs = ref []
      fun representative r =
          case Effect.Map.lookup (!reps) r of SOME p => p | NONE => r
      fun change (r,p) =
          if Effect.eq_effect (representative r,p) then ()
          else (reps := Effect.Map.add (r,p,!reps);
                case Effect.Map.lookup (!users) r of
                    NONE => ()
                  | SOME fs => List.app (fn f => f ()) fs)
      fun init ((l,rs),acc) =
          let val v = Vector.fromList rs
              val group = List.tabulate (Vector.length v,fn i => i)
              val () = List.app (fn r => change (r,Vector.sub(v,0))) rs
          in Lvars.Map.add (l,(v,ref [group]),acc)
          end
      val groups = Lvars.Map.Fold init Lvars.Map.empty candidates
      fun argument a =
          case a of AtInf.ATTOP (r,_) => (r,0)
                  | AtInf.ATBOT (r,_) => (r,1)
                  | AtInf.SAT (r,_) => (r,2)
      fun connect (l,args) =
          case Lvars.Map.lookup groups l of
              NONE => ()
            | SOME (rs,gs) =>
              let
                val actuals = Vector.fromList (map argument args)
                val pending = ref false
                fun refine () =
                  let
                    val () = pending := false
                    val keys = Vector.map (fn (r,m) => (representative r,m)) actuals
                    fun same i j =
                        let val (a,x) = Vector.sub(keys,i)
                            val (b,y) = Vector.sub(keys,j)
                        in x = y andalso Effect.eq_effect(a,b)
                        end
                    fun split ([],acc) = acc
                      | split ([i],acc) = [i]::acc
                      | split (i::is,acc) =
                        let val (rest,other) = List.partition (same i) is
                        in (i::rest)::split (other,acc)
                        end
                    val next = List.foldr split [] (!gs)
                    fun update [] = ()
                      | update (i::is) =
                        List.app (fn j => change (Vector.sub(rs,j),Vector.sub(rs,i))) (i::is)
                  in
                    if length next = length (!gs) then ()
                    else (gs := next; List.app update next)
                  end
                fun enqueue () =
                    if !pending then () else (pending := true; jobs := refine :: !jobs)
                fun depend (r,_) =
                    case Effect.Map.lookup (!reps) r of
                        NONE => ()
                      | SOME _ =>
                        let val fs = case Effect.Map.lookup (!users) r of NONE => [] | SOME fs => fs
                        in users := Effect.Map.add (r,enqueue::fs,!users)
                        end
              in Vector.app depend actuals; enqueue ()
              end
      fun drain () =
          case !jobs of [] => () | job::rest => (jobs := rest; job (); drain ())
      val () = List.app connect calls
      val () = drain ()
      fun save ((l,(rs,gs)),acc) =
          let val n = Vector.length rs
              val k = length (!gs)
          in
            if n = k then acc
            else (if report () then
                    TextIO.print ("Region coalescing: " ^ Lvars.pr_lvar l ^ " " ^
                                  Int.toString n ^ " -> " ^ Int.toString k ^ "\n")
                  else ();
                  Lvars.Map.add (l,!gs,acc))
          end
    in Lvars.Map.Fold save Lvars.Map.empty groups
    end

  datatype state = Finite | Top | Bottom
  datatype node = Node of {seen:state list ref, edges:((state -> state) * node) list ref}
  fun fresh () = Node {seen=ref [], edges=ref []}
  val unknown = [Finite,Top,Bottom]

  (* Collect constraints during normalisation. Each place has a unique binder.
   * Connect the edges afterwards so mutually recursive calls need no ordering. *)
  fun collect exports =
    let
      val share = coalesce () andalso not (Flags.is_on "region_profile")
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
                           let val ns = map (fn (r,_) => (r,bind (r,[]))) (!rhos_formals)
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
          case Lvars.Map.lookup (!functions) l of NONE => () | SOME ns => f (map #2 ns)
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
              (* Exclude public entries and unseeded components before
               * completing the conservative state solution. *)
              fun candidate ((l,rs as _::_::_),acc) =
                  if List.exists (fn (_,Node {seen,...}) => null (!seen)) rs then acc
                  else Lvars.Map.add (l,map #1 rs,acc)
                | candidate (_,acc) = acc
              val plans =
                  if share then
                    let val private = List.foldl (fn (l,m) => Lvars.Map.add (l,[],m)) (!functions) (!public)
                    in partitions (Lvars.Map.Fold candidate Lvars.Map.empty private) (!calls)
                    end
                  else Lvars.Map.empty
              (* Unseeded cycles have no known entry. Keep them conservative. *)
              val () = Effect.Map.Fold (fn ((_,n as Node {seen,...}),()) =>
                                           if null (!seen) then escape n else ()) () (!places)
              val () = propagate ()
          in ((fn r => case Effect.Map.lookup (!places) r of
                         SOME (Node {seen,...}) => !seen
                       | NONE => unknown),plans)
          end
    in if enabled () orelse share then (observe,solve)
       else (fn _ => (),fn () => (fn _ => unknown,Lvars.Map.empty))
    end
end
