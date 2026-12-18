(* Generate Target Code *)

functor CodeGenArm64(structure LineStmt: LINE_STMT
                     where type con = Con.con
                     where type excon = Excon.excon
                     where type lvar = Lvars.lvar
                     where type label = AddressLabels.label
                     where type place = Effect.effect
                     where type StringTree = PrettyPrint.StringTree
                     where type cc = CallConv.cc
                   structure SubstAndSimplify: SUBST_AND_SIMPLIFY
                    where type ('a,'rhs,'c) LinePrg = ('a,'rhs,'c) LineStmt.LinePrg
                     where type lvar = Lvars.lvar
                     where type place = Effect.effect
                     where type reg = InstsArm64.reg
                     where type label = AddressLabels.label)
    : CODE_GEN =
struct
  structure LS = LineStmt
  structure SS = SubstAndSimplify
  structure A = InstsArm64
  open CodeGenUtilArm64
  (* Builders compose in instruction order and apply to the suffix right to left. *)
  infixr 5 ++
  type builder = A.inst list -> A.inst list
  fun ((f : builder) ++ (g : builder)) x = f(g x)
  fun one (i : A.inst) code = i :: code
  fun instruction make args code = make args :: code
  type label = AddressLabels.label
  type ('s,'o,'a) LinePrg = ('s,'o,'a) LS.LinePrg
  type offset = int
  type StoreTypeCO = SS.StoreTypeCO
  type AtySS = SS.Aty
  type AsmPrg = A.AsmPrg
  fun emit (code,file) = A.emit(A.optimise code,file)
  val messages_p = Flags.is_on0 "messages"
  fun message f = if messages_p() then print(f()) else ()
  val extra_gc_checks = Flags.add_bool_entry
    {long = "extra_gc_checks",short = NONE,item = ref false,neg = false,
     menu = ["Compiler","extra GC checks"],desc = "Collect at every ARM64 function entry."}
  val alloc_protect_always = Flags.add_bool_entry
    {long = "alloc_protect_always",short = NONE,item = ref false,neg = false,
     menu = ["Compiler","always protect allocation"],desc = "Always protect parallel allocation."}
  fun parallel () = Flags.is_on "parallelism"
  fun unprotected () = Flags.is_on "parallelism_alloc_unprotected"
  val gc = Flags.is_on0 "garbage_collection"
  val gengc = Flags.is_on0 "generational_garbage_collection"
  val tagged = BackendInfo.tag_values
  val profiling = Flags.is_on0 "region_profile"
  val allocationProfile = Flags.is_on0 "region_profile"
  val allocationFunction = ref "<entry>"
  val allocationSites = ref ([] : (int * lab) list)
  val allocationIR = ref (NameLab "unused_ir_identity")
  val sampledProfile = Flags.is_on0 "region_profile"
  val rpRegions : ((Effect.effect * LS.phsize) * int) list ref = ref []
  fun rpSourceSlot l = NameLab("mlkit_rp_source_" ^ AddressLabels.pr_label l)
  val rpSource = ref (NameLab "unused_rp_source")
  val rpUnit = ref (NameLab "unused_rp_unit")
  (* Linked unit tables retain every emitted function, including library code.
   * End labels follow the complete body and survive instruction relaxation. *)
  fun codeMetadata () = true (* Passive ranges do not change executable instructions. *)
  val codeRanges = ref ([] : string list list)
  fun rpCodeUnit l = NameLab("mlkit_rp_code_" ^ AddressLabels.pr_label l)
  val rpName = ref (fn (_:string) => NameLab "unused_rp_name")
  val rpFrame = ref 0
  val rpArgs = ref 0
  val tagPairs = Flags.is_on0 "tag_pairs"
  fun payload () = if tagged() then 8 else 0
  fun slot fsz off = 8*(fsz-off-1)
  (* Keep fragments in reverse insertion order; never copy accumulated data. *)
  val staticChunks : A.inst list list ref = ref []
  fun addStatic code = staticChunks := code :: !staticChunks
  fun staticDataInto code =
    foldl (fn (chunk,code) => foldr (op ::) code chunk) code (!staticChunks)
  fun numberInto {value,precision} dst code =
    if tagged() andalso precision = 64 then
      let
        val l = DatLab(AddressLabels.new_named "arm64_integer")
        val () = addStatic
          [Directive(Data),Directive(Align 3),Label l,
           Directive(Quad ["0x" ^ Word.toString(BackendInfo.tag_word_boxed true)]),
           Directive(Quad ["0x" ^ IntInf.fmt StringCvt.HEX
             (IntInf.mod(value,18446744073709551616))])]
      in
        addressInto (l,dst) code
      end
    else if precision = 32 then
      constantInto ((if tagged() then 2 * IntInf.mod(value,4294967296) + 1
                     else IntInf.mod(value,4294967296)),dst) code
    else constantInto
      (if precision = 63 orelse precision = 31 orelse ((precision = 8 orelse precision = 32) andalso tagged())
       then 2*value+1 else value,dst) code
  fun readInto fsz aty dst code =
    case aty of
      SS.PHREG_ATY src => moveInto (src,dst) code
    | SS.STACK_ATY off => loadInto (SP,slot fsz off,dst) code
    | SS.INTEGER_ATY n => numberInto n dst code
    | SS.WORD_ATY n => numberInto n dst code
    | SS.REG_I_ATY off =>
        (addOffsetInto (SP,slot fsz off,dst)
           ++ instruction A.orr (R(dst),R(dst),I(1))) code
    | SS.REG_F_ATY off => addOffsetInto (SP,slot fsz off,dst) code
    | SS.DROPPED_RVAR_ATY => constantInto (0,dst) code
    | SS.UNIT_ATY => constantInto (1,dst) code
    | _ => unsupported ("operand " ^ SS.pr_aty aty)
  (* Reading these values into x16 leaves an address in x17 intact. Large
   * stack offsets need x17 as scratch and retain the staging fallback. *)
  fun preservesAddress fsz aty =
    case aty of
      SS.PHREG_ATY (X n) => n <> 16 andalso n <> 17
    | SS.STACK_ATY off =>
        let val n = slot fsz off
        in n >= 0 andalso n mod 8 = 0 andalso n <= 32760
        end
    | SS.INTEGER_ATY _ => true
    | SS.WORD_ATY _ => true
    | SS.UNIT_ATY => true
    | _ => false
  fun writeInto fsz dst src code =
    case dst of
      SS.PHREG_ATY d => moveInto (src,d) code
    | SS.STACK_ATY off => storeInto (src,SP,slot fsz off) code
    | SS.UNIT_ATY => code
    | _ => unsupported ("result " ^ SS.pr_aty dst)
  (* Resolve allocated operands without routing them through scratch registers.
   * Materialisation still owns x16/x17; keep those out of the direct GPR path. *)
  fun operandInto fsz aty tmp =
    case (aty,tmp) of
      (SS.PHREG_ATY (src as X n),X _) =>
        if n <> 16 andalso n <> 17 then (src,fn code => code)
        else (tmp,readInto fsz aty tmp)
    | (SS.PHREG_ATY (src as D _),D _) => (src,fn code => code)
    | _ => (tmp,readInto fsz aty tmp)
  fun destinationInto fsz aty tmp =
    case (aty,tmp) of
      (SS.PHREG_ATY (dst as X _),X _) => (dst,fn code => code)
    | (SS.PHREG_ATY (dst as D _),D _) => (dst,fn code => code)
    | _ => (tmp,writeInto fsz aty tmp)
  (* Immediates must denote machine values, not boxed constants. *)
  fun machineConstant aty =
    let
      fun number {value,precision} =
        if tagged() andalso precision = 64 then NONE
        else if precision = 32 then
          SOME(if tagged() then 2 * IntInf.mod(value,4294967296) + 1
               else IntInf.mod(value,4294967296))
        else SOME(if precision = 63 orelse precision = 31 orelse
                     ((precision = 8 orelse precision = 32) andalso tagged()) then 2*value+1 else value)
    in
      case aty of
        SS.INTEGER_ATY n => number n
      | SS.WORD_ATY n => number n
      | _ => NONE
    end
  fun smallImmediate (n:IntInf.int) = n >= 0 andalso n <= 4095
  fun immediate n = I n
  fun compareConstantInto src value code =
    if smallImmediate value then instruction A.cmp (R(src),immediate value) code
    else (constantInto(value,X 17)
       ++ instruction A.cmp (R(src),R(X 17))) code
  fun selectInto fsz aty offset pat code =
    let val (src,load) = operandInto fsz aty (X 16)
        (* A raw FP field already has an allocated D-register destination.
         * Load its bits directly; retain integer staging for other results. *)
        val tmp = case pat of SS.PHREG_ATY (D _) => D 30 | _ => X 16
        val (dst,store) = destinationInto fsz pat tmp
    in (load ++ loadInto(src,offset,dst) ++ store) code
    end
  fun assignInto fsz src dst code =
    case (src,dst) of
      (SS.PHREG_ATY a,_) => writeInto fsz dst a code
    | (SS.STACK_ATY _,SS.PHREG_ATY rhs) => readInto fsz src rhs code
    | (_,SS.PHREG_ATY rhs) =>
        (case rhs of
           X _ => readInto fsz src rhs code
         | _ => (readInto fsz src (X 16) ++ moveInto (X 16,rhs)) code)
    | _ => (readInto fsz src (X 16) ++ writeInto fsz dst (X 16)) code
  fun localFresh () = A.LocalLab(AddressLabels.new_named "arm64")
  (* Stage all arguments before loading their target registers. This handles
   * cycles without destroying input registers and keeps SP aligned. *)
  fun argumentsInto fsz args code =
    let
      val n = length args
      val bytes = 16*((n+1) div 2)
      val () = if n <= 8 then () else unsupported "stack-passed call arguments"
      val code = stackInto (false,bytes) code
      val code = foldr (fn (i,code) => loadInto (SP,8*i,X i) code)
                       code (List.tabulate(n,fn i => i))
      val code = foldri (fn (i,a,code) =>
        (readInto (fsz+bytes div 8) a (X 16)
           ++ storeInto (X 16,SP,8*i)) code)
        code args
    in
      stackInto (true,bytes) code
    end
  fun even n = n + n mod 2
  fun first n xs = List.take(xs,Int.min(n,length xs))
  fun rest n xs = List.drop(xs,Int.min(n,length xs))
  val currentArgs = ref 0
  val currentResults = ref 0
  val currentLoop : (label * A.lab) option ref = ref NONE
  val localLoops : (label * (StoreTypeCO,offset,AtySS) LS.LineStmt list) list ref = ref []
  (* The callee releases its locals, argument area and header. The caller
   * receives a separately aligned result area and then releases that area. *)
  fun resultsInto fsz res code =
    let
      val spilled = Int.max(0,length res-3)
      val rw = even spilled
      val temp = even(length res)
      val code = stackInto (false,8*(temp+rw)) code
      val code = foldri (fn (i,a,code) =>
        (loadInto (SP,8*i,X 16)
           ++ writeInto (fsz+rw+temp) a (X 16)) code) code res
      val code = foldri (fn (i,_,code) =>
        if i<3 then storeInto (X i,SP,8*i) code
        else (loadInto (SP,8*(temp+spilled-1-(i-3)),X 16)
           ++ storeInto (X 16,SP,8*i)) code) code res
    in
      stackInto (true,8*temp) code
    end
  fun registersPlaced regs args =
    List.all (fn (i,a) => case a of SS.PHREG_ATY r => r = List.nth(regs,i)
                                | _ => false)
      (mapi (fn x => x) (first (length regs) args))
  fun mlResultsInto fsz res code =
    if not(registersPlaced [X 0,X 1,X 2] res) then resultsInto fsz res code
    else
      let
        val spilled = rest 3 res
        val n = length spilled
        val rw = even n
        (* Only stack results need copying. Stage them before writing caller
         * slots so overlapping destinations remain safe. *)
        val code = stackInto (false,16*rw) code
        val code = foldri (fn (i,a,code) =>
          (loadInto (SP,8*i,X 16)
           ++ writeInto (fsz+2*rw) a (X 16)) code) code spilled
        val code = foldri (fn (i,_,code) =>
          (loadInto (SP,8*(rw+n-1-i),X 16)
           ++ storeInto (X 16,SP,8*i)) code) code spilled
      in stackInto (true,8*rw) code
      end
  val rpNames = ref []
  fun rpBindingName place =
    case Effect.getRegVar place of
      NONE => "0"
    | SOME _ =>
      let
        val key = Effect.key_of_eps_or_rho place
        val lab = case List.find (fn (id,_) => id = key) (!rpNames) of
                    SOME (_,lab) => lab
                  | NONE =>
                    let val lab = (!rpName) (Effect.pp_eff place)
                    in rpNames := (key,lab) :: !rpNames; lab
                    end
      in pr_lab lab ^ " - ."
      end
  fun rpWords delta =
    let
      fun binding ((place,sz),off) =
        [Int.toString(Effect.key_of_eps_or_rho place),Int.toString(!rpFrame-off-1),
         (case sz of LS.INF => "-1" | LS.WORDS n => Int.toString n),
         rpBindingName place,
         (case Effect.get_place_ty place of NONE => "0"
                                        | SOME ty => Int.toString(Effect.ord_runType ty))]
    in
      ["0x52504d34",Int.toString(!rpFrame+even(!rpArgs)+1),Int.toString delta,
       Int.toString(length(!rpRegions)),pr_lab(!rpUnit) ^ " - .",pr_lab(!rpSource) ^ " - ."] @ List.concat(map binding (!rpRegions))
    end
  fun rpEmit words code =
    let
      fun emit (w,c) =
        if String.isSuffix " - ." w then
          let val anchor = NameLab("mlkit_rp_anchor_" ^ pr_lab(localFresh()))
          in Label anchor :: Directive(Quad [String.substring(w,0,size w-4) ^
                                               " - " ^ pr_lab anchor]) :: c
          end
        else Directive(Quad [w]) :: c
    in foldl emit code words
    end
  fun rpCurrentMap () =
    let
      val lab = localFresh()
      val () = addStatic (Directive(Data) :: Directive(Align 3) :: rpEmit (rpWords 0) [Label lab])
    in lab
    end
  (* Return PCs anchor inline descriptors, just as on X64. The branch to
   * the callee skips the data; returning through x30 reaches executable code. *)
  fun rpContinuationInto pc delta bv code =
    if sampledProfile() then Directive(Align 3) ::
      foldl (fn (w,c) => Directive(Quad ["0x" ^ Word32.fmt StringCvt.HEX w]) :: c)
        (rpEmit (rpWords delta) (Label pc :: code)) (if gc() then bv else [])
    else if gc() then Directive(Align 3) ::
      foldl (fn (w,c) => Directive(Quad ["0x" ^ Word32.fmt StringCvt.HEX w]) :: c) (Label pc :: code) bv
    else Label pc :: code
  datatype target = Direct of label | Indirect of SS.Aty
  fun callInto target pc code =
    if gc() orelse sampledProfile() then
      (addressInto (pc,X 30)
         ++ instruction (case target of Direct _ => A.b | Indirect _ => A.br) (case target of Direct l => L(MLFunLab l) | Indirect _ => R(X 17))) code
    else
      (instruction (case target of Direct _ => A.bl | Indirect _ => A.blr) (case target of Direct l => L(MLFunLab l) | Indirect _ => R(X 17))) code
  fun unitSymbol lab suffix = NameLab(AddressLabels.pr_label lab ^ "_arm64_" ^ suffix)
  fun mlcallInto tail fsz target {args,reg_args,fargs,clos,res,bv} code =
    let
      val suffix = code
      val returnLabel = localFresh()
      val gp = (case clos of NONE => [] | SOME a => [a]) @ args @ reg_args
      val fp = fargs
      val sa = rest 8 gp @ rest 8 fp
      val ac = length sa
      val aw = even ac
      val rc = Int.max(0,length res-3)
      val rw = even rc
      (* RegAlloc has already placed ML register arguments. The fallback also
       * supports direct users of the code generator with unresolved operands. *)
      val placed = registersPlaced (map X AbiArm64.mlArgumentGPRs) gp andalso
                   registersPlaced (map D AbiArm64.mlArgumentFPRs) fp
      val staged = (if placed then sa else gp @ fp) @
                   (case target of Direct _ => [] | Indirect a => [a])
      val sw = even(length staged)
      val newCall = aw+2+rw
      val oldArg = even(!currentArgs)+2
      val workspace = if tail then sw+aw+2 else sw+newCall
      val dest = if tail then workspace+fsz+oldArg-(aw+2) else sw
      val () = if tail andalso rc <> !currentResults then
                 unsupported "tail call with incompatible result area" else ()
      val stackArgs = if placed then List.tabulate(ac,fn i => i)
                      else mapi (fn (i,_) => i+8) (rest 8 gp) @
                      mapi (fn (i,_) => length gp+8+i) (rest 8 fp)
      val code = if tail then
          (case target of
             Direct l => A.b (L(MLFunLab l))
           | Indirect _ => A.br (R(X 17))) :: code
        else (callInto target returnLabel
           ++ rpContinuationInto returnLabel (rw+1) bv
           ++ mlResultsInto fsz res) code
      val code = stackInto (false,8*(if tail then dest else sw)) code
      val code = case target of
                   Direct _ => code
                 | Indirect _ => (loadInto (SP,8*(length staged-1),X 17)
                    ++ loadInto (X 17,payload(),X 17)) code
      val code = if placed then code else foldri (fn (i,_,code) => loadInto (SP,8*(length gp+i),D i) code)
                        code (first 8 fp)
      val code = if placed then code else
        foldri (fn (i,_,code) => loadInto (SP,8*i,X i) code) code (first 8 gp)
      val code = if tail then
                   (loadInto (SP,8*(workspace+fsz+even(!currentArgs)),X 29)
                      ++ loadInto (SP,8*(workspace+fsz+even(!currentArgs)+1),X 30)) code
                 else code
      val code = foldri (fn (i,source,code) =>
        (loadInto (SP,8*source,X 16)
           ++ storeInto (X 16,SP,8*(dest+ac-1-i))) code)
        code stackArgs
      val code = foldri (fn (i,a,code) =>
        (readInto (fsz+workspace) a (X 16)
           ++ storeInto (X 16,SP,8*i)) code) code staged
    in
      case (tail,placed,ac,target,!currentLoop) of
        (true,true,0,Direct target,SOME (self,loop)) =>
          if AddressLabels.eq(target,self) then instruction A.b (L(loop)) suffix
          else stackInto (true,8*workspace) code
      | _ => stackInto (true,8*workspace) code
    end
  (* Precision zero denotes a raw machine word, including helper arguments. *)
  fun integer n = SS.INTEGER_ATY{value = IntInf.fromInt n,precision = 0}
  (* Late allocation calls preserve C-clobbered ML registers, including the
   * FP spill temporaries. C callees already preserve x19-x28 and d8-d15.
   * Actual collection uses the separate, collector-visible entryGCInto image. *)
  val savedRegs = List.tabulate(16,X) @ List.tabulate(8,D) @
                  List.tabulate(14,fn i => D(i+16))
  fun internalCallWithArgsInto setup live fsz name args code =
    let
      val regs = List.filter (fn r => List.exists (fn s => r = s) live) savedRegs
      val words = even(length regs)
      val code = stackInto (false,8*words) code
      val code = foldri (fn (i,a,code) => loadInto (SP,8*i,a) code) code regs
      val code = (setup (fsz+words) args
         ++ instruction A.bl (L(NameLab name))
         ++ moveInto (X 0,X 16)) code
      val code = foldri (fn (i,a,code) => storeInto (a,SP,8*i) code) code regs
    in
      stackInto (true,8*words) code
    end
  fun internalCallLiveInto live = internalCallWithArgsInto argumentsInto live
  fun internalCallInto fsz name args = internalCallLiveInto savedRegs fsz name args
  (* Context.rp_entries_left is at byte 24, checked in Runtime/Layout.c.
   * Always retain the pending check for parallel snapshot rendezvous. *)
  fun rpPollInto fsz code =
    if not(sampledProfile()) then code
    else
      let
        val done = localFresh()
        val map = rpCurrentMap()
        val pending = localFresh()
        val sample = localFresh()
      in
        (instruction A.ldr (R(X 16),M(X 28,24))
         ++ instruction A.cbz (R(X 16),L(pending))
         ++ instruction A.sub (R(X 16),R(X 16),I(1))
         ++ instruction A.str (R(X 16),M(X 28,24))
         ++ instruction A.cbz (R(X 16),L(sample))
         ++ one (Label pending)
         ++ addressInto(NameLab "mlkit_rp_pending",X 16)
         ++ instruction A.ldr (R(W 16),M(X 16,0))
         ++ instruction A.cbz (R(W 16),L(done))
         ++ one (Label sample)
         ++ addressInto(map,X 17)
         ++ internalCallInto fsz "mlkit_rp_poll"
              [SS.PHREG_ATY(X 28),SS.REG_F_ATY(fsz-1),SS.PHREG_ATY(X 17)]
         ++ one (Label done)) code
      end
  (* Foreign calls may re-enter ML through an exported hook. The existing IR
   * carries no root map at a C call, so defer collection across that dynamic
   * extent, including callbacks. Pending collection is retained on return. *)
  fun foreignCallInto fsz name args convert code =
    if name = ":" then unsupported "dynamic foreign symbol resolution"
    else scalarCallInto
      {name = name,fixed = map (fn _ => AbiArm64.I64) args,variadic = [],protectGC = gc(),
       loadArgument = fn (i,extra) =>
         readInto (fsz+extra) (List.nth(args,i)) (X 16) ++ convert(i,X 16)} code
  (* These Math.c helpers neither allocate nor call back into ML. Div-by-zero
   * transfers to the exception handler; it does not return through this call.
   * Keep arbitrary foreign calls, including automatic conversions, protected. *)
  fun runtimeCallInto fsz name args code =
    if (name = "__mod_word63" orelse name = "__mod_word31" orelse
        name = "__mod_word64ub" orelse name = "__mod_word32ub") andalso length args = 4 then
      if registersPlaced (List.tabulate(4,X)) args then
        instruction A.bl (L(NameLab name)) code
      else
        scalarCallInto
          {name = name,fixed = map (fn _ => AbiArm64.I64) args,variadic = [],protectGC = false,
           loadArgument = fn (i,extra) => readInto (fsz+extra) (List.nth(args,i)) (X 16)} code
    else foreignCallInto fsz name args (fn _ => fn code => code) code
  fun autoCallInto fsz {name,args:(SS.Aty*LS.foreign_type) list,rhos_for_result,res = (dst,ft)} code =
    let
      fun convert (i,r) code =
        case #2(List.nth(args,i)) of
          LS.Bool => A.lsr (R(r),R(r),I(1)) :: code
        | LS.Int => if tagged() then A.asr (R(r),R(r),I(1)) :: code else code
        | LS.Word => if tagged() then A.lsr (R(r),R(r),I(1)) :: code else code
        | LS.Int31 =>
            let val low = case r of X n => W n | _ => unsupported "auto-call integer register"
            in A.sxtw (R(r),R low) :: A.asr (R(r),R(r),I(1)) :: code
            end
        | LS.Word31 =>
            let val low = case r of X n => W n | _ => unsupported "auto-call word register"
            in A.uxtw (R(r),R low) :: A.lsr (R(r),R(r),I(1)) :: code
            end
        | LS.Int63 => A.asr (R(r),R(r),I(1)) :: code
        | LS.Word63 => A.lsr (R(r),R(r),I(1)) :: code
        | LS.Word32 => if tagged() then A.lsr (R(r),R(r),I(1)) :: code else code
        | LS.Int32 =>
            let val low = case r of X n => W n | _ => unsupported "auto-call Int32 register"
                val code = A.sxtw (R(r),R low) :: code
            in if tagged() then A.lsr (R(r),R(r),I(1)) :: code else code
            end
        | LS.Int64 => if tagged() then loadInto (r,8,r) code else code
        | LS.ForeignPtr => if tagged() then A.sub (R(r),R(r),I(1)) :: code else code
        | LS.CharArray => A.add (R(r),R(r),I(8)) :: code
        | LS.Float16 => if tagged() then A.lsr (R(r),R(r),I(1)) :: code else code
        | LS.Float32 => if tagged() then A.lsr (R(r),R(r),I(1)) :: code else code
        | LS.Float64 => code
        | LS.Unit => unsupported "unit foreign argument"
      val boxed = tagged() andalso ft = LS.Int64
      fun tag code = (instruction A.lsl (R(X 0),R(X 0),I(1))
         ++ instruction A.add (R(X 0),R(X 0),I(1))) code
      val code = writeInto fsz dst (if ft = LS.Float64 then D 0 else X 0) code
      val code = case ft of
          LS.Unit => constantInto (1,X 0) code
        | LS.Bool => (instruction A.cmp (R(X 0),I(0))
           ++ instruction A.cset (R(X 0),C NE)
           ++ tag) code
        | LS.Word32 => (instruction A.uxtw (R(X 0),R(W 0))) (if tagged() then tag code else code)
        | LS.Int32 => (instruction A.uxtw (R(X 0),R(W 0))) (if tagged() then tag code else code)
        | LS.Int => if tagged() then tag code else code
        | LS.Word => if tagged() then tag code else code
        | LS.Int31 => tag code
        | LS.Word31 => tag code
        | LS.Int63 => tag code
        | LS.Word63 => tag code
        | LS.ForeignPtr => if tagged() then A.add (R(X 0),R(X 0),I(1)) :: code else code
        | LS.CharArray => unsupported "foreign char-array result"
        | LS.Float16 =>
            (instruction A.fmov (R(W 0),R(S 0))
             ++ instruction A.uxth (R(W 0),R(W 0))) (if tagged() then tag code else code)
        | LS.Float32 =>
            instruction A.fmov (R(W 0),R(S 0)) (if tagged() then tag code else code)
        | LS.Float64 => code
        | _ => if boxed then (loadInto (SP,0,X 16)
           ++ storeInto (X 0,X 16,8)
           ++ constantInto (IntInf.fromInt(Word.toInt(BackendInfo.tag_word_boxed false)),X 17)
           ++ storeInto (X 17,X 16,0)
           ++ moveInto (X 16,X 0)
           ++ stackInto (false,16)) code
          else code
      val callFrame = fsz + (if boxed then 2 else 0)
      val code = if name = ":" then unsupported "dynamic foreign symbol resolution"
                 else scalarCallInto
                   {name = name,
                    fixed = map (fn (_,t) => if t = LS.Float64 then AbiArm64.F64
                                            else if t = LS.Float32 then AbiArm64.F32
                                            else if t = LS.Float16 then AbiArm64.F16
                                            else AbiArm64.I64) args,
                    variadic = [], protectGC = gc(),
                    loadArgument = fn (i,extra) =>
                      readInto (callFrame+extra) (#1(List.nth(args,i))) (X 16)
                        ++ convert(i,X 16)} code
    in
      if boxed then
        case rhos_for_result of
          [a] => (stackInto (true,16)
             ++ readInto (fsz+2) a (X 16)
             ++ storeInto (X 16,SP,0)) code
        | _ => unsupported "boxed foreign result without storage"
      else code
    end
  val cSaved = List.tabulate(12,fn i => X(i+19)) @ List.tabulate(8,fn i => D(i+8))
  fun saveRegisters code =
    foldri (fn (i,r,code) => storeInto (r,SP,8*i) code) code cSaved
  fun restoreRegisters code =
    foldri (fn (i,r,code) => loadInto (SP,8*i,r) code) code cSaved
  fun saveCInto () code =
    (stackInto(true,160)
      ++ saveRegisters
      ++ addOffsetInto(SP,80,X 29)) code
  fun restoreCInto () code =
    (restoreRegisters
      ++ stackInto(false,160)) code
  fun deferGCInto () code =
    if not(gc()) then
      code
    else
      (stackInto(true,16)
        ++ addressInto(NameLab "disable_gc",X 16)
        ++ loadInto(X 16,0,X 17)
        ++ storeInto(X 17,SP,0)
        ++ constantInto(1,X 17)
        ++ storeInto(X 17,X 16,0)) code
  fun resumeGCInto () code =
    if not(gc()) then
      code
    else
      (loadInto(SP,0,X 17)
        ++ addressInto(NameLab "disable_gc",X 16)
        ++ storeInto(X 17,X 16,0)
        ++ stackInto(false,16)) code
  fun registerUnitInto l code =
    (addressInto(unitSymbol l "roots",X 0)
      ++ addressInto(unitSymbol l "begin",X 1)
      ++ addressInto(unitSymbol l "end",X 2)
      ++ addOffsetInto(X 0,8,X 3)
      ++ loadInto(X 0,0,X 4)
      ++ instruction A.bl (L(NameLab "mlkit_arm64_register_static_image"))) code
  fun static words =
    let
      val l = DatLab(AddressLabels.new_named "arm64_data")
    in
      addStatic (Directive(Data) :: Directive(Align 3) :: Label l :: words); l
    end
  fun realData value =
    let
      val code = [Directive(Double (String.translate(fn #"~" => "-" | c => String.str c) value))]
      val code = if tagged() then
                   Directive(Quad ["0x" ^ Word.toString(BackendInfo.tag_real true)]) :: code
                 else code
    in
      static code
    end
  fun stringData textValue = static
    [Directive(Quad [("0x" ^ Word.toString(BackendInfo.tag_string(true,size textValue)))]),
     Directive(Bytes (map (Int.toString o Char.ord) (String.explode textValue) @ ["0"]))]
  fun allocationMetadata unitName display id extra =
    static [Directive(Quad ([pr_lab unitName,pr_lab(stringData display),
                            pr_lab(!rpSource),Int.toString id] @ extra))]
  fun allocationSite (point,kind) =
    case if point > 0 then List.find (fn (id,_) => id = point) (!allocationSites) else NONE of
        SOME (_,label) => label
      | NONE =>
        let val id = if point > 0 then point else IRLocations.freshSite ()
            val (owner,kind) = if point > 0 then IRLocations.siteOrigin(point,!allocationFunction,kind)
                               else (!allocationFunction,2)
            val label = allocationMetadata (!rpUnit) owner id
              [Int.toString kind,pr_lab(!allocationIR)]
        in if point > 0 then allocationSites := (point,label) :: !allocationSites else ();
           label
        end
  fun allocationBinding place =
    allocationMetadata (!rpUnit) (Effect.pp_eff place) (Effect.key_of_eps_or_rho place) []
  fun bindAllocationInto fsz aty metadata code =
    (addressInto(metadata,X 17)
     ++ internalCallInto fsz "mlkit_rp_bind_region" [aty,SS.PHREG_ATY(X 17)]) code
  (* ClosExp appends the program point through the REG_POLY convention.
   * Resolve it to a unit-qualified, packed-descriptor token at the ABI boundary. *)
  fun foreignSiteCallInto fsz name args code =
    if not (List.exists (fn SS.SITE_TOKEN_ATY _ => true | _ => false) args) then
      runtimeCallInto fsz name args code
    else scalarCallInto
      {name = name,fixed = map (fn _ => AbiArm64.I64) args,variadic = [],protectGC = gc(),
       loadArgument = fn (i,extra) =>
         case List.nth(args,i) of
             SS.SITE_TOKEN_ATY point => addressInto(allocationSite(point,1),X 16)
               ++ instruction A.lsr (R(X 16),R(X 16),I(3))
           | aty => readInto (fsz+extra) aty (X 16)} code

  (* Mode 0 allocates at top; 1 honors the dynamic at-bottom bit; 2 resets.
   * The low infinite-region bit distinguishes descriptors from finite storage. *)
  fun regionArg sma =
    case sma of LS.ATTOP_LI(a,_) => (a,0) | LS.ATTOP_LF(a,_) => (a,0)
      | LS.ATTOP_FI(a,_) => (a,0) | LS.ATTOP_FF(a,_) => (a,0)
      | LS.ATBOT_LI(a,_) => (a,2) | LS.ATBOT_LF(a,_) => (a,0)
      | LS.SAT_FI(a,_) => (a,1) | LS.SAT_FF(a,_) => (a,1)
      | LS.IGNORE => unsupported "ignored allocation"
  fun programPoint sma = case sma of
      LS.ATTOP_LI(_,p) => p | LS.ATTOP_LF(_,p) => p | LS.ATTOP_FI(_,p) => p | LS.ATTOP_FF(_,p) => p
    | LS.ATBOT_LI(_,p) => p | LS.ATBOT_LF(_,p) => p | LS.SAT_FI(_,p) => p | LS.SAT_FF(_,p) => p
    | LS.IGNORE => 0
  (* 0: known finite; 1: known infinite; 2: inspect the runtime status bit. *)
  fun regionKind sma =
    case sma of
      LS.ATTOP_LF _ => 0 | LS.ATBOT_LF _ => 0
    | LS.ATTOP_FF _ => 2 | LS.SAT_FF _ => 2
    | _ => 1
  fun countInto reg n code =
    if n >= 0 andalso n < 65536 then A.mov (R(reg),imm n) :: code
    else constantInto (IntInf.fromInt n,reg) code
  fun adjustInto opn reg bytes code =
    if bytes = 0 then code
    else
      let
        val n = Int.min(bytes,4095)
      in
        (instruction opn (R(reg),R(reg),imm n)
           ++ adjustInto opn reg (bytes-n)) code
      end
  val unitMaySpawn = ref false
  fun may_spawn () = !unitMaySpawn
  val allocStub = NameLab "mlkit_arm64_allocate_preserving"
  val untaggedAllocStub = NameLab "mlkit_arm64_allocate_untagged_preserving"
  val resetStub = NameLab "mlkit_arm64_reset_preserving"
  (* Private helper ABI: x16 is the region/result, x17 the word count.
   * x16/x17/x30 are scratch; all allocatable ML registers survive a slow call.
   * Profiling passes a statically packed object descriptor in an aligned stack slot. *)
  (* Mach-O symbol stubs may overwrite x16/x17. These private helpers take
   * arguments in those registers, so resolve the GOT entry into the saved LR
   * scratch register and call it without entering a linker-generated stub. *)
  fun privateCallInto target =
    addressInto (target,X 30) ++ instruction A.blr (R(X 30))
  fun allocSlowInto words untag site code =
    let
      val target = if untag then untaggedAllocStub else allocStub
      val code = if profiling() then stackInto (false,16) code else code
      val code = (countInto (X 17) words
         ++ privateCallInto target) code
    in
      if profiling() then (stackInto (true,16)
         ++ addressInto(site,X 17)
         ++ instruction A.lsl (R(X 17),R(X 17),I(13))
         ++ adjustInto A.add (X 17) (Int.min(words,65535))
         ++ storeInto (X 17,SP,0)) code
      else code
    end
  fun resetLoadedInto mode code =
    if mode = 0 then code
    else
      let
        val done = localFresh()
        val slow = localFresh()
        val generations = if gengc() then [0,16] else [0]
        val header = if gengc() then 24 else 16
        val lobjs = if gengc() then 40 else 24
        fun firstPage off code =
          (instruction A.and_ (R(X 17),R(X 16),I(~4))
             ++ loadInto (X 17,off+8,X 30)
             ++ instruction A.and_ (R(X 30),R(X 30),I(~32))) code
        fun check (off,code) = (firstPage off
           ++ loadInto (X 30,0,X 17)
           ++ instruction A.cbnz (R(X 17),L(slow))) code
        fun reset (off,code) =
          (firstPage off
           ++ instruction A.add (R(X 30),R(X 30),imm header)
           ++ storeInto (X 30,X 17,off)
           ++ (if gengc() then storeInto (X 30,X 30,~8) else fn code => code)) code
        val code = Label done :: code
        val code = if profiling() orelse parallel() then privateCallInto resetStub code
          else
            let
              val () = addStatic
                (Directive(Text) :: Directive(Align 2) :: Label slow ::
                 privateCallInto (NameLab "mlkit_arm64_reset_slow") [A.b (L(done))])
              val code = foldr reset code generations
              val code = foldr check code generations
            in
              (instruction A.and_ (R(X 17),R(X 16),I(~4))
                 ++ loadInto (X 17,lobjs,X 30)
                 ++ instruction A.cbnz (R(X 30),L(slow))) code
            end
      in
        if mode = 1 then A.tbz (R(X 16),I(1),L(done)) :: code else code
      end
  fun resetRegionInto fsz force sma code =
    let
      val (a,mode) = regionArg sma
      val mode = if force then 2 else mode
      val kind = regionKind sma
    in
      if kind = 0 orelse mode = 0 then code
      else
        let
          val done = localFresh()
          val code = (resetLoadedInto mode
             ++ one (Label done)) code
          val code = if kind = 2 then A.tbz (R(X 16),I(0),L(done)) :: code else code
        in
          readInto fsz a (X 16) code
        end
    end
  fun allocateInRegionInto fsz sma words untag code =
    let
      val (a,mode) = regionArg sma
      val kind = regionKind sma
      val pp = programPoint sma
      val site = if profiling() then allocationSite(pp,0) else NameLab "unused_site"
      val done = localFresh()
      val finite = localFresh()
      fun finiteCode code = instruction A.and_ (R(X 16),R(X 16),I(~4)) code
      fun ordinaryInfiniteCode code =
        if not(Flags.is_on "inline_allocation") orelse
           (parallel() andalso not(unprotected()) andalso profiling()) orelse
           words + (if profiling() then 1 else 0) > BackendInfo.size_region_page() div 8 - (if gengc() then 3 else 2) then
          allocSlowInto words untag site code
        else
          let
            val slow = localFresh()
            val joined = localFresh()
            val protected = localFresh()
            val protectedMode = parallel() andalso not(unprotected()) andalso not(profiling())
            val protectedTarget = NameLab(if untag then "mlkit_arm64_allocate_untagged_preserving_protected"
                                         else "mlkit_arm64_allocate_preserving_protected")
            val bytes = 8*(words + (if profiling() then 1 else 0))
            val () = addStatic
              (Directive(Text) :: Directive(Align 2) :: Label slow ::
               A.orr (R(X 16),R(X 16),I(1)) ::
               allocSlowInto words untag site [A.b (L(joined))])
            val () = if protectedMode then addStatic
              ((one (Directive(Text)) ++ one (Directive(Align 2)) ++ one (Label protected)
                ++ countInto (X 17) words
                ++ privateCallInto protectedTarget) [A.b(L(joined))]) else ()
            val code = Label joined :: code
            val code = if gc() then (addressInto (NameLab "alloc_period",X 17)
               ++ loadInto (X 17,0,X 30)
               ++ adjustInto A.add (X 30) bytes
               ++ storeInto (X 30,X 17,0)) code else code
          in
            (instruction A.and_ (R(X 16),R(X 16),I(~4))
             ++ (if parallel() andalso not(unprotected()) then
                   loadInto(X 16,8*BackendInfo.region_mutex_offset_words(),X 17)
                   ++ instruction A.cbnz (R(X 17),L(protected))
                 else fn c => c)
             ++ (if protectedMode then
                   loadInto(X 16,0,X 17)
                   ++ instruction A.sub (R(X 30),R(X 17),I(1))
                   ++ instruction A.and_ (R(X 30),R(X 30),imm(BackendInfo.size_region_page()-1))
                   ++ adjustInto A.add (X 30) bytes
                   (* The offset plus this bounded request is below 16384;
                    * bit 13 alone detects crossing the 8192-byte page end. *)
                   ++ instruction A.tbnz (R(X 30),I(13),L(slow))
                   ++ (if bytes <= 4095 then instruction A.add (R(X 30),R(X 17),imm bytes)
                       else moveInto(X 17,X 30) ++ adjustInto A.add (X 30) bytes)
                   ++ storeInto (X 30,X 16,0)
                   ++ moveInto (X 17,X 16)
                 else
                   loadInto (X 16,0,X 17)
                   ++ instruction A.sub (R(X 17),R(X 17),I(1))
                   ++ instruction A.orr (R(X 30),R(X 17),imm(BackendInfo.size_region_page()-1))
                   ++ adjustInto A.add (X 17) bytes
                   ++ instruction A.cmp (R(X 17),R(X 30))
                   ++ instruction A.b_hi (L(slow))
                   ++ instruction A.add (R(X 17),R(X 17),I(1))
                   ++ storeInto (X 17,X 16,0)
                   ++ moveInto (X 17,X 16)
                   ++ adjustInto A.sub (X 16) bytes)
             ++ (if profiling() then
                   addressInto(site,X 17)
                   ++ instruction A.lsl (R(X 17),R(X 17),I(13))
                   ++ adjustInto A.add (X 17) words
                   ++ storeInto(X 17,X 16,0)
                   ++ adjustInto A.add (X 16) 8
                 else fn c => c)
             ++ (if untag then adjustInto A.sub (X 16) 8 else fn c => c)) code
          end
      fun infiniteCode code = ordinaryInfiniteCode code
      val code = if kind = 0 then finiteCode code
        else if kind = 1 then (resetLoadedInto mode
           ++ infiniteCode) code
        else (instruction A.tbz (R(X 16),I(0),L(finite))
           ++ resetLoadedInto mode
           ++ infiniteCode
           ++ instruction A.b (L(done))
           ++ one (Label finite)
           ++ finiteCode
           ++ one (Label done)) code
    in
      readInto fsz a (X 16) code
    end
  fun allocateInto fsz sma words code = allocateInRegionInto fsz sma words false code
  (* A non-conflicting allocated destination survives field materialisation.
   * Keep the stack fallback for spilled destinations and source aliases. *)
  datatype record_field = Constant of IntInf.int | Address of A.lab
  fun header tag fields =
    if tagged() then Constant(IntInf.fromInt(Word.toInt tag)) :: fields else fields
  fun fieldInto (Constant n) code = constantInto (n,X 16) code
    | fieldInto (Address l) code = addressInto (l,X 16) code
  fun recordWithUntagInto untag fsz pat alloc prefix elems code =
    let
      val (region,_) = regionArg alloc
      val untag = untag andalso tagged() andalso not(tagPairs())
      (* Only infinite regions omit the header. Keep the original field
       * offsets because allocation adjusts the base for untagged objects. *)
      val dynamic = untag andalso regionKind alloc = 2
      fun headerInto frame emit code =
        if untag andalso regionKind alloc = 1 then code
        else if dynamic then
          let val skip = localFresh()
          in (readInto frame region (X 17)
              ++ instruction A.tbnz (R(X 17),I(0),L(skip))
              ++ emit ++ one (Label skip)) code
          end
        else emit code
      fun mentions dst (SS.PHREG_ATY src) = src = dst
        | mentions _ _ = false
      val resident = case pat of
          SS.PHREG_ATY (dst as X n) =>
            if List.exists (fn r => r = n) AbiArm64.allocatableGPRs andalso
               not(List.exists (mentions dst) elems) andalso
               not(dynamic andalso mentions dst region) then SOME dst else NONE
        | _ => NONE
      val words = if untag then length elems else length prefix+length elems
    in
      case resident of
        SOME dst =>
          let
            val code = foldri (fn (i,a,code) =>
              case a of
                SS.PHREG_ATY src => storeInto (src,dst,8*(i+length prefix)) code
              | _ => (readInto fsz a (X 16)
                   ++ storeInto (X 16,dst,8*(i+length prefix))) code) code elems
            fun emit code = foldri (fn (i,fragment,code) =>
              (fieldInto fragment ++ storeInto (X 16,dst,8*i)) code)
              code prefix
            val code = headerInto fsz emit code
          in
            (allocateInRegionInto fsz alloc words untag
             ++ moveInto (X 16,dst)) code
          end
      | NONE =>
          let
            val code = (loadInto (SP,0,X 16)
               ++ stackInto (false,16)
               ++ writeInto fsz pat (X 16)) code
            val code = foldri (fn (i,a,code) =>
              (readInto (fsz+2) a (X 16)
                 ++ loadInto (SP,0,X 17)
                 ++ storeInto (X 16,X 17,8*(i+length prefix))) code) code elems
            fun emit code = foldri (fn (i,fragment,code) =>
              (fieldInto fragment
                 ++ loadInto (SP,0,X 17)
                 ++ storeInto (X 16,X 17,8*i)) code)
              code prefix
            val code = headerInto (fsz+2) emit code
          in
            (allocateInRegionInto fsz alloc words untag
             ++ stackInto (true,16)
             ++ storeInto (X 16,SP,0)) code
          end
    end
  val recordInto = recordWithUntagInto false
  fun regionAllocator place =
    let
      val kind =
        if gc() andalso not(tagPairs()) then
          case Effect.get_place_ty place of
            SOME Effect.PAIR_RT => "Pair" | SOME Effect.REF_RT => "Ref"
          | SOME Effect.TRIPLE_RT => "Triple" | SOME Effect.ARRAY_RT => "Array"
          | _ => ""
        else ""
    in
      if profiling() then "alloc" ^ kind ^ "RegionInfiniteProfiling"
       else "allocate" ^ kind ^ "Region"
    end
  fun regionPolicy global place =
    if profiling() then Effect.key_of_eps_or_rho place
    else if parallel() andalso (global orelse alloc_protect_always() orelse Effect.get_protect place = SOME true) then 1
    else 0
  datatype numeric_operation = NumAbs | NumAndb | NumEqual | NumGreater | NumGreatereq | NumLess | NumLesseq | NumMinus | NumMul | NumNeg | NumOrb | NumPlus | NumXorb
  (* Arithmetic overflow transfers to the existing exception unwinder
   * without changing the active frame. A local stub keeps the successful
   * path straight-line and can be shared by all checks in the unit. *)
  val unitOverflowStub : A.lab option ref = ref NONE

  fun failUnless cc code =
    let
      val target =
        case !unitOverflowStub of
            SOME target => target
          | NONE =>
              let val target = LocalLab(AddressLabels.new_named "arm64_overflow")
              in unitOverflowStub := SOME target; target
              end
      val failure =
        case cc of
            VC => VS | EQ => NE | LS => HI | LO => HS | GE => LT
          | _ => unsupported "overflow condition"
    in instruction (branch failure) (L(target)) code
    end

  fun overflowStubInto target code =
    (one (Directive Text)
     ++ one (Directive(Align 2))
     ++ one (Label target)
     ++ addressInto(NameLab "exn_OVERFLOW",X 1)
     ++ moveInto(X 28,X 0)
     ++ instruction A.b (L(NameLab "raise_exn"))) code

  datatype byteIndexMode = TaggedOperands | RawByte | RawIndex

  fun primitiveInto fsz mode {name,args,res} code =
    let
      open PrimName
      fun operation immediateOK opn tmp1 tmp2 code =
        (case (args,res) of
          ([a,rhs],[d]) =>
            let val constant = machineConstant rhs
                val (a,loadA) = operandInto fsz a tmp1
                val (rhs,loadB) = operandInto fsz rhs tmp2
                val (d,storeD) = destinationInto fsz d tmp1
                val operation = case constant of
                    SOME n =>
                      if immediateOK andalso smallImmediate n then
                        instruction opn (R(d),R(a),immediate n)
                      else loadB ++ instruction opn (R(d),R(a),R(rhs))
                  | NONE => loadB ++ instruction opn (R(d),R(a),R(rhs))
            in (loadA ++ operation ++ storeD) code
            end
          | _ => unsupported "binary primitive arity")
      fun binary immediateOK opn = operation immediateOK opn (X 16) (X 17)
      fun fpBinary opn = operation false opn (D 30) (D 31)
      fun comparison immediateOK opn tmp1 tmp2 cc code =
        (case (args,res) of
          ([a,rhs],[d]) =>
            let val constant = machineConstant rhs
                val (a,loadA) = operandInto fsz a tmp1
                val (rhs,loadB) = operandInto fsz rhs tmp2
                val finish = case d of
                    SS.FLOW_VAR_ATY(_,t,f) =>
                      instruction (branch cc) (L(LocalLab t)) ++
                      instruction A.b (L(LocalLab f))
                  | _ =>
                      let val (d,storeD) = destinationInto fsz d (X 16)
                      in instruction A.cset (R(d),C(cc)) ++
                         instruction A.lsl (R(d),R(d),I(1)) ++
                         instruction A.add (R(d),R(d),I(1)) ++ storeD
                      end
                val compare =
                  case constant of
                    SOME n =>
                      if immediateOK andalso smallImmediate n then instruction A.cmp (R(a),immediate n)
                      else loadB ++ instruction opn (R(a),R(rhs))
                  | _ => loadB ++ instruction opn (R(a),R(rhs))
            in (loadA ++ compare ++ finish) code
            end
          | _ => unsupported "comparison arity")
      fun compare cc = comparison true A.cmp (X 16) (X 17) cc
      (* MI/LS/GT/GE all reject unordered FP comparisons. *)
      fun fpCompare cc = comparison false A.fcmp (D 30) (D 31) cc
      fun fpUnary opn code =
        (case (args,res) of
          ([a],[d]) =>
            let val (a,loadA) = operandInto fsz a (D 30)
                val (d,storeD) = destinationInto fsz d (D 30)
            in (loadA ++ instruction opn (R(d),R(a)) ++ storeD) code
            end
          | _ => unsupported "floating unary arity")
      (* Scalars carry zero-extended IEEE bits in a GPR, with the ordinary
       * low tag when enabled. Only the arithmetic instruction uses an S reg. *)
      fun readReal32 a fp =
          readInto fsz a (X 16) ++
          (if tagged() then instruction A.lsr (R(X 16),R(X 16),I(1)) else fn c => c) ++
          instruction A.fmov (R(fp),R(W 16))
      fun writeReal32 d =
          instruction A.fmov (R(W 16),R(S 30)) ++
          (if tagged() then
             instruction A.lsl (R(X 16),R(X 16),I(1)) ++
             instruction A.add (R(X 16),R(X 16),I(1))
           else fn c => c) ++
          writeInto fsz d (X 16)
      fun signReal16 negate code =
          let val bit = if tagged() then 16 else 15
              val sign = IntInf.<< (1,Word.fromInt bit)
              val mask = if negate then sign else sign-1
          in case (args,res) of
                 ([a],[d]) =>
                 (readInto fsz a (X 16) ++ constantInto(mask,X 17) ++
                  instruction (if negate then A.eor else A.and_) (R(X 16),R(X 16),R(X 17)) ++
                  writeInto fsz d (X 16)) code
               | _ => unsupported "real16 sign arity"
          end
      fun binaryReal32 opn code =
          (case (args,res) of
               ([a,rhs],[d]) =>
               (readReal32 a (S 30) ++ readReal32 rhs (S 31) ++
                instruction opn (R(S 30),R(S 30),R(S 31)) ++ writeReal32 d) code
             | _ => unsupported "real32 binary arity")
      fun unaryReal32 opn code =
          (case (args,res) of
               ([a],[d]) =>
               (readReal32 a (S 30) ++ instruction opn (R(S 30),R(S 30)) ++
                writeReal32 d) code
             | _ => unsupported "real32 unary arity")
      fun compareReal32 cc code =
          (case (args,res) of
               ([a,rhs],[d]) =>
               (readReal32 a (S 30) ++ readReal32 rhs (S 31) ++
                instruction A.fcmp (R(S 30),R(S 31)) ++
                instruction A.cset (R(X 16),C(cc)) ++
                instruction A.lsl (R(X 16),R(X 16),I(1)) ++
                instruction A.add (R(X 16),R(X 16),I(1)) ++
                writeInto fsz d (X 16)) code
             | _ => unsupported "real32 comparison arity")
      fun checked opn code =
        (case (args,res) of
          ([a,rhs],[d]) =>
            let val constant = machineConstant rhs
                val (a,loadA) = operandInto fsz a (X 16)
                val (rhs,loadB) = operandInto fsz rhs (X 17)
                val (d,storeD) = destinationInto fsz d (X 16)
                val arithmetic = case constant of
                    SOME n =>
                      if smallImmediate n then
                        instruction opn (R(d),R(a),immediate n)
                      else loadB ++ instruction opn (R(d),R(a),R(rhs))
                  | NONE => loadB ++ instruction opn (R(d),R(a),R(rhs))
            in
              (loadA ++ arithmetic
               ++ failUnless VC
               ++ storeD) code
            end
          | _ => unsupported "checked integer arity")
      fun taggedBinary opn adjustment code =
        (case (args,res) of
          ([a,rhs],[d]) =>
            let val constant = machineConstant rhs
                val (a,loadA) = operandInto fsz a (X 16)
                val (rhs,loadB) = operandInto fsz rhs (X 17)
                val (d,storeD) = destinationInto fsz d (X 16)
                val code = storeD code
                val code = if adjustment then failUnless VC code else code
                val arithmetic =
                  case constant of
                    SOME n =>
                      if smallImmediate(n-1) then
                        instruction opn (R(d),R(a),immediate(n-1))
                      else loadB ++ instruction A.sub (R(X 17),R(rhs),I(1)) ++
                           instruction opn (R(d),R(a),R(X 17))
                  | NONE => loadB ++ instruction A.sub (R(X 17),R(rhs),I(1)) ++
                            instruction opn (R(d),R(a),R(X 17))
            in (loadA ++ arithmetic) code
            end
          | _ => unsupported "tagged arithmetic arity")
      fun boxed opn code =
        (case (args,res) of
          ([buffer,a,rhs],[d]) =>
            let
              val code =
                (storeInto(D 30,X 16,payload())
                 ++ writeInto fsz d (X 16)) code
              val code = if tagged() then
                  (constantInto(IntInf.fromInt(Word.toInt(BackendInfo.tag_real false)),X 17)
                    ++ storeInto(X 17,X 16,0)) code
                else
                  code
            in
              (readInto fsz a (X 16)
               ++ loadInto(X 16,payload(),D 30)
               ++ readInto fsz rhs (X 16)
               ++ loadInto(X 16,payload(),D 31)
               ++ instruction opn (R(D 30),R(D 30),R(D 31))
               ++ readInto fsz buffer (X 16)) code
            end
          | _ => unsupported "boxed floating arity")
      fun tagResult () code =
        if tagged() then
          (instruction A.lsl (R(X 16),R(X 16),I(1))
             ++ instruction A.add (R(X 16),R(X 16),I(1))) code
        else
          code
      fun size shift code =
        (case (args,res) of
          ([a],[d]) =>
            let val (base,load) = operandInto fsz a (X 16)
                val (dst,store) = destinationInto fsz d (X 16)
            in
              (load ++ loadInto(base,0,dst)
               ++ instruction A.lsr (R(dst),R(dst),imm shift)
               ++ (if tagged() then
                     instruction A.lsl (R(dst),R(dst),I 1) ++
                     instruction A.add (R(dst),R(dst),I 1)
                   else fn c => c)
               ++ store) code
            end
          | _ => unsupported "table size arity")
      fun index t i scale code =
        let val (base,loadBase) = operandInto fsz t (X 16)
            val (offset,loadOffset) = operandInto fsz i (X 17)
            val decode = tagged() andalso mode <> RawIndex
            val offsetReg = if decode then X 17 else offset
        in
          (loadBase ++ loadOffset
           ++ (if decode then instruction A.asr (R(X 17),R(offset),I 1)
               else fn c => c)
           ++ instruction A.add (R(X 17),R(base),Shifted(offsetReg,LSL,scale))) code
        end
      fun indexedByteOrWord byte code =
        case (args,res) of
            ([t,i],[d]) =>
              let
                val (base,loadBase) = operandInto fsz t (X 16)
                val (offset,loadOffset) = operandInto fsz i (X 17)
                val (dst,store) = destinationInto fsz d (X 16)
                val untag = byte andalso tagged()
                val offsetReg = if untag then X 17 else offset
                val access =
                  if byte then
                    case dst of
                        X n => A.ldrb (R(W n),Indexed(X 16,offsetReg,LSL,0))
                      | _ => unsupported "raw byte destination"
                  else A.ldr (R(dst),Indexed(X 16,offsetReg,LSL,3))
              in
                (loadBase ++ loadOffset
                 ++ (if untag then instruction A.asr (R(X 17),R(offset),I(1))
                     else fn c => c)
                 ++ instruction A.add (R(X 16),R(base),I(8))
                 ++ one access ++ store) code
              end
          | _ => unsupported "raw index arity"
      fun subscript scale opn scalar code =
        (case (args,res) of
          ([t,i],[d]) =>
            let val (dst,store) = destinationInto fsz d (X 16)
                val accessReg = case dst of
                    X n => if scale < 2 then W n else dst
                  | _ => unsupported "table subscript destination"
            in
              (index t i scale
               ++ instruction opn (R(accessReg),M(X 17,8))
               ++ (if scalar andalso tagged() then
                     instruction A.lsl (R(dst),R(dst),I 1)
                     ++ instruction A.add (R(dst),R(dst),I 1)
                   else fn c => c)
               ++ store) code
            end
          | _ => unsupported "table subscript arity")
      fun update scale opn scalar code =
        (case (args,res) of
          ([t,i,SS.PHREG_ATY (value as X n)],[d]) =>
            if n = 16 orelse n = 17 then stagedUpdate scale opn scalar code
            else
              let val decode = scalar andalso tagged()
                  val src = if decode then X 16 else value
                  val accessReg = case src of
                      X r => if scale < 2 then W r else src
                    | _ => unsupported "table update source"
                  val (dst,store) = destinationInto fsz d (X 16)
              in
                (index t i scale
                 ++ (if decode then instruction A.lsr (R(X 16),R(value),I 1)
                     else fn c => c)
                 ++ instruction opn (R(accessReg),M(X 17,8))
                 ++ constantInto(1,dst) ++ store) code
              end
          | _ => stagedUpdate scale opn scalar code)
      (* A spill load can consume the address scratch register. Keep the
       * staging path for these operands and for reserved-register inputs. *)
      and stagedUpdate scale opn scalar code =
        (case (args,res) of
          ([t,i,v],[d]) =>
            let
              val code =
                (instruction opn (if scale < 2 then R(W 16) else R(X 16),M(X 17,8))
                 ++ constantInto(1,X 16)
                 ++ writeInto fsz d (X 16)) code
              val code = if scalar andalso tagged() then
                  A.lsr (R(X 16),R(X 16),I(1)) :: code
                else
                  code
            in
              (index t i scale
               ++ (if preservesAddress fsz v then readInto fsz v (X 16)
                   else stackInto(true,16)
                     ++ storeInto(X 17,SP,0)
                     ++ readInto (fsz+2) v (X 16)
                     ++ loadInto(SP,0,X 17)
                     ++ stackInto(false,16))) code
            end
          | _ => unsupported "table update arity")
      (* Numerical representation tuples are (value bits, signed, boxed, tagged).
       * Decode numerical representations before operating, then normalize
       * and encode the result. LR is available as scratch after the prologue. *)
      fun normalize (bits,sgn,_,_) reg code =
        if bits = 64 then
          code
        else
          (if sgn then A.sbfx else A.ubfx) (R(reg),R(reg),I(0),imm (bits)) :: code
      fun getnumAt level (rep as (bits,sgn,box,tag)) a reg code =
        if rep = (63,false,false,true) then
          (* A logical shift already produces a normalized 63-bit word. *)
          (case a of
             SS.WORD_ATY {value,precision = 63} =>
               constantInto (IntInf.mod(value,9223372036854775808),reg) code
           | _ => readInto level a reg (A.lsr (R(reg),R(reg),I(1)) :: code))
        else
        let
          val code = normalize rep reg code
          val code = if tag then
              A.lsr (R(reg),R(reg),I(1)) :: code
            else
              code
          val code = if box then
              loadInto(reg,8,reg) code
            else
              code
        in
          readInto level a reg code
        end
      fun getnum rep a reg code =
        getnumAt fsz rep a reg code
      fun range (bits,sgn,_,_) code =
        if not sgn then
          code
        else
          if bits = 64 then
            code
          else
            (instruction A.sbfx (R(X 30),R(X 16),I(0),imm (bits))
              ++ instruction A.cmp (R(X 30),R(X 16))
              ++ failUnless EQ) code
      fun putnum (rep as (bits,_,box,tag)) buffer d code =
        let
          val code = if box then
              (case buffer of
                SOME rhs =>
                  (stackInto(true,16)
                    ++ storeInto(X 16,SP,0)
                    ++ readInto (fsz+2) rhs (X 17)
                    ++ loadInto(SP,0,X 16)
                    ++ stackInto(false,16)
                    ++ storeInto(X 16,X 17,8)
                    ++ constantInto(IntInf.fromInt(Word.toInt(BackendInfo.tag_word_boxed false)),X 16)
                    ++ storeInto(X 16,X 17,0)
                    ++ writeInto fsz d (X 17)) code
                | NONE => unsupported "boxed result without buffer")
            else
              writeInto fsz d (X 16) code
          val code = if tag then
              (instruction A.lsl (R(X 16),R(X 16),I(1))
                 ++ instruction A.add (R(X 16),R(X 16),I(1))) code
            else
              code
        in
          (* Tagging discards bit 63, so another unsigned mask is redundant. *)
          if rep = (63,false,false,true) then code
          else normalize (if bits = 32 then (32,false,false,false) else rep) (X 16) code
        end
      (* Decoding may destroy its destination, so only already unboxed,
       * full-width operands can stay in their allocated registers. *)
      fun numberOperand (rep as (bits,_,box,tag)) a tmp =
        if bits = 64 andalso not box andalso not tag then operandInto fsz a tmp
        else (tmp,getnum rep a tmp)
      fun ordinaryNumber a =
        case a of
            SS.PHREG_ATY (X n) => n <> 16 andalso n <> 17 andalso n <> 30
          | SS.STACK_ATY _ => true
          | SS.INTEGER_ATY _ => true
          | SS.WORD_ATY _ => true
          | _ => false
      fun finishNumber (rep as (bits,_,_,tag)) dst =
        (if rep = (63,false,false,true) then fn c => c
         else normalize (if bits = 32 then (32,false,false,false) else rep) dst)
        ++ (if tag then instruction A.lsl (R(dst),R(dst),I 1)
                        ++ instruction A.add (R(dst),R(dst),I 1)
            else fn c => c)
      fun numberRange (bits,sgn,_,_) dst =
        if not sgn orelse bits = 64 then fn c => c
        else instruction A.sbfx (R(X 30),R(dst),I 0,imm bits)
             ++ instruction A.cmp (R(X 30),R(dst)) ++ failUnless EQ
      fun directNumeric opn (rep as (_,sgn,_,_)) operands d code =
        let val (dst,store) = destinationInto fsz d (X 16)
            val finish = numberRange rep dst ++ finishNumber rep dst ++ store
        in
          case operands of
              [a] =>
                let val (src,load) = numberOperand rep a (X 16)
                    val done = localFresh()
                    val operation =
                      if opn = NumNeg then
                        instruction A.negs (R(dst),R(src)) ++ failUnless VC
                      else
                        instruction A.cmp (R(src),I 0)
                        ++ moveInto(src,dst)
                        ++ instruction A.b_ge (L(done))
                        ++ instruction A.negs (R(dst),R(dst)) ++ failUnless VC
                        ++ one (Label done)
                in (load ++ operation ++ finish) code
                end
            | [a,rhs] =>
                let val (left,loadLeft) = numberOperand rep a (X 16)
                    val (right,loadRight) = numberOperand rep rhs (X 17)
                in
                  (loadLeft ++ loadRight
                   (* Both operands must survive until the high product has
                    * been computed, even when dst aliases either operand. *)
                   ++ (if sgn then instruction A.smulh (R(X 30),R(left),R(right))
                       else fn c => c)
                   ++ instruction A.mul (R(dst),R(left),R(right))
                   ++ (if sgn then instruction A.cmp (R(X 30),Shifted(dst,ASR,63))
                                   ++ failUnless EQ
                       else fn c => c)
                   ++ finish) code
                end
            | _ => unsupported "direct numeric operands"
        end
      fun numeric opn (rep as (bits,sgn,box,tag)) code =
        let
          val comparison = List.exists(fn x => x = opn) [NumEqual,NumLess,NumLesseq,NumGreater,NumGreatereq]
          val (buffer,operands) = if box andalso not comparison then
                            case args of rhs::xs => (SOME rhs,xs) | _ => unsupported "numeric buffer"
                          else (NONE,args)
          val d = case res of [d] => d | _ => unsupported "numeric result"
          fun cc () = case opn of NumEqual => EQ | NumLess => if sgn then LT else LO
                          | NumLesseq => if sgn then LE else LS | NumGreater => if sgn then GT else HI
                          | _ => if sgn then GE else HS
          fun compareResult () code =
            (case d of
              SS.FLOW_VAR_ATY(_,t,f) =>
                (instruction (branch(cc())) (L(LocalLab t))
                   ++ instruction A.b (L(LocalLab f))) code
              | _ =>
                (instruction A.cset (R(X 16),C(cc()))
                  ++ instruction A.lsl (R(X 16),R(X 16),I(1))
                  ++ instruction A.add (R(X 16),R(X 16),I(1))
                  ++ writeInto fsz d (X 16)) code)
          fun arithmetic inst code =
            let
              val code = if sgn then
                  (failUnless VC
                    ++ range rep) code
                else
                  code
            in
              inst (R(X 16),R(X 16),R(X 17)) :: code
            end
        in
          if not box andalso List.all ordinaryNumber operands andalso
             List.exists (fn x => x = opn) [NumMul,NumNeg,NumAbs] then
            directNumeric opn rep operands d code
          else (case operands of
            [a] =>
              let
                val code =
                  let
                    val code = (range rep
                       ++ putnum rep buffer d) code
                  in
                    (case opn of
                      NumNeg =>
                        (instruction A.negs (R(X 16),R(X 16))
                          ++ failUnless VC) code
                      | NumAbs =>
                        let
                          val done = localFresh()
                        in
                          (instruction A.cmp (R(X 16),I(0))
                           ++ instruction A.b_ge (L(done))
                           ++ instruction A.negs (R(X 16),R(X 16))
                           ++ failUnless VC
                           ++ one (Label done)) code
                        end
                      | _ => unsupported "numeric unary operation")
                  end
              in
                getnum rep a (X 16) code
              end
            | [a,rhs] =>
              let
                val code = if comparison then
                    let
                      val code = compareResult() code
                    in
                      A.cmp (R(X 16),R(X 17)) :: code
                    end
                  else
                    (case opn of
                      NumPlus =>
                        arithmetic(if sgn then A.adds else A.add)
                          (putnum rep buffer d code)
                      | NumMinus =>
                        arithmetic(if sgn then A.subs else A.sub)
                          (putnum rep buffer d code)
                      | NumMul =>
                        let
                          val code = if sgn then
                              (instruction A.cmp (R(X 30),Shifted(X 16,ASR,63))
                                ++ failUnless EQ
                                ++ range rep
                                ++ putnum rep buffer d) code
                            else
                              putnum rep buffer d code
                          val code = A.mul (R(X 16),R(X 16),R(X 17)) :: code
                        in
                          if sgn then
                            A.smulh (R(X 30),R(X 16),R(X 17)) :: code
                          else
                            code
                        end
                      | NumAndb =>
                        (instruction A.and_ (R(X 16),R(X 16),R(X 17))
                           ++ putnum rep buffer d) code
                      | NumOrb =>
                        (instruction A.orr (R(X 16),R(X 16),R(X 17))
                           ++ putnum rep buffer d) code
                      | NumXorb =>
                        (instruction A.eor (R(X 16),R(X 16),R(X 17))
                           ++ putnum rep buffer d) code
                      | _ => unsupported "numeric binary operation")
              in
                if (case rhs of
                      SS.PHREG_ATY (X n) => n <> 16 andalso n <> 17
                    | SS.STACK_ATY _ => true
                    | SS.WORD_ATY _ => true
                    | SS.INTEGER_ATY _ => true
                    | _ => false) then
                  (* Decoding these operands into x17 leaves x16 untouched.
                   * Retain staging for operands using reserved scratch registers. *)
                  (getnum rep a (X 16) ++ getnum rep rhs (X 17)) code
                else (getnum rep a (X 16)
                 ++ stackInto(true,16)
                 ++ storeInto(X 16,SP,0)
                 ++ getnumAt (fsz+2) rep rhs (X 17)
                 ++ loadInto(SP,0,X 16)
                 ++ stackInto(false,16)) code
              end
            | _ => unsupported "numeric operands")
        end
      fun checkedMultiply (rep as (bits,_,_,tag)) code =
        let
          fun isTen (SS.INTEGER_ATY {value=10,precision}) = precision = bits
            | isTen _ = false
          fun timesTen a d =
            let
              val (a,load) =
                case a of
                    SS.PHREG_ATY (X 30) => (X 16,readInto fsz a (X 16))
                  | _ => operandInto fsz a (X 16)
              val (d,store) = destinationInto fsz d (X 16)
              (* For either width the allowed input magnitude, scaled by two
               * for Int63, is R = 0x0ccccccccccccccc. The logical immediate
               * below shifts to R and 2R+1. Biasing the machine operand by
               * R maps Int64's valid interval to [0,2R] and Int63's to
               * [1,2R+1]. Tagged operands are odd, so zero is impossible. *)
              val mask = 0xcccccccccccccccc
            in
              (load
               ++ instruction A.mov (R(X 17),I mask)
               ++ instruction A.add (R(X 30),R(a),Shifted(X 17,LSR,4))
               ++ instruction A.cmp (R(X 30),Shifted(X 17,LSR,3))
               ++ failUnless (if tag then LS else LO)
               ++ instruction A.add (R(d),R(a),Shifted(a,LSL,2))
               ++ instruction A.lsl (R(d),R(d),I(1))
               (* With t = 2x+1, the result representation is 10t-9. *)
               ++ (if tag then instruction A.sub (R(d),R(d),I(9)) else fn c => c)
               ++ store) code
            end
        in
          case (args,res) of
              ([a,rhs],[d]) =>
                if isTen rhs then timesTen a d
                else if isTen a then timesTen rhs d
                else numeric NumMul rep code
            | _ => numeric NumMul rep code
        end
      fun shift arithmeticShift opn (rep as (bits,_,box,_)) code =
        let
          val (buffer,a,rhs,d) = case (box,args,res) of
                          (false,[a,rhs],[d]) => (NONE,a,rhs,d)
                        | (true,[buf,a,rhs],[d]) => (SOME buf,a,rhs,d)
                        | _ => unsupported "shift arity"
          fun dynamic () =
            let
              val wide = localFresh()
              val done = localFresh()
              val code =
                (one (Label done)
                 ++ putnum rep buffer d) code
              val code = if arithmeticShift then
                  A.asr (R(X 16),R(X 16),I(63)) :: code
                else
                  constantInto(0,X 16) code
              val code = (instruction A.cmp (R(X 17),imm (bits))
                 ++ instruction A.b_hs (L(wide))
                 ++ instruction opn (R(X 16),R(X 16),R(X 17))
                 ++ instruction A.b (L(done))
                 ++ one (Label wide)) code
              val code = if arithmeticShift then
                  normalize (bits,true,false,false) (X 16) code
                else
                  code
            in
              (getnum rep a (X 16)
               ++ stackInto(true,16)
               ++ storeInto(X 16,SP,0)
               ++ getnumAt (fsz+2) (if tagged() then (63,false,false,true) else (64,false,false,false)) rhs (X 17)
               ++ loadInto(SP,0,X 16)
               ++ stackInto(false,16)) code
            end
          fun direct () =
            let val (src,load) = numberOperand rep a (X 16)
                val (dst,store) = destinationInto fsz d (X 16)
                val prepare = if arithmeticShift then normalize (bits,true,false,false) src
                              else fn c => c
                val finish = finishNumber rep dst ++ store
                fun oversized () =
                  if arithmeticShift then instruction A.asr (R(dst),R(src),I 63)
                  else constantInto(0,dst)
            in
              case rhs of
                  SS.WORD_ATY {value,precision} =>
                    let val count = IntInf.mod(value,IntInf.<<(1,Word.fromInt precision))
                        val operation =
                          if count >= IntInf.fromInt bits then oversized()
                          else if count = 0 then moveInto(src,dst)
                          else instruction opn (R(dst),R(src),I count)
                    in (load ++ prepare ++ operation ++ finish) code
                    end
                | _ =>
                    let val countRep = if tagged() then (63,false,false,true)
                                       else (64,false,false,false)
                        val (count,loadCount) = numberOperand countRep rhs (X 17)
                        val wide = localFresh()
                        val done = localFresh()
                    in
                      (load ++ prepare ++ loadCount
                       ++ instruction A.cmp (R(count),imm bits)
                       ++ instruction A.b_hs (L(wide))
                       ++ instruction opn (R(dst),R(src),R(count))
                       ++ instruction A.b (L(done)) ++ one (Label wide)
                       ++ oversized() ++ one (Label done) ++ finish) code
                    end
            end
        in
          if not box andalso ordinaryNumber a andalso ordinaryNumber rhs then direct()
          else case rhs of
              SS.WORD_ATY {value,precision} =>
                let
                  val count = IntInf.mod(value,IntInf.<<(1,Word.fromInt precision))
                  val operation =
                    if count >= IntInf.fromInt bits then
                      if arithmeticShift then instruction A.asr (R(X 16),R(X 16),I 63)
                      else constantInto(0,X 16)
                    else if count = 0 then (fn c => c)
                    else instruction opn (R(X 16),R(X 16),I count)
                in
                  if rep = (64,false,false,false) then
                    let val (src,load) = operandInto fsz a (X 16)
                        val (dst,store) = destinationInto fsz d (X 16)
                        val operation =
                          if count >= 64 then
                            if arithmeticShift then instruction A.asr (R(dst),R(src),I 63)
                            else constantInto(0,dst)
                          else if count = 0 then moveInto(src,dst)
                          else instruction opn (R(dst),R(src),I count)
                    in (load ++ operation ++ store) code
                    end
                  else
                    (getnum rep a (X 16)
                     ++ (if arithmeticShift then normalize (bits,true,false,false) (X 16)
                         else (fn c => c))
                     ++ operation ++ putnum rep buffer d) code
                end
            | _ => dynamic ()
        end
      fun convert (src as (bits,sgn,_,_)) (dst as (_,signed,box,_)) extend code =
        let
          val (buffer,a,d) = case (box,args,res) of
                          (false,[a],[d]) => (NONE,a,d)
                        | (true,[buf,a],[d]) => (SOME buf,a,d)
                        | _ => unsupported "conversion arity"
          val code = putnum dst buffer d code
          val code = if signed then
              let
                val code = range dst code
              in
                if not sgn andalso not extend then
                  (instruction A.cmp (R(X 16),I(0))
                    ++ failUnless GE) code
                else
                  code
              end
            else
              code
          val code = if extend then
              normalize (bits,true,false,false) (X 16) code
            else
              code
        in
          getnum src a (X 16) code
        end
      fun realUnary opn code =
        (case (args,res) of
          ([buffer,a],[d]) =>
            let
              val code =
                (storeInto(D 30,X 16,payload())
                 ++ writeInto fsz d (X 16)) code
              val code = if tagged() then
                  (constantInto(IntInf.fromInt(Word.toInt(BackendInfo.tag_real false)),X 17)
                    ++ storeInto(X 17,X 16,0)) code
                else
                  code
            in
              (readInto fsz a (X 16)
               ++ loadInto(X 16,payload(),D 30)
               ++ instruction opn (R(D 30),R(D 30))
               ++ readInto fsz buffer (X 16)) code
            end
          | _ => unsupported "real unary arity")
      fun realCompare name code =
        (case args of
          [a,rhs] =>
            (readInto fsz a (X 16)
              ++ loadInto(X 16,payload(),D 30)
              ++ readInto fsz rhs (X 16)
              ++ loadInto(X 16,payload(),D 31)
              ++ primitiveInto fsz TaggedOperands {name = name,
                                         args = [SS.PHREG_ATY(D 30),SS.PHREG_ATY(D 31)],res = res}) code
          | _ => unsupported "real comparison arity")
      fun toInt isReal code =
        (case (args,res) of
          ([a],[d]) =>
            let val (src,load) =
                  if isReal then
                    let val (base,setup) = operandInto fsz a (X 16)
                    in (D 30,setup ++ loadInto(base,payload(),D 30))
                    end
                  else operandInto fsz a (D 30)
                val (dst,store) = destinationInto fsz d (X 16)
            in
              (load ++ instruction A.fcvtzs (R(dst),R(src))
               ++ (if tagged() then
                     instruction A.lsl (R(dst),R(dst),I 1)
                     ++ instruction A.add (R(dst),R(dst),I 1)
                   else fn c => c)
               ++ store) code
            end
          | _ => unsupported "float conversion arity")
      fun tableSub scale (rep as (_,_,box,_)) code =
        let
          val (buffer,t,i,d) = case (box,args,res) of
                            (false,[t,i],[d]) => (NONE,t,i,d)
                          | (true,[rhs,t,i],[d]) => (SOME rhs,t,i,d)
                          | _ => unsupported "wide table subscript"
        in
          if box then
            (index t i scale
             ++ instruction A.ldr (R(X 16),M(X 17,8))
             ++ putnum rep buffer d) code
          else
            let val (dst,store) = destinationInto fsz d (X 16)
                val accessReg = case dst of X n => if scale = 2 then W n else dst
                                          | _ => unsupported "wide table destination"
            in
              (index t i scale ++ instruction A.ldr (R(accessReg),M(X 17,8))
               ++ finishNumber rep dst ++ store) code
            end
        end
      fun tableUpdate scale (rep as (_,_,box,tag)) code =
        (case (args,res) of
          ([t,i,v],[d]) =>
            let
              (* Decoding an allocated operand uses only x16. Other inputs
               * retain staging because their materialisation may use x17. *)
              val direct = case v of SS.PHREG_ATY (X n) => n <> 16 andalso n <> 17
                                    | _ => false
              val (value,load) =
                if direct andalso not box then
                  let val (src,setup) = operandInto fsz v (X 16)
                  in
                    if tag then (X 16,setup ++ instruction A.lsr (R(X 16),R(src),I 1))
                    else (src,setup)
                  end
                else if direct then numberOperand rep v (X 16)
                else (X 16,stackInto(true,16)
                           ++ storeInto(X 17,SP,0)
                           ++ getnumAt (fsz+2) rep v (X 16)
                           ++ loadInto(SP,0,X 17)
                           ++ stackInto(false,16))
              val accessReg = case value of X n => if scale = 2 then W n else value
                                          | _ => unsupported "wide table source"
              val (dst,store) = destinationInto fsz d (X 16)
            in
              (index t i scale ++ load
               ++ instruction A.str (R(accessReg),M(X 17,8))
               ++ constantInto(1,dst) ++ store) code
            end
          | _ => unsupported "wide table update")
      (* Fold only encodable element offsets. Decode the machine index exactly
       * as index does; bounds checks remain the caller's responsibility. *)
      fun fpBlockAddress t i =
        let
          val offset =
            case machineConstant i of
                SOME n =>
                  let val n = if tagged() andalso mode <> RawIndex
                              then IntInf.div(n,2) else n
                  in if n >= 0 andalso n <= 4094
                     then SOME (8 * (IntInf.toInt n + 1)) else NONE
                  end
              | NONE => NONE
        in
          case offset of
              SOME off =>
                let val (base,setup) = operandInto fsz t (X 16)
                in (base,off,setup)
                end
            | NONE => (X 17,8,index t i 3)
        end
      fun blockSub boxed code =
        (case (boxed,args,res) of
          (false,[t,i],[d]) =>
            let
              val (base,off,setup) = fpBlockAddress t i
              val (dst,finish) = destinationInto fsz d (D 30)
            in
              (setup ++ loadInto(base,off,dst) ++ finish) code
            end
          | (true,[rhs,t,i],[d]) =>
            let
              val code =
                (storeInto(D 30,X 16,payload())
                 ++ writeInto fsz d (X 16)) code
              val code = if tagged() then
                  (constantInto(IntInf.fromInt(Word.toInt(BackendInfo.tag_real false)),X 17)
                    ++ storeInto(X 17,X 16,0)) code
                else
                  code
            in
              (index t i 3
               ++ loadInto(X 17,8,D 30)
               ++ readInto fsz rhs (X 16)) code
            end
          | _ => unsupported "float block subscript")
      fun blockUpdate boxed code =
        (case (boxed,args,res) of
          (false,[t,i,SS.PHREG_ATY (v as D _)],[d]) =>
            let val (base,off,setup) = fpBlockAddress t i
            in
              (setup
               ++ storeInto(v,base,off)
               ++ constantInto(1,X 16)
               ++ writeInto fsz d (X 16)) code
            end
        | (_,[t,i,v],[d]) =>
            if preservesAddress fsz v then
              let val load = if boxed then readInto fsz v (X 16)
                                          ++ loadInto(X 16,payload(),D 30)
                             else readInto fsz v (D 30)
                  val (dst,store) = destinationInto fsz d (X 16)
              in
                (index t i 3 ++ load ++ storeInto(D 30,X 17,8)
                 ++ constantInto(1,dst) ++ store) code
              end
            else let
              val code =
                (loadInto(SP,0,X 17)
                 ++ stackInto(false,16)
                 ++ storeInto(D 30,X 17,8)
                 ++ constantInto(1,X 16)
                 ++ writeInto fsz d (X 16)) code
              val code = if boxed then
                  (readInto (fsz+2) v (X 16)
                    ++ loadInto(X 16,payload(),D 30)) code
                else
                  readInto (fsz+2) v (D 30) code
            in
              (index t i 3
               ++ stackInto(true,16)
               ++ storeInto(X 17,SP,0)) code
            end
          | _ => unsupported "float block update")
    in
      (case name of
        Plus_int63 => taggedBinary A.adds true code
        | Minus_int63 => taggedBinary A.subs true code
        | Plus_word63 => taggedBinary A.add false code
        | Minus_word63 => taggedBinary A.sub false code
        | Plus_int64ub => checked A.adds code
        | Minus_int64ub => checked A.subs code
        | Plus_real32 => binaryReal32 A.fadd code
        | Minus_real32 => binaryReal32 A.fsub code
        | Mul_real32 => binaryReal32 A.fmul code
        | Div_real32 => binaryReal32 A.fdiv code
        | Neg_real16 => signReal16 true code
        | Abs_real16 => signReal16 false code
        | Neg_real32 => unaryReal32 A.fneg code
        | Abs_real32 => unaryReal32 A.fabs code
        | Sqrt_real32 => unaryReal32 A.fsqrt code
        | Less_real32 => compareReal32 MI code
        | Lesseq_real32 => compareReal32 LS code
        | Greater_real32 => compareReal32 GT code
        | Greatereq_real32 => compareReal32 GE code
        | Equal_real32 => compareReal32 EQ code
        | Unequal_real32 => compareReal32 NE code
        | Int_to_real32 =>
          (case (args,res) of
               ([a],[d]) =>
               (readInto fsz a (X 16) ++
                (if tagged() then instruction A.asr (R(X 16),R(X 16),I(1)) else fn c => c) ++
                instruction A.scvtf (R(S 30),R(X 16)) ++ writeReal32 d) code
             | _ => unsupported "int to real32 arity")
        | Bytetable_sub_real32 => tableSub 2 (32,false,false,tagged()) code
        | Bytetable_update_real32 => tableUpdate 2 (32,false,false,tagged()) code
        | Real32_to_f64 =>
          (case (args,res) of
               ([a],[d]) =>
               (readReal32 a (S 30) ++ instruction A.fcvt (R(D 30),R(S 30)) ++
                writeInto fsz d (D 30)) code
             | _ => unsupported "real32 to f64 arity")
        | F64_to_real32 =>
          (case (args,res) of
               ([a],[d]) =>
               (readInto fsz a (D 30) ++ instruction A.fcvt (R(S 30),R(D 30)) ++
                writeReal32 d) code
             | _ => unsupported "f64 to real32 arity")
        | Plus_real => boxed A.fadd code
        | Minus_real => boxed A.fsub code
        | Mul_real => boxed A.fmul code
        | Div_real => boxed A.fdiv code
        | Plus_f64 => fpBinary A.fadd code
        | Minus_f64 => fpBinary A.fsub code
        | Mul_f64 => fpBinary A.fmul code
        | Div_f64 => fpBinary A.fdiv code
        | Neg_f64 => fpUnary A.fneg code
        | Abs_f64 => fpUnary A.fabs code
        | Sqrt_f64 => fpUnary A.fsqrt code
        | Equal_f64 => fpCompare EQ code
        | Unequal_f64 => fpCompare NE code
        | Less_f64 => fpCompare MI code
        | Lesseq_f64 => fpCompare LS code
        | Greater_f64 => fpCompare GT code
        | Greatereq_f64 => fpCompare GE code
        | Int_to_f64 =>
          (case (args,res) of
            ([a],[d]) =>
              let val (src,load) = operandInto fsz a (X 16)
                  val (dst,store) = destinationInto fsz d (D 30)
                  (* Decoding must not overwrite a live allocated input. *)
                  val integer = if tagged() then X 16 else src
              in
                (load
                 ++ (if tagged() then instruction A.asr (R(integer),R(src),I 1)
                     else fn c => c)
                 ++ instruction A.scvtf (R(dst),R(integer)) ++ store) code
              end
            | _ => unsupported "int to float arity")
        | Real_to_f64 =>
          (case (args,res) of
            ([a],[d]) =>
              let val (base,load) = operandInto fsz a (X 16)
                  val (dst,store) = destinationInto fsz d (D 30)
              in (load ++ loadInto(base,payload(),dst) ++ store) code
              end
            | _ => unsupported "real unboxing arity")
        | F64_to_real =>
          (case (args,res) of
            ([a,rhs],[d]) =>
              let val (buffer,loadBuffer) = operandInto fsz a (X 16)
                  val (value,loadValue) = operandInto fsz rhs (D 30)
              in
                (loadBuffer ++ loadValue
                 ++ (if tagged() then
                       constantInto(IntInf.fromInt(Word.toInt(BackendInfo.tag_real false)),X 17)
                       ++ storeInto(X 17,buffer,0)
                     else fn c => c)
                 ++ storeInto(value,buffer,payload())
                 ++ writeInto fsz d buffer) code
              end
            | _ => unsupported "real boxing arity")
        | Get_ctx =>
          (case res of
            [d] =>
              writeInto fsz d (X 28) code
            | _ => unsupported "context arity")
        | Exn_ptr =>
          (case res of
            [d] =>
              (loadInto(X 28,8,X 16)
                ++ writeInto fsz d (X 16)) code
            | _ => unsupported "exception pointer arity")
        | Fresh_exname =>
          let
            val code = (case res of
                [d] =>
                  writeInto fsz d (X 16) code
                | _ => unsupported "exception name arity")
            val code = if parallel() then
                let
                  val retry = localFresh()
                            (* Incoming LR is already saved in the ML frame; w30 is scratch. *)
                in
                  (one (Label retry)
                     ++ instruction A.ldaxr (R(X 16),M(X 17,0))
                     ++ instruction A.add (R(X 16),R(X 16),I(1))
                     ++ instruction A.stlxr (R(W 30),R(X 16),M(X 17,0))
                     ++ instruction A.cbnz (R(W 30),L(retry))) code
                end
              else
                (loadInto(X 17,0,X 16)
                  ++ instruction A.add (R(X 16),R(X 16),I(1))
                  ++ storeInto(X 16,X 17,0)) code
          in
            addressInto(NameLab "exnameCounter",X 17) code
          end
        | Equal_ptr => compare EQ code
        | Plus_word64ub => binary true A.add code
        | Minus_word64ub => binary true A.sub code
        | Mul_word64ub => binary false A.mul code
        | Andb_word64ub => binary false A.and_ code
        | Orb_word64ub => binary false A.orr code
        | Xorb_word64ub => binary false A.eor code
        | Equal_word64ub => compare EQ code
        | Less_word64ub => compare LO code
        | Lesseq_word64ub => compare LS code
        | Greater_word64ub => compare HI code
        | Greatereq_word64ub => compare HS code
        | Equal_int32ub => numeric NumEqual (32,true,false,false) code
        | Equal_int63 => compare EQ code
        | Equal_word63 => compare EQ code
        | Less_int63 => compare LT code
        | Lesseq_int63 => compare LE code
        | Greater_int63 => compare GT code
        | Greatereq_int63 => compare GE code
        | Less_word63 => compare LO code
        | Lesseq_word63 => compare LS code
        | Greater_word63 => compare HI code
        | Greatereq_word63 => compare HS code
        | Equal_int64ub => compare EQ code
        | Less_int64ub => compare LT code
        | Lesseq_int64ub => compare LE code
        | Greater_int64ub => compare GT code
        | Greatereq_int64ub => compare GE code
        | Bytetable_size => size 6 code
        | Table_size => size 6 code
        | Blockf64_size => size 9 code
        | Bytetable_sub =>
          if mode = RawByte then indexedByteOrWord true code
          else subscript 0 A.ldrb true code
        | Bytetable_sub_word16 => subscript 1 A.ldrh true code
        | Word_sub0 =>
          if mode = RawIndex then indexedByteOrWord false code
          else subscript 3 A.ldr false code
        | Bytetable_update => update 0 A.strb true code
        | Bytetable_update_word16 => update 1 A.strh true code
        | Word_update0 => update 3 A.str false code
        | Equal_int31 => numeric NumEqual (31,true,false,true) code
        | Equal_int32b => numeric NumEqual (32,true,false,tagged()) code
        | Equal_char => numeric NumEqual (8,false,false,tagged()) code
        | Equal_word8 => numeric NumEqual (8,false,false,tagged()) code
        | Equal_word31 => numeric NumEqual (31,false,false,true) code
        | Equal_word32ub => numeric NumEqual (32,false,false,false) code
        | Equal_word32b => numeric NumEqual (32,false,false,tagged()) code
        | Equal_int64b => numeric NumEqual (64,true,true,false) code
        | Equal_word64b => numeric NumEqual (64,false,true,false) code
        | Less_int31 => numeric NumLess (31,true,false,true) code
        | Less_int32ub => numeric NumLess (32,true,false,false) code
        | Less_int32b => numeric NumLess (32,true,false,tagged()) code
        | Less_char => numeric NumLess (8,false,false,tagged()) code
        | Less_word8 => numeric NumLess (8,false,false,tagged()) code
        | Less_word31 => numeric NumLess (31,false,false,true) code
        | Less_word32ub => numeric NumLess (32,false,false,false) code
        | Less_word32b => numeric NumLess (32,false,false,tagged()) code
        | Less_int64b => numeric NumLess (64,true,true,false) code
        | Less_word64b => numeric NumLess (64,false,true,false) code
        | Lesseq_int31 => numeric NumLesseq (31,true,false,true) code
        | Lesseq_int32ub => numeric NumLesseq (32,true,false,false) code
        | Lesseq_int32b => numeric NumLesseq (32,true,false,tagged()) code
        | Lesseq_char => numeric NumLesseq (8,false,false,tagged()) code
        | Lesseq_word8 => numeric NumLesseq (8,false,false,tagged()) code
        | Lesseq_word31 => numeric NumLesseq (31,false,false,true) code
        | Lesseq_word32ub => numeric NumLesseq (32,false,false,false) code
        | Lesseq_word32b => numeric NumLesseq (32,false,false,tagged()) code
        | Lesseq_int64b => numeric NumLesseq (64,true,true,false) code
        | Lesseq_word64b => numeric NumLesseq (64,false,true,false) code
        | Greater_int31 => numeric NumGreater (31,true,false,true) code
        | Greater_int32ub => numeric NumGreater (32,true,false,false) code
        | Greater_int32b => numeric NumGreater (32,true,false,tagged()) code
        | Greater_char => numeric NumGreater (8,false,false,tagged()) code
        | Greater_word8 => numeric NumGreater (8,false,false,tagged()) code
        | Greater_word31 => numeric NumGreater (31,false,false,true) code
        | Greater_word32ub => numeric NumGreater (32,false,false,false) code
        | Greater_word32b => numeric NumGreater (32,false,false,tagged()) code
        | Greater_int64b => numeric NumGreater (64,true,true,false) code
        | Greater_word64b => numeric NumGreater (64,false,true,false) code
        | Greatereq_int31 => numeric NumGreatereq (31,true,false,true) code
        | Greatereq_int32ub => numeric NumGreatereq (32,true,false,false) code
        | Greatereq_int32b => numeric NumGreatereq (32,true,false,tagged()) code
        | Greatereq_char => numeric NumGreatereq (8,false,false,tagged()) code
        | Greatereq_word8 => numeric NumGreatereq (8,false,false,tagged()) code
        | Greatereq_word31 => numeric NumGreatereq (31,false,false,true) code
        | Greatereq_word32ub => numeric NumGreatereq (32,false,false,false) code
        | Greatereq_word32b => numeric NumGreatereq (32,false,false,tagged()) code
        | Greatereq_int64b => numeric NumGreatereq (64,true,true,false) code
        | Greatereq_word64b => numeric NumGreatereq (64,false,true,false) code
        | Plus_int31 => numeric NumPlus (31,true,false,true) code
        | Plus_int32ub => numeric NumPlus (32,true,false,false) code
        | Plus_int32b => numeric NumPlus (32,true,false,tagged()) code
        | Plus_word31 => numeric NumPlus (31,false,false,true) code
        | Plus_word32ub => numeric NumPlus (32,false,false,false) code
        | Plus_word32b => numeric NumPlus (32,false,false,tagged()) code
        | Plus_int64b => numeric NumPlus (64,true,true,false) code
        | Plus_word64b => numeric NumPlus (64,false,true,false) code
        | Minus_int31 => numeric NumMinus (31,true,false,true) code
        | Minus_int32ub => numeric NumMinus (32,true,false,false) code
        | Minus_int32b => numeric NumMinus (32,true,false,tagged()) code
        | Minus_word31 => numeric NumMinus (31,false,false,true) code
        | Minus_word32ub => numeric NumMinus (32,false,false,false) code
        | Minus_word32b => numeric NumMinus (32,false,false,tagged()) code
        | Minus_int64b => numeric NumMinus (64,true,true,false) code
        | Minus_word64b => numeric NumMinus (64,false,true,false) code
        | Mul_int31 => numeric NumMul (31,true,false,true) code
        | Mul_int32ub => numeric NumMul (32,true,false,false) code
        | Mul_int32b => numeric NumMul (32,true,false,tagged()) code
        | Mul_word31 => numeric NumMul (31,false,false,true) code
        | Mul_word32ub => numeric NumMul (32,false,false,false) code
        | Mul_word32b => numeric NumMul (32,false,false,tagged()) code
        | Mul_int63 => checkedMultiply (63,true,false,true) code
        | Mul_int64ub => checkedMultiply (64,true,false,false) code
        | Mul_int64b => numeric NumMul (64,true,true,false) code
        | Mul_word63 => numeric NumMul (63,false,false,true) code
        | Mul_word64b => numeric NumMul (64,false,true,false) code
        | Neg_int31 => numeric NumNeg (31,true,false,true) code
        | Neg_int32ub => numeric NumNeg (32,true,false,false) code
        | Neg_int32b => numeric NumNeg (32,true,false,tagged()) code
        | Neg_int63 => numeric NumNeg (63,true,false,true) code
        | Neg_int64ub => numeric NumNeg (64,true,false,false) code
        | Neg_int64b => numeric NumNeg (64,true,true,false) code
        | Abs_int31 => numeric NumAbs (31,true,false,true) code
        | Abs_int32ub => numeric NumAbs (32,true,false,false) code
        | Abs_int32b => numeric NumAbs (32,true,false,tagged()) code
        | Abs_int63 => numeric NumAbs (63,true,false,true) code
        | Abs_int64ub => numeric NumAbs (64,true,false,false) code
        | Abs_int64b => numeric NumAbs (64,true,true,false) code
        | Andb_word31 => numeric NumAndb (31,false,false,true) code
        | Andb_word32ub => numeric NumAndb (32,false,false,false) code
        | Andb_word32b => numeric NumAndb (32,false,false,tagged()) code
        | Andb_word63 => numeric NumAndb (63,false,false,true) code
        | Andb_word64b => numeric NumAndb (64,false,true,false) code
        | Orb_word31 => numeric NumOrb (31,false,false,true) code
        | Orb_word32ub => numeric NumOrb (32,false,false,false) code
        | Orb_word32b => numeric NumOrb (32,false,false,tagged()) code
        | Orb_word63 => numeric NumOrb (63,false,false,true) code
        | Orb_word64b => numeric NumOrb (64,false,true,false) code
        | Xorb_word31 => numeric NumXorb (31,false,false,true) code
        | Xorb_word32ub => numeric NumXorb (32,false,false,false) code
        | Xorb_word32b => numeric NumXorb (32,false,false,tagged()) code
        | Xorb_word63 => numeric NumXorb (63,false,false,true) code
        | Xorb_word64b => numeric NumXorb (64,false,true,false) code
        | Neg_real => realUnary A.fneg code
        | Abs_real => realUnary A.fabs code
        | Equal_real => realCompare Equal_f64 code
        | Unequal_real => realCompare Unequal_f64 code
        | Less_real => realCompare Less_f64 code
        | Lesseq_real => realCompare Lesseq_f64 code
        | Greater_real => realCompare Greater_f64 code
        | Greatereq_real => realCompare Greatereq_f64 code
        | Max_f64 => fpBinary A.fmax code
        | Min_f64 => fpBinary A.fmin code
        | F64_to_int => toInt false code
        | Real_to_int => toInt true code
        | Is_null =>
          (case args of
            [a] =>
              primitiveInto fsz TaggedOperands {name = Equal_ptr,args = [a,integer 0],res = res} code
            | _ => unsupported "null arity")
        | Shift_left_word31 => shift false A.lsl (31,false,false,true) code
        | Shift_left_word32ub => shift false A.lsl (32,false,false,false) code
        | Shift_left_word32b => shift false A.lsl (32,false,false,tagged()) code
        | Shift_left_word63 => shift false A.lsl (63,false,false,true) code
        | Shift_left_word64ub => shift false A.lsl (64,false,false,false) code
        | Shift_left_word64b => shift false A.lsl (64,false,true,false) code
        | Shift_right_signed_word31 => shift true A.asr (31,false,false,true) code
        | Shift_right_signed_word32ub => shift true A.asr (32,false,false,false) code
        | Shift_right_signed_word32b => shift true A.asr (32,false,false,tagged()) code
        | Shift_right_signed_word63 => shift true A.asr (63,false,false,true) code
        | Shift_right_signed_word64ub => shift true A.asr (64,false,false,false) code
        | Shift_right_signed_word64b => shift true A.asr (64,false,true,false) code
        | Shift_right_unsigned_word31 => shift false A.lsr (31,false,false,true) code
        | Shift_right_unsigned_word32ub => shift false A.lsr (32,false,false,false) code
        | Shift_right_unsigned_word32b => shift false A.lsr (32,false,false,tagged()) code
        | Shift_right_unsigned_word63 => shift false A.lsr (63,false,false,true) code
        | Shift_right_unsigned_word64ub => shift false A.lsr (64,false,false,false) code
        | Shift_right_unsigned_word64b => shift false A.lsr (64,false,true,false) code
        | Int31_to_int32b => convert (31,true,false,true) (32,true,false,tagged()) false code
        | Int31_to_int32ub => convert (31,true,false,true) (32,true,false,false) false code
        | Int32b_to_int31 => convert (32,true,false,tagged()) (31,true,false,true) false code
        | Int32b_to_word32b => convert (32,true,false,tagged()) (32,false,false,tagged()) false code
        | Int32ub_to_int31 => convert (32,true,false,false) (31,true,false,true) false code
        | Int31_to_int64b => convert (31,true,false,true) (64,true,true,false) false code
        | Int31_to_int64ub => convert (31,true,false,true) (64,true,false,false) false code
        | Int64b_to_int31 => convert (64,true,true,false) (31,true,false,true) false code
        | Word31_to_word32b => convert (31,false,false,true) (32,false,false,tagged()) false code
        | Word31_to_word32ub => convert (31,false,false,true) (32,false,false,false) false code
        | Word32b_to_word31 => convert (32,false,false,tagged()) (31,false,false,true) false code
        | Word32ub_to_word31 => convert (32,false,false,false) (31,false,false,true) false code
        | Word31_to_word32ub_X => convert (31,false,false,true) (32,false,false,false) true code
        | Word31_to_word32b_X => convert (31,false,false,true) (32,false,false,tagged()) true code
        | Word32b_to_int32b => convert (32,false,false,tagged()) (32,true,false,tagged()) false code
        | Word32b_to_int32b_X => convert (32,false,false,tagged()) (32,true,false,tagged()) true code
        | Word32ub_to_int32ub => convert (32,false,false,false) (32,true,false,false) false code
        | Word31_to_int31 => convert (31,false,false,true) (31,true,false,true) false code
        | Word32b_to_int31 => convert (32,false,false,tagged()) (31,true,false,true) false code
        | Int32b_to_word31 => convert (32,true,false,tagged()) (31,false,false,true) false code
        | Word32b_to_int31_X => convert (32,false,false,tagged()) (31,true,false,true) true code
        | Word64ub_to_int32ub => convert (64,false,false,false) (32,true,false,false) false code
        | Word32ub_to_word64ub => convert (32,false,false,false) (64,false,false,false) false code
        | Word64ub_to_word32ub => convert (64,false,false,false) (32,false,false,false) false code
        | Word64ub_to_int64ub => convert (64,false,false,false) (64,true,false,false) false code
        | Word64ub_to_int64ub_X => convert (64,false,false,false) (64,true,false,false) true code
        | Word31_to_word64b => convert (31,false,false,true) (64,false,true,false) false code
        | Word31_to_word64b_X => convert (31,false,false,true) (64,false,true,false) true code
        | Word64b_to_int31 => convert (64,false,true,false) (31,true,false,true) false code
        | Word64b_to_int64b_X => convert (64,false,true,false) (64,true,true,false) true code
        | Word64b_to_int64b => convert (64,false,true,false) (64,true,true,false) false code
        | Word32b_to_word64b => convert (32,false,false,tagged()) (64,false,true,false) false code
        | Word32b_to_word64b_X => convert (32,false,false,tagged()) (64,false,true,false) true code
        | Word64b_to_word32b => convert (64,false,true,false) (32,false,false,tagged()) false code
        | Word64b_to_int31_X => convert (64,false,true,false) (31,true,false,true) true code
        | Int32b_to_int64b => convert (32,true,false,tagged()) (64,true,true,false) false code
        | Int32ub_to_int64ub => convert (32,true,false,false) (64,true,false,false) false code
        | Int64b_to_word64b => convert (64,true,true,false) (64,false,true,false) false code
        | Int64ub_to_word64ub => convert (64,true,false,false) (64,false,false,false) false code
        | Int64ub_to_int32ub => convert (64,true,false,false) (32,true,false,false) false code
        | Int63_to_int64b => convert (63,true,false,true) (64,true,true,false) false code
        | Int64b_to_int63 => convert (64,true,true,false) (63,true,false,true) false code
        | Word32b_to_word63 => convert (32,false,false,tagged()) (63,false,false,true) false code
        | Word63_to_word32b => convert (63,false,false,true) (32,false,false,tagged()) false code
        | Word63_to_word31 => convert (63,false,false,true) (31,false,false,true) false code
        | Word31_to_word63 => convert (31,false,false,true) (63,false,false,true) false code
        | Word31_to_word63_X => convert (31,false,false,true) (63,false,false,true) true code
        | Word63_to_word64b => convert (63,false,false,true) (64,false,true,false) false code
        | Word63_to_word64b_X => convert (63,false,false,true) (64,false,true,false) true code
        | Word64b_to_word63 => convert (64,false,true,false) (63,false,false,true) false code
        | Word64ub_to_word63 => convert (64,false,false,false) (63,false,false,true) false code
        | Int31_to_int63 => convert (31,true,false,true) (63,true,false,true) false code
        | Int63_to_int31 => convert (63,true,false,true) (31,true,false,true) false code
        | Int32b_to_int63 => convert (32,true,false,tagged()) (63,true,false,true) false code
        | Int63_to_int32b => convert (63,true,false,true) (32,true,false,tagged()) false code
        | Word32b_to_int63 => convert (32,false,false,tagged()) (63,true,false,true) false code
        | Word32b_to_int63_X => convert (32,false,false,tagged()) (63,true,false,true) true code
        | Word64b_to_word31 => convert (64,false,true,false) (31,false,false,true) false code
        | Word64b_to_int63 => convert (64,false,true,false) (63,true,false,true) false code
        | Word64b_to_int63_X => convert (64,false,true,false) (63,true,false,true) true code
        | Int63_to_int64ub => convert (63,true,false,true) (64,true,false,false) false code
        | Int64ub_to_int63 => convert (64,true,false,false) (63,true,false,true) false code
        | Word63_to_word64ub => convert (63,false,false,true) (64,false,false,false) false code
        | Word63_to_word64ub_X => convert (63,false,false,true) (64,false,false,false) true code
        | Word64ub_to_word31 => convert (64,false,false,false) (31,false,false,true) false code
        | Int64ub_to_int31 => convert (64,true,false,false) (31,true,false,true) false code
        | Word31_to_word64ub => convert (31,false,false,true) (64,false,false,false) false code
        | Word31_to_word64ub_X => convert (31,false,false,true) (64,false,false,false) true code
        | Word32ub_to_int64ub => convert (32,false,false,false) (64,true,false,false) false code
        | Word32ub_to_int64ub_X => convert (32,false,false,false) (64,true,false,false) true code
        | Word32ub_to_word64ub_X => convert (32,false,false,false) (64,false,false,false) true code
        | Blockf64_sub_real => blockSub true code
        | Blockf64_sub_f64 => blockSub false code
        | Native_mod_bounded taggedInt =>
            (case (args,res) of
                 ([x,SS.INTEGER_ATY {value=divisor,...},SS.INTEGER_ATY {value=multiplier,...},
                   SS.INTEGER_ATY {value=shift,...}],[dst]) =>
                   let
                     val untag = if taggedInt then instruction A.asr (R(X 16),R(X 16),I(1))
                                 else fn code => code
                     val retag = if taggedInt then
                                   instruction A.lsl (R(X 16),R(X 16),I(1))
                                   ++ instruction A.orr (R(X 16),R(X 16),I(1))
                                 else fn code => code
                   in
                     (readInto fsz x (X 16)
                      ++ untag
                      ++ constantInto(multiplier,X 17)
                      ++ instruction A.mul (R(X 17),R(X 16),R(X 17))
                      ++ instruction A.lsr (R(X 17),R(X 17),imm (IntInf.toInt shift))
                      ++ constantInto(divisor,X 30)
                      ++ instruction A.msub (R(X 16),R(X 17),R(X 30),R(X 16))
                      ++ retag
                      ++ writeInto fsz dst (X 16)) code
                   end
               | _ => unsupported "bounded constant modulo")
        | Blockf64_update_real => blockUpdate true code
        | Blockf64_update_f64 => blockUpdate false code
        | Bytetable_sub_word31 => tableSub 2 (if tagged() then 31 else 32,false,false,tagged()) code
        | Bytetable_update_word31 =>
          tableUpdate 2 (if tagged() then 31 else 32,false,false,tagged()) code
        | Bytetable_sub_word32ub => tableSub 2 (32,false,false,false) code
        | Bytetable_update_word32ub => tableUpdate 2 (32,false,false,false) code
        | Bytetable_sub_word32b => tableSub 2 (32,false,false,tagged()) code
        | Bytetable_update_word32b => tableUpdate 2 (32,false,false,tagged()) code
        | Bytetable_sub_word63 => tableSub 3 (if tagged() then 63 else 64,false,false,tagged()) code
        | Bytetable_update_word63 =>
          tableUpdate 3 (if tagged() then 63 else 64,false,false,tagged()) code
        | Bytetable_sub_word64ub => tableSub 3 (64,false,false,false) code
        | Bytetable_update_word64ub => tableUpdate 3 (64,false,false,false) code
        | Bytetable_sub_word64b => tableSub 3 (64,false,true,false) code
        | Bytetable_update_word64b => tableUpdate 3 (64,false,true,false) code
        | _ => unsupported ("primitive " ^ PrimName.pp_prim name))
    end
  val dataLabels : label list ref = ref []
  fun dataLabel l = if List.exists (fn x => AddressLabels.eq(x,l)) (!dataLabels) then ()
                    else dataLabels := l :: !dataLabels
  fun epilogueInto fsz code =
    (loadInto (SP,8*(fsz+even(!currentArgs)),X 29)
       ++ loadInto (SP,8*(fsz+even(!currentArgs)+1),X 30)
       ++ stackInto (false,8*(fsz+even(!currentArgs)+2))
       (* GC calls materialise x30 and branch without a hardware call.
        * Pair them with an ordinary indirect branch, not a return-stack pop. *)
       ++ one (if gc() then A.br (R(X 30)) else A.ret)) code
  (* Physical-register liveness is separate from GC root liveness: raw words,
   * region pointers and unboxed doubles all need preservation here. Only
   * C-clobbered registers can require a save at a region helper call. *)
  fun memberReg r rs = List.exists (fn s => r = s) rs
  fun unionRegs (rs,ss) = foldl (fn (r,ss) => if memberReg r ss then ss else r::ss) ss rs
  fun atyRegs (SS.PHREG_ATY r) = if memberReg r savedRegs then [r] else []
    | atyRegs _ = []
  val functionRegs : A.reg list ref = ref []
  val insideHandler = ref false
  val conservativeRegionCalls = ref false
  (* Region entry uses independent sources: the context, a frame address and
   * a raw policy constant. Set these directly after saving live registers;
   * fsz includes that save area, so the descriptor still addresses the original
   * frame. Other argument shapes retain simultaneous stack staging. *)
  fun regionArgumentsInto fsz args code =
    case args of
      [SS.PHREG_ATY (X 28)] => moveInto (X 28,X 0) code
    | [SS.PHREG_ATY (X 28),addr as SS.REG_F_ATY _,
       policy as SS.INTEGER_ATY {precision = 0,...}] =>
        (moveInto (X 28,X 0)
         ++ readInto fsz addr (X 1)
         ++ readInto fsz policy (X 2)) code
    | _ => argumentsInto fsz args code
  fun regionCallInto live =
    internalCallWithArgsInto regionArgumentsInto
      (if !conservativeRegionCalls then savedRegs else live)
  val registerLvars = map (fn lv => (A.RI.lv_to_reg lv,lv)) (A.RI.all_regs @ A.RI.f64_phregs)
  fun registerLvar r = #2(valOf(List.find (fn (s,_) => r = s) registerLvars))
  fun switchParts (LS.SWITCH(a,cases,default)) = (a,map #2 cases,default)
  fun liveStmts statements live = foldr (fn (ls,live) => liveStmt ls live) live statements
  and liveSwitch (a,cases,default) live =
    unionRegs(atyRegs a,foldl (fn (body,rs) => unionRegs(liveStmts body live,rs))
      (liveStmts default live) cases)
  and liveStmt ls live =
    case ls of
      LS.SCOPE {scope,...} => liveStmts scope live
    | LS.LETREGION {body,...} => liveStmts body live
    | LS.HANDLE {default,handl = (handl,closure),
                 handl_return = (returned,result,_),...} =>
        if null(handlerIncoming returned result live) then
          liveStmts handl (unionRegs(atyRegs closure,liveStmts default live))
        else savedRegs
    | LS.SWITCH_I {switch,...} => liveSwitch (switchParts switch) live
    | LS.SWITCH_W {switch,...} => liveSwitch (switchParts switch) live
    | LS.SWITCH_C switch => liveSwitch (switchParts switch) live
    | LS.SWITCH_S switch => liveSwitch (switchParts switch) live
    | LS.SWITCH_E switch => liveSwitch (switchParts switch) live
    | _ =>
        let
          val flow = ref false
          fun atom a =
            case a of
              SS.PHREG_ATY r => if memberReg r savedRegs then LS.PHREG(registerLvar r) else LS.UNIT
            | SS.FLOW_VAR_ATY _ => (flow := true; LS.UNIT)
            | _ => LS.UNIT
          val mapped = hd(LS.map_lss atom (fn x => x) (fn x => x) [ls])
          val (defs,uses) = LS.def_use_var_ls mapped
          val defs = map A.RI.lv_to_reg defs
          val uses = map A.RI.lv_to_reg uses
          val incoming = unionRegs(uses,List.filter (fn r => not(memberReg r defs)) live)
        in
          (* Flow-producing operations jump directly to a later switch arm.
           * Include every register used in this function on that edge, so a
           * skipped definition cannot incorrectly kill a branch's input. *)
          if !flow then unionRegs(!functionRegs,incoming) else incoming
        end
  (* The handler closure is called after unwinding; its caller-clobbered
   * registers do not survive that call. FetchAndFlush therefore stores values
   * needed after HANDLE in stack slots and reloads them in returned. The result
   * is defined by the explicit move from x0 before returned. Check that this
   * exceptional edge has no other register inputs before using precise saves.
   * Unknown inputs retain the old conservative policy, including before HANDLE. *)
  and handlerIncoming returned result live =
    List.filter (fn r => not(memberReg r (atyRegs result))) (liveStmts returned live)
  (* A byte result may stay raw until its sole index use. Scan backwards
   * across straight-line, non-allocating operations, and use the existing
   * live-out information to rule out uses after the table operation. *)
  fun rawIndexPair live statement preceding =
    let
      fun mentions r = List.exists (fn SS.PHREG_ATY s => s = r | _ => false)
      fun find r middle (ls::rest) =
            (case ls of
                 LS.PRIM {name=PrimName.Bytetable_sub,args,res=[SS.PHREG_ATY dst]} =>
                   if dst = r andalso not (List.exists (fn scratch => mentions scratch args)
                                                       [X 16,X 17,X 30])
                   then SOME(ls,middle,rest) else NONE
               | LS.PRIM {name,args,res} =>
                   if (name = PrimName.Mul_int63 orelse name = PrimName.Mul_int64ub)
                      andalso not (mentions r args orelse mentions r res)
                   then find r (ls::middle) rest else NONE
               | LS.ASSIGN {pat=SS.PHREG_ATY dst,bind=LS.SELECT (_,src)} =>
                   if dst <> r andalso not (mentions r [src])
                   then find r (ls::middle) rest else NONE
               | LS.ASSIGN {pat=SS.PHREG_ATY dst,bind=LS.LOAD _} =>
                   if dst <> r then find r (ls::middle) rest else NONE
               | _ => NONE)
        | find _ _ [] = NONE
      fun index (SS.PHREG_ATY (r as X n),other,res) =
            if n < 16 andalso not (mentions r other)
               andalso (not (memberReg r live) orelse mentions r res)
            then find r [] preceding else NONE
        | index _ = NONE
    in
      if !insideHandler orelse sampledProfile() then NONE
      else
        case statement of
            LS.PRIM {name=PrimName.Word_sub0,args=[table,i],res} => index(i,[table],res)
          | LS.PRIM {name=PrimName.Word_update0,args=[table,i,v],res} => index(i,[table,v],res)
          | _ => NONE
    end
  (* Fuse unchecked 32*x+y, also across the independent byte load in a hash
   * recurrence. With t(x)=2*x+1 the tagged result is (t(x)<<5)+t(y)-32,
   * including Word63 wraparound. Checked primitives are deliberately excluded.
   * Do not delay the multiply past a use of its result or a write to its input. *)
  fun shiftAddPair live statement preceding =
    let
      fun gp (SS.PHREG_ATY (r as X n)) = if n < 16 then SOME r else NONE
        | gp _ = NONE
      fun mentions r = List.exists (fn SS.PHREG_ATY s => r = s | _ => false)
      fun thirtyTwo (SS.INTEGER_ATY {value=32,...}) = true
        | thirtyTwo (SS.WORD_ATY {value=32,...}) = true
        | thirtyTwo _ = false
      fun source [a,rhs] = if thirtyTwo a then gp rhs else if thirtyTwo rhs then gp a else NONE
        | source _ = NONE
      fun pair tag product other dst =
        let
          fun find middle ((producer as LS.PRIM{name,args,res=[SS.PHREG_ATY r]}) :: rest) =
                if r = product andalso
                   name = (if tag then PrimName.Mul_word63 else PrimName.Mul_word64ub)
                then
                  (case source args of
                       SOME src =>
                         if List.all (fn LS.PRIM{args,res,...} =>
                               not(mentions product args orelse mentions product res orelse mentions src res)
                             | _ => false) middle
                         then SOME(producer,middle,rest,
                           instruction A.add (R(dst),R(other),Shifted(src,LSL,5))
                           ++ (if tag then instruction A.sub (R(dst),R(dst),I 32) else fn c => c))
                         else NONE
                     | NONE => NONE)
                else if name = PrimName.Bytetable_sub andalso null middle
                then find [producer] rest else NONE
            | find _ _ = NONE
        in
          if product = other orelse (memberReg product live andalso dst <> product)
          then NONE else find [] preceding
        end
    in
      if !insideHandler orelse sampledProfile() then NONE
      else case statement of
          LS.PRIM{name,args=[a,rhs],res=[dst]} =>
            if name = PrimName.Plus_word63 orelse name = PrimName.Plus_word64ub then
              (case (gp a,gp rhs,gp dst) of
                   (SOME a,SOME rhs,SOME dst) =>
                     (case pair (name = PrimName.Plus_word63) a rhs dst of
                          SOME found => SOME found
                        | NONE => pair (name = PrimName.Plus_word63) rhs a dst)
                 | _ => NONE)
            else NONE
        | _ => NONE
    end
  (* These registers are caller-saved in the ML ABI. Use them only when
   * the enclosing function and any expanded helper leave them unused. *)
  val hoistScratchAvailable = ref false
  fun hoistScratch aty =
    case aty of SS.PHREG_ATY (X n) => n = 16 orelse n = 19 orelse n = 20 | _ => false

  fun hoistLoopAddresses body =
    let
      fun gpr (W n) = X n
        | gpr reg = reg
      fun regs ea =
        case ea of
            R reg => [gpr reg]
          | M (base,_) => [base]
          | Indexed (base,index,_,_) => [base,index]
          | Shifted (reg,_,_) => [reg]
          | GotMemory (reg,_) => [reg]
          | _ => []
      fun writes (dst,inputs) = SOME (regs dst,List.concat (map regs inputs))
      fun overflowTarget target =
        case !unitOverflowStub of SOME lab => eq_lab(lab,target) | NONE => false
      fun overflowBranch target = if overflowTarget target then SOME ([],[]) else NONE
      (* Only straight-line, non-allocating code can carry the bases. *)
      fun effects inst =
        case inst of
            A.adrp (d,a) => writes(d,[a])
          | A.mov (d,a) => writes(d,[a])
          | A.movz (d,a,shift) => writes(d,[a,shift])
          | A.add (d,a,rhs) => writes(d,[a,rhs])
          | A.adds (d,a,rhs) => writes(d,[a,rhs])
          | A.sub (d,a,rhs) => writes(d,[a,rhs])
          | A.lsl (d,a,n) => writes(d,[a,n])
          | A.asr (d,a,n) => writes(d,[a,n])
          | A.ldr (d,a) => writes(d,[a])
          | A.ldrb (d,a) => writes(d,[a])
          | A.cmp (a,rhs) => SOME ([],regs a @ regs rhs)
          | A.b_hi (L target) => overflowBranch target
          | A.b_hs (L target) => overflowBranch target
          | A.b_vs (L target) => overflowBranch target
          | _ => NONE
      fun overwritten reg code =
        case code of
            [] => false
          | inst::rest =>
              (case effects inst of
                   SOME (defs,uses) =>
                     not (memberReg reg uses) andalso
                     (memberReg reg defs orelse overwritten reg rest)
                 | NONE => false)
      fun scratchDead code =
        case code of
            [] => true
          | inst::rest =>
              (case effects inst of
                   SOME (defs,uses) =>
                     not (memberReg (X 16) uses) andalso
                     (memberReg (X 16) defs orelse scratchDead rest)
                 | NONE => false)
      fun splitByte temp code =
        case code of
            A.add (R (X 16),R base,I 8) ::
              A.ldrb (dst,Indexed (X 16,index,LSL,0)) :: rest =>
                if base = temp andalso index <> X 16 andalso index <> temp
                   andalso (memberReg temp (regs dst) orelse overwritten temp rest)
                   andalso (memberReg (X 16) (regs dst) orelse scratchDead rest)
                then SOME ([],A.ldrb (dst,Indexed (X 19,index,LSL,0)) :: rest)
                else NONE
          | (shift as A.asr (R dst,R src,I 1)) :: rest =>
              if dst = X 17 andalso src <> temp andalso src <> X 16
              then Option.map (fn (prefix,tail) => (shift::prefix,tail)) (splitByte temp rest)
              else NONE
          | _ => NONE
      fun stringBase code =
        case code of
            A.adrp (R (X 16),GotPage (lab as DatLab _)) ::
              A.ldr (R (X 16),GotMemory (X 16,got)) ::
              A.mov (R (temp as X n),R (X 16)) :: rest =>
                if eq_lab(lab,got) andalso n < 16 then
                  Option.map (fn (prefix,tail) =>
                    ([A.adrp (R (X 19),GotPage lab),
                      A.ldr (R (X 19),GotMemory (X 19,lab)),
                      A.add (R (X 19),R (X 19),I 8)],prefix @ tail))
                    (splitByte temp rest)
                else NONE
          | inst::rest =>
              Option.map (fn (setup,tail) => (setup,inst::tail)) (stringBase rest)
          | [] => NONE
      fun tableBase defs code =
        case code of
            A.add (R (X 16),R (base as X n),I 8) ::
              A.ldr (dst,Indexed (X 16,index,LSL,3)) :: rest =>
                if n < 16 andalso not (memberReg base defs) andalso index <> X 16
                   andalso (memberReg (X 16) (regs dst) orelse scratchDead rest)
                then SOME ([A.add (R (X 20),R base,I 8)],
                           A.ldr (dst,Indexed (X 20,index,LSL,3)) :: rest)
                else NONE
          | inst::rest =>
              Option.map (fn (setup,tail) => (setup,inst::tail)) (tableBase defs rest)
          | [] => NONE
    in
      if not (!hoistScratchAvailable) then ([],body)
      else
        case List.mapPartial effects body of
            access =>
              if length access <> length body orelse
                 List.exists (fn (defs,uses) =>
                   List.exists (fn r => memberReg r defs orelse memberReg r uses) [X 19,X 20]) access
              then ([],body)
              else
                (case stringBase body of
                     NONE => ([],body)
                   | SOME (setup,rewritten) =>
                       case tableBase (List.concat (map #1 access)) rewritten of
                           NONE => (setup,rewritten)
                         | SOME (table,tail) =>
                             (* The table rewrite can remove an x16 definition
                              * that established deadness after the byte read. *)
                             let
                               fun afterByte (A.ldrb (_,Indexed (X 19,_,_,_)) :: rest) =
                                     scratchDead rest
                                 | afterByte (_::rest) = afterByte rest
                                 | afterByte [] = false
                             in if afterByte tail then (setup @ table,tail)
                                else (setup,rewritten)
                             end)
    end

  (* Rotate the simple signed-test shape emitted for a self-tail loop.
   * The old tail jump skipped the result moves and the jump to the
   * switch join. On the new exit edge, take the original false arm. *)
  fun rotateLoop loop initial body =
    case body of
        (test as A.cmp (R (X n),I limit)) :: A.b_lt (L yes) ::
          A.b (L no) :: Label entry :: rest =>
          if not (eq_lab(entry,yes)) then Label loop :: body
          else
            let
              fun backEdge (A.b (L target)) = eq_lab(target,loop)
                | backEdge _ = false
              fun exit (A.mov _ :: rest) = exit rest
                | exit (A.b (L target) :: (rest as Label lab :: _)) =
                    if eq_lab(lab,no) andalso not (eq_lab(target,loop))
                       andalso not (List.exists backEdge rest)
                    then SOME rest else NONE
                | exit _ = NONE
              fun split (instruction::rest,revBody) =
                    if backEdge instruction then
                      Option.map (fn tail => (revBody,tail)) (exit rest)
                    else split (rest,instruction::revBody)
                | split ([],_) = NONE
              val enter =
                case initial of
                    SOME (reg,value) => reg = X n andalso value >= ~9223372036854775808
                                         andalso value < limit
                  | NONE => false
            in
              case split (rest,[]) of
                  SOME (revBody,tail) =>
                    let
                      val loopBody = rev revBody
                      val (setup,loopBody) =
                        if n < 16 then hoistLoopAddresses loopBody else ([],loopBody)
                      val rotated = setup @ (Label yes :: loopBody @ (test :: A.b_lt (L yes) :: tail))
                    in if enter then rotated else test :: A.b_ge (L no) :: rotated
                    end
                | NONE => Label loop :: body
            end
      | _ => Label loop :: body

  (* Preserve the CCALL register contract. Recover a constant divisor only
   * through the immediately preceding straight-line argument assignments.
   * For d > 1, m = floor(2^64/d) gives q = high(n*m) <= floor(n/d),
   * differing by at most one. Thus one unsigned correction suffices, without
   * a range assumption on n or an overflowing intermediate remainder. *)
  fun constantWordModulo fsz name args res preceding =
    let
      val representation =
        case name of
            "__mod_word64ub" => SOME(64,false)
          | "__mod_word63" => SOME(63,true)
          | "__mod_word32ub" => SOME(32,false)
          | "__mod_word31" => SOME(31,true)
          | _ => NONE
      fun literal (SS.WORD_ATY {value,precision}) =
            SOME(IntInf.mod(value,IntInf.<<(1,Word.fromInt precision)))
        | literal _ = NONE
      fun find reg 0 _ = NONE
        | find reg fuel (LS.ASSIGN{pat=SS.PHREG_ATY dst,bind=LS.ATOM{aty}}::rest) =
            if reg = dst then literal aty else find reg (fuel-1) rest
        | find _ _ _ = NONE
      fun divisor aty =
        case aty of SS.PHREG_ATY reg => find reg 8 preceding | _ => literal aty
    in
      case (representation,args,res) of
          (SOME(bits,tag),[_,src,divisorArg,_],[dst]) =>
            (case divisor divisorArg of
                 SOME d =>
                   if d <= 0 orelse d >= IntInf.<<(1,Word.fromInt bits) then NONE
                   else
                     let
                       val decode = readInto fsz src (X 16)
                         ++ (if tag then instruction A.lsr (R(X 16),R(X 16),I 1)
                             else (fn c => c))
                         ++ (if bits < 63 then instruction A.ubfx (R(X 16),R(X 16),I 0,imm bits)
                             else (fn c => c))
                       val calculate =
                         if d = 1 then constantInto(0,X 16)
                         else
                           constantInto(IntInf.div(18446744073709551616,d),X 17)
                           ++ instruction A.umulh (R(X 30),R(X 16),R(X 17))
                           ++ constantInto(d,X 17)
                           ++ instruction A.msub (R(X 16),R(X 30),R(X 17),R(X 16))
                           ++ instruction A.cmp (R(X 16),R(X 17))
                           ++ instruction A.sub (R(X 30),R(X 16),R(X 17))
                           ++ instruction A.csel (R(X 16),R(X 30),R(X 16),C HS)
                       val encode =
                         if tag then instruction A.lsl (R(X 16),R(X 16),I 1)
                           ++ instruction A.orr (R(X 16),R(X 16),I 1)
                         else (fn c => c)
                     in SOME(decode ++ calculate ++ encode ++ writeInto fsz dst (X 16))
                     end
               | NONE => NONE)
        | _ => NONE
    end

  (* Build statements right-to-left onto an explicit code suffix. Function
   * context is set by topInto and remains fixed throughout this traversal.
   * Fresh labels and metadata may be registered in a different order, but
   * each label is bound before emission and its frame association stays paired. *)
  fun stmtsInto fsz live statements code = #1(stmtsLiveInto fsz live statements code)
  and stmtsLiveInto fsz live statements code =
    let
      (* Finite regions have fixed frame offsets and no entry or exit code.
       * Keep their scopes when emitting region-profile descriptors. *)
      val profiling = sampledProfile()
      fun reverse (LS.SCOPE {scope,...},acc) = foldl reverse acc scope
        | reverse (ls as LS.LETREGION {rhos,body},acc) =
            if not profiling andalso List.all (fn ((_,LS.WORDS _),_) => true | _ => false) rhos
            then foldl reverse acc body else ls::acc
        | reverse (ls,acc) = ls::acc
      fun emitRaw mode (LS.PRIM p) code = primitiveInto fsz mode p code
        | emitRaw _ _ _ = unsupported "raw byte-index primitive"
      fun emit [] state = state
        | emit (ls::rest) (code,live) =
            (case shiftAddPair live ls rest of
                 SOME (producer,middle,rest,generate) =>
                   let
                     val (code,live) = foldr (fn (ls,(code,live)) => stmtLiveInto fsz live ls code)
                                            (generate code,liveStmt ls live) middle
                   in emit rest (code,liveStmt producer live)
                   end
               | NONE => (case rawIndexPair live ls rest of
                 NONE =>
                   (case (ls,rest) of
                        (LS.CCALL{name,args,rhos_for_result=[],res},_) =>
                          (case constantWordModulo fsz name args res rest of
                               SOME generate => emit rest (generate code,liveStmt ls live)
                             | NONE => emit rest (stmtLiveInto fsz live ls code))
                      | (LS.FUNCALL _,LS.ASSIGN {pat=SS.PHREG_ATY (reg as X _),
                                                bind=LS.ATOM {aty}} :: _) =>
                          let val initial = Option.map (fn value => (reg,value)) (machineConstant aty)
                          in emit rest (stmtInto fsz live initial ls code,liveStmt ls live)
                          end
                      | _ => emit rest (stmtLiveInto fsz live ls code))
               | SOME (producer,middle,rest) =>
                   let
                     val code = emitRaw RawIndex ls code
                     val live = liveStmt ls live
                     val (code,live) = foldr (fn (ls,(code,live)) => stmtLiveInto fsz live ls code)
                                            (code,live) middle
                   in
                     emit rest (emitRaw RawByte producer code,liveStmt producer live)
                   end))
    in emit (foldl reverse [] statements) (code,live)
    end
  and stmtLiveInto fsz live ls code =
    case ls of
      LS.SCOPE {scope,...} =>
        stmtsLiveInto fsz live scope code
    | LS.LETREGION {rhos,body} =>
        let
          fun release (((_,sz),_),code) =
            case sz of
              LS.INF => regionCallInto live fsz "deallocateRegion" [SS.PHREG_ATY(X 28)] code
            | LS.WORDS _ => code
          val code = foldr release code (rev rhos)
          val previousRegions = !rpRegions
          val () = rpRegions := rhos @ previousRegions
          val (code,entryLive) = stmtsLiveInto fsz live body code
          val () = rpRegions := previousRegions
          fun enter (((place,sz),off),code) =
            case sz of
              LS.INF => regionCallInto entryLive fsz (regionAllocator place)
                [SS.PHREG_ATY(X 28),SS.REG_F_ATY off,integer(regionPolicy false place)]
                (if allocationProfile() then bindAllocationInto fsz (SS.REG_F_ATY off) (allocationBinding place) code else code)
            | LS.WORDS _ => code
        in
          (foldr enter code rhos,entryLive)
        end
    | _ => (stmtInto fsz live NONE ls code,liveStmt ls live)
  and stmtInto fsz live initial ls code =
    case ls of
      LS.ASSIGN {pat = SS.FLOW_VAR_ATY(_,t,f),bind = LS.CON0{con,...}} =>
        A.b (L(LocalLab(if Con.eq(con,Con.con_TRUE) then t else f))) :: code
    | LS.ASSIGN {pat,bind = LS.ATOM{aty}} => assignInto fsz aty pat code
    | LS.ASSIGN {pat,bind = LS.LOAD l} =>
        (addressInto(DatLab l,X 16)
           ++ loadInto(X 16,0,X 16)
           ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.STORE(aty,l)} =>
        (dataLabel l;
          (readInto fsz aty (X 16)
            ++ addressInto(DatLab l,X 17)
            ++ storeInto(X 16,X 17,0)
            ++ constantInto(1,X 16)
            ++ writeInto fsz pat (X 16)) code)
    | LS.ASSIGN {pat,bind = LS.REAL value} =>
        (addressInto(realData value,X 16)
           ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.F64 value} =>
        (addressInto(static [Directive(Double (String.translate(fn #"~" => "-" | c => String.str c) value))],X 16)
           ++ loadInto(X 16,0,D 30)
           ++ writeInto fsz pat (D 30)) code
    | LS.ASSIGN {pat,bind = LS.STRING value} =>
        (addressInto(stringData value,X 16)
           ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.RECORD{elems = [],...}} =>
        (constantInto(1,X 16)
           ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.BLOCKF64{elems = [],...}} =>
        (constantInto(1,X 16)
           ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.BLOCKF64{elems,alloc,tag}} =>
        recordInto fsz pat alloc [Constant(IntInf.fromInt(Word.toInt tag))] elems code
    | LS.ASSIGN {pat,bind = LS.SCRATCHMEM{bytes,alloc,tag}} =>
        if bytes = 0 then
          (constantInto(1,X 16)
            ++ writeInto fsz pat (X 16)) code
        else
          (allocateInto fsz alloc (1+(bytes+7) div 8)
            ++ constantInto(IntInf.fromInt(Word.toInt tag),X 17)
            ++ storeInto(X 17,X 16,0)
            ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.RECORD{elems,alloc,tag,maybeuntag}} =>
        recordWithUntagInto maybeuntag fsz pat alloc (header tag []) elems code
    | LS.ASSIGN {pat,bind = LS.CLOS_RECORD{label,elems = elems as (_,_,rhos),alloc,f64_vars}} =>
        recordInto fsz pat alloc (header(BackendInfo.tag_clos(false,1+length(LS.smash_free elems),1+length rhos+f64_vars)) [Address(MLFunLab label)]) (LS.smash_free elems) code
    | LS.ASSIGN {pat,bind = LS.SCLOS_RECORD{elems = elems as (_,_,rhos),alloc,f64_vars}} =>
        recordInto fsz pat alloc (header(BackendInfo.tag_sclos(false,length(LS.smash_free elems),length rhos+f64_vars)) []) (LS.smash_free elems) code
    | LS.ASSIGN {pat,bind = LS.SELECT(i,a)} =>
        selectInto fsz a (8*i+payload()) pat code
    | LS.ASSIGN {pat,bind = LS.DEREF {index=index,aty}} =>
        selectInto fsz aty (8*index+payload()) pat code
    | LS.ASSIGN {pat,bind = LS.REF(alloc,a)} =>
        recordWithUntagInto true fsz pat alloc (header(BackendInfo.tag_ref false) []) [a] code
    | LS.ASSIGN {pat,bind = LS.ASSIGNREF(index,_,a,rhs)} =>
        ((if preservesAddress fsz rhs then
             readInto fsz a (X 17) ++ readInto fsz rhs (X 16)
           else stackInto(true,16)
             ++ readInto (fsz+2) a (X 16)
             ++ storeInto(X 16,SP,0)
             ++ readInto (fsz+2) rhs (X 16)
             ++ loadInto(SP,0,X 17)
             ++ stackInto(false,16))
           ++ storeInto(X 16,X 17,8*index+payload())
           ++ constantInto(1,X 16)
           ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.PASS_PTR_TO_MEM(alloc,n,untag)} =>
        (allocateInRegionInto fsz alloc
            (if untag andalso tagged() andalso not(tagPairs()) then n-1 else n)
            (untag andalso tagged() andalso not(tagPairs()))
          ++ writeInto fsz pat (X 16)) code
    | LS.ASSIGN {pat,bind = LS.PASS_PTR_TO_RHO{sma}} =>
        let
          val (a,mode) = regionArg sma
          val (dst,finish) = destinationInto fsz pat (X 16)
          (* SAT forwards the handle unchanged, often in the same register. *)
          val code = finish code
        in
          case mode of
              1 => readInto fsz a dst code
            | _ =>
              let val (src,prepare) = operandInto fsz a (X 16)
                  val setMode = if mode = 0 then A.and_ (R(dst),R(src),I(~3))
                                else A.orr (R(dst),R(src),I(2))
              in prepare (setMode :: code)
              end
        end
    | LS.ASSIGN {pat,bind = LS.CON0{con,con_kind,aux_regions,alloc}} =>
        let
          fun reset () code =
            stmtsInto fsz live [LS.RESET_REGIONS{force = false,regions_for_resetting = aux_regions}] code
          fun value n code =
            let
              val code =
                (constantInto(n,X 16)
                 ++ writeInto fsz pat (X 16)) code
            in
              reset() code
            end
        in
          (case con_kind of
            LS.ENUM i =>
              value(IntInf.fromInt(if tagged() orelse Con.eq(con,Con.con_TRUE) orelse Con.eq(con,Con.con_FALSE) then 2*i+1 else i)) code
            | LS.UNBOXED i =>
              value(IntInf.fromInt(4*i+3)) code
            | LS.UNBOXED_HIGH i =>
              value(IntInf.fromInt i * 281474976710656 + (if tagged() then 1 else 0)) code
            | LS.BOXED i =>
              let
                val code =
                  recordInto fsz pat alloc [Constant(IntInf.fromInt(Word.toInt(BackendInfo.tag_con0(false,i))))] [] code
              in
                reset() code
              end)
        end
    | LS.ASSIGN {pat,bind = LS.CON1{con_kind,alloc,arg,...}} =>
        (case con_kind of
          LS.BOXED i =>
            recordInto fsz pat alloc
                       [Constant(IntInf.fromInt(Word.toInt(BackendInfo.tag_con1(false,i))))] [arg] code
          | LS.UNBOXED i =>
            (readInto fsz arg (X 16)
              ++ constantInto(IntInf.fromInt i,X 17)
              ++ instruction A.orr (R(X 16),R(X 16),R(X 17))
              ++ writeInto fsz pat (X 16)) code
          | LS.UNBOXED_HIGH i =>
            (readInto fsz arg (X 16)
              ++ constantInto(IntInf.fromInt i*281474976710656,X 17)
              ++ instruction A.orr (R(X 16),R(X 16),R(X 17))
              ++ writeInto fsz pat (X 16)) code
          | _ => unsupported "unary enumeration")
    | LS.ASSIGN {pat,bind = LS.DECON{con_kind,con_aty,...}} =>
        (case con_kind of
           LS.BOXED _ => selectInto fsz con_aty 8 pat code
         | LS.UNBOXED 0 => assignInto fsz con_aty pat code
         | _ =>
             (readInto fsz con_aty (X 16)
              ++ (case con_kind of
                    LS.UNBOXED _ => instruction A.and_ (R(X 16),R(X 16),I(~4))
                  | LS.UNBOXED_HIGH _ => instruction A.and_ (R(X 16),R(X 16),I(0xffffffffffff))
                  | _ => unsupported "enumeration deconstruction")
              ++ writeInto fsz pat (X 16)) code)
    | LS.HANDLE {default,handl = (handl,closure),handl_return = (returned,result,bv),offset} =>
        let
          val returnLab = localFresh()
          val join = localFresh()
          val off = slot fsz offset
          val previous = !conservativeRegionCalls
          val previousHandler = !insideHandler
          val () = insideHandler := true
          val () = conservativeRegionCalls := (previous orelse
                     not(null(handlerIncoming returned result live)))
          val closureLive = unionRegs(atyRegs closure,liveStmts default live)
          val code = (stmtsInto fsz closureLive handl
           ++ addressInto (returnLab,X 16)
           ++ storeInto (X 16,SP,off)
           ++ readInto fsz closure (X 16)
           ++ storeInto (X 16,SP,off+8)
           ++ loadInto (X 28,8,X 16)
           ++ storeInto (X 16,SP,off+16)
           ++ moveInto (SP,X 16)
           (* The saved SP is 16-aligned. Preserve the GC-deferral policy
            * in bit zero for nonlocal exits across protected C calls. *)
           ++ (if timeProfile() andalso gc() then
                 addressInto(NameLab "disable_gc",X 17)
                 ++ loadInto(X 17,0,X 17)
                 ++ instruction A.and_ (R(X 17),R(X 17),I(1))
                 ++ instruction A.orr (R(X 16),R(X 16),R(X 17))
               else fn c => c)
           ++ storeInto (X 16,SP,off+24)
           ++ storeInto (X 29,SP,off+32)
           ++ loadInto (X 28,0,X 16)
           ++ storeInto (X 16,SP,off+40)
           ++ addOffsetInto (SP,off,X 16)
           ++ storeInto (X 16,X 28,8)
           ++ stmtsInto fsz live default
           ++ loadInto (SP,off+16,X 16)
           ++ storeInto (X 16,X 28,8)
           ++ instruction A.b (L(join))
           ++ rpContinuationInto returnLab 1 bv
           ++ writeInto fsz result (X 0)
           ++ stmtsInto fsz live returned
           ++ one (Label join)) code
          val () = conservativeRegionCalls := previous
          val () = insideHandler := previousHandler
        in code
        end
    | LS.RAISE {arg,...} =>
        (argumentsInto fsz [SS.PHREG_ATY(X 28),arg]
           ++ instruction A.b (L(NameLab "raise_exn"))) code
    | LS.FLUSH (aty,off) =>
        (readInto fsz aty (X 16)
           ++ storeInto(X 16,SP,slot fsz off)) code
    | LS.FETCH (aty,off) =>
        (loadInto(SP,slot fsz off,X 16)
           ++ writeInto fsz aty (X 16)) code
    | LS.PRIM p =>
        primitiveInto fsz TaggedOperands p code
    | LS.CCALL {name = "spawnone",args = [arg],rhos_for_result = [],res = [res]} =>
        let
          val () = unitMaySpawn := true
          val () = if parallel() then () else unsupported "spawnone without -par"
          val entry = localFresh()
                      (* thread_init returns ThreadInfo*. Its leading fields are the
                       * closure and context, checked by Runtime/Layout.c. *)
          val () = addStatic
            (
              let
                val pc = localFresh()
                val call = if sampledProfile() then
                    addressInto(pc,X 30) ++ instruction A.br (R(X 17))
                    ++ one (Directive(Align 3))
                    ++ one (Directive(Quad ["-1","0x52504d34"])) ++ one (Label pc)
                  else instruction A.blr (R(X 17))
                val code = (call
                   ++ instruction A.bl (L(NameLab "thread_exit"))
                   ++ instruction A.brk (I(0))) []
              in
                (one (Directive(Text))
                 ++ one (Directive(Align 2))
                 ++ one (Label entry)
                 ++ saveCInto()
                 ++ instruction A.bl (L(NameLab "thread_init"))
                 ++ addOffsetInto(X 0,8,X 28)
                 ++ loadInto(X 0,0,X 0)
                 ++ loadInto(X 0,0,X 17)
                 ++ constantInto(1,X 1)
                 ++ stackInto(true,16)) code
              end)
        in
          (stackInto(true,16)
           ++ readInto (fsz+2) arg (X 16)
           ++ storeInto(X 16,SP,0)
           ++ addressInto(entry,X 0)
           ++ loadInto(SP,0,X 1)
           ++ instruction A.bl (L(NameLab "thread_create"))
           ++ stackInto(false,16)
           ++ writeInto fsz res (X 0)) code
        end
    (* Keep the CCALL clobber contract, but compare in place without a C call.
     * Read both inputs before assigning ABI registers, allowing swapped inputs.
     * Only the string payload is read; empty strings never enter the loop. *)
    | LS.CCALL {name = "equalStringML",args = [left,right],rhos_for_result = [],res = [d]} =>
        let
          val yes = localFresh()
          val no = localFresh()
          val loop = localFresh()
          val done = localFresh()
        in
          (readInto fsz left (X 16) ++ readInto fsz right (X 17)
           ++ moveInto(X 16,X 0) ++ moveInto(X 17,X 1)
           ++ instruction A.cmp (R(X 0),R(X 1))
           ++ instruction (branch EQ) (L yes)
           ++ loadInto(X 0,0,X 2) ++ loadInto(X 1,0,X 3)
           ++ instruction A.lsr (R(X 2),R(X 2),I 6)
           ++ instruction A.lsr (R(X 3),R(X 3),I 6)
           ++ instruction A.cmp (R(X 2),R(X 3))
           ++ instruction (branch NE) (L no)
           ++ instruction A.cbz (R(X 2),L yes)
           ++ one(Label loop)
           ++ instruction A.ldrb (R(W 3),M(X 0,8))
           ++ instruction A.ldrb (R(W 4),M(X 1,8))
           ++ instruction A.cmp (R(X 3),R(X 4))
           ++ instruction (branch NE) (L no)
           ++ instruction A.add (R(X 0),R(X 0),I 1)
           ++ instruction A.add (R(X 1),R(X 1),I 1)
           ++ instruction A.sub (R(X 2),R(X 2),I 1)
           ++ instruction A.cbnz (R(X 2),L loop)
           ++ one(Label yes) ++ constantInto(IntInf.fromInt BackendInfo.ml_true,X 0)
           ++ instruction A.b (L done)
           ++ one(Label no) ++ constantInto(IntInf.fromInt BackendInfo.ml_false,X 0)
           ++ one(Label done) ++ writeInto fsz d (X 0)) code
        end
    | LS.CCALL {name,args,rhos_for_result,res} =>
        if sampledProfile() andalso name = "thread_get" then
          let val lab = rpCurrentMap()
          in
            (addressInto(lab,X 17)
             ++ internalCallInto fsz "mlkit_rp_wait_enter"
                [SS.PHREG_ATY(X 28),SS.REG_F_ATY(fsz-1),SS.PHREG_ATY(X 17)]
             ++ runtimeCallInto fsz name (rhos_for_result @ args)
             ++ internalCallInto fsz "mlkit_rp_wait_leave" [SS.PHREG_ATY(X 28)]
             ++ resultsInto fsz res) code
          end
        else if sampledProfile() andalso
           List.exists (fn n => n = name) ["mlkit_rp_start","mlkit_rp_pause","mlkit_rp_sample"] then
          let
            val lab = rpCurrentMap()
            val opno = if name = "mlkit_rp_start" then 0 else if name = "mlkit_rp_pause" then 1 else 2
          in
            (addressInto(lab,X 17)
             ++ runtimeCallInto fsz "mlkit_rp_capture"
               [SS.PHREG_ATY(X 28),SS.REG_F_ATY(fsz-1),SS.PHREG_ATY(X 17),integer opno]
             ++ resultsInto fsz res) code
          end
        else if length res > 1 then unsupported "multiple C results"
        else (foreignSiteCallInto fsz name (rhos_for_result @ args) ++ resultsInto fsz res) code
    | LS.CCALL_AUTO c =>
        autoCallInto fsz c code
    | LS.EXPORT{name,clos_lab,arg = (aty,ft1,ft2)} =>
        let
          val () = if ft1 = LS.Int andalso ft2 = LS.Int then () else unsupported "export other than int -> int"
          val returnLab = localFresh()
          val ctx = DatLab(AddressLabels.new_named "arm64_export_ctx")
          val textValue = stringData name
          val () = dataLabel clos_lab
          val () = addStatic
            (
              let
                val code = A.ret ::
                  []
                val code =
                  (addressInto(DatLab clos_lab,X 0)
                   ++ loadInto(X 0,0,X 0)
                   ++ loadInto(X 0,payload(),X 17)
                   ++ stackInto(true,16)
                   (* Collection is deferred across this bridge, so no GC
                    * descriptor is needed. Match the callee's ML return kind
                    * without disturbing the enclosing native call/return. *)
                   ++ callInto (Indirect (SS.PHREG_ATY(X 17))) returnLab
                   ++ (if sampledProfile() then
                         one (Directive(Align 3)) ++ one (Directive(Quad ["-2"]))
                         ++ one (Directive(Quad ["0x52504d34"])) else fn code => code)
                   ++ one (Label returnLab)
                   ++ resumeGCInto()
                   ++ timeRestoreInto 0
                   ++ (if timeProfile() then stackInto(false,16) else fn c => c)
                   ++ restoreCInto()) code
                val code = if parallel() then
                    (moveInto(X 0,X 19)
                      ++ instruction A.bl (L(NameLab "thread_info"))
                      ++ addOffsetInto(X 0,8,X 28)
                      ++ moveInto(X 19,X 1)) code
                  else
                    (moveInto(X 0,X 1)
                      ++ addressInto(ctx,X 16)
                      ++ loadInto(X 16,0,X 28)) code
              in
                (one (Directive(Data))
                 ++ one (Directive(Align 3))
                 ++ one (Label ctx)
                 ++ one (Directive(Quad ["0"]))
                 ++ functionInto(NameLab name)
                 ++ saveCInto()
                 ++ (if timeProfile() then stackInto(true,16) else fn c => c)
                 ++ timeSaveInto 0 NONE
                 ++ deferGCInto()) code
              end)
        in
          (readInto fsz aty (X 16)
           ++ addressInto(DatLab clos_lab,X 17)
           ++ storeInto(X 16,X 17,0)
           ++ addressInto(ctx,X 17)
           ++ storeInto(X 28,X 17,0)
           ++ addressInto(textValue,X 16)
           ++ addressInto(NameLab name,X 17)
           ++ internalCallInto fsz "sml_regCfuns" [SS.PHREG_ATY(X 16),SS.PHREG_ATY(X 17)]) code
        end
    | LS.FUNCALL {opr,args,reg_args,fargs,clos,res,bv} =>
        (case List.find (fn (lab,_) => AddressLabels.eq(lab,opr)) (!localLoops) of
             NONE =>
               mlcallInto false fsz (Direct opr)
                 {args = args,reg_args = reg_args,fargs = fargs,clos = clos,res = res,bv = bv} code
           | SOME (_,body) =>
               let val loop = localFresh()
                   val savedLoop = !currentLoop
                   val savedResults = !currentResults
                   val () = currentLoop := SOME(opr,loop)
                   val () = currentResults := 0
                   val loopBody = stmtsInto 0 [X 0] body []
                   val scratch = !hoistScratchAvailable
                   fun remember a = (if hoistScratch a then hoistScratchAvailable := false else (); a)
                   val _ = if scratch then ignore (LS.map_lss remember (fn x => x) (fn x => x) body) else ()
                   val code = rotateLoop loop initial loopBody @ mlResultsInto fsz res code
                   val () = hoistScratchAvailable := scratch
                   val () = currentLoop := savedLoop
                   val () = currentResults := savedResults
               in code
               end)
    | LS.JMP {opr,args,reg_args,fargs,clos,res,bv} =>
        mlcallInto true fsz (Direct opr) {args = args,reg_args = reg_args,fargs = fargs,clos = clos,res = res,bv = bv} code
    | LS.FNCALL {opr,args,clos,res,bv} =>
        mlcallInto false fsz (Indirect opr) {args = args,reg_args = [],fargs = [],clos = clos,res = res,bv = bv} code
    | LS.FNJMP {opr,args,clos,res,bv} =>
        mlcallInto true fsz (Indirect opr) {args = args,reg_args = [],fargs = [],clos = clos,res = res,bv = bv} code
    | LS.SWITCH_I {switch = LS.SWITCH(SS.FLOW_VAR_ATY(_,t,f),[(v,yes)],no),...} =>
        if v = IntInf.fromInt BackendInfo.ml_true then flowInto fsz live (t,f,yes,no) code
        else flowInto fsz live (f,t,yes,no) code
    | LS.SWITCH_C (LS.SWITCH(SS.FLOW_VAR_ATY(_,t,f),[((c,_),yes)],no)) =>
        if Con.eq(c,Con.con_TRUE) then flowInto fsz live (t,f,yes,no) code
        else flowInto fsz live (f,t,yes,no) code
    | LS.SWITCH_C (LS.SWITCH(a,[],default)) =>
        stmtsInto fsz live default code
    | LS.SWITCH_C (sw as LS.SWITCH(a,[((con,LS.UNBOXED _),yes)],no)) =>
        (* Valid list values have low bits 00 (CONS) or 11 (NIL).
         * The constructor identity, not just its numeric tag, proves this. *)
        if Con.eq(con,Con.con_NIL) orelse Con.eq(con,Con.con_CONS) then
          let val (src,load) = operandInto fsz a (X 16)
              val otherwise = localFresh()
              val done = localFresh()
              val branch = if Con.eq(con,Con.con_CONS) then A.tbnz else A.tbz
          in
            (load ++ instruction branch (R(src),I(0),L(otherwise))
             ++ stmtsInto fsz live yes ++ instruction A.b (L(done))
             ++ one(Label otherwise) ++ stmtsInto fsz live no
             ++ one(Label done)) code
          end
        else constructorSwitchInto fsz live sw code
    | LS.SWITCH_C sw => constructorSwitchInto fsz live sw code
    | LS.SWITCH_W {switch = LS.SWITCH(a,cases,default),precision = 63} =>
        switchCodeInto fsz live (LS.SWITCH(a,map(fn(n,rhs) => (2*n+1,rhs)) cases,default)) code
    | LS.SWITCH_I {switch = LS.SWITCH(a,cases,default),precision = 63} =>
        switchCodeInto fsz live (LS.SWITCH(a,map(fn(n,rhs) => (2*n+1,rhs)) cases,default)) code
    | LS.SWITCH_W {switch,precision} =>
        numericSwitchInto fsz live false precision switch code
    | LS.SWITCH_I {switch,precision} =>
        numericSwitchInto fsz live true precision switch code
    | LS.RESET_REGIONS {regions_for_resetting,force} =>
        foldr (fn (LS.IGNORE,code) => code
                | (sma,code) => resetRegionInto fsz force sma code) code regions_for_resetting
    | _ => unsupported (LS.pr_line_stmt SS.pr_sty SS.pr_offset SS.pr_aty true ls)
  and constructorSwitchInto fsz live
        (LS.SWITCH(a,cases as ((con,kind),_)::_,default)) code =
        let
          (* Constructor selectors are already encoded by closure conversion. *)
          fun tag k = IntInf.fromInt
            (case k of LS.ENUM i => i | LS.UNBOXED i => i
                     | LS.UNBOXED_HIGH i => i | LS.BOXED i => i)
          val (src,load) = operandInto fsz a (X 16)
          val selector = case kind of LS.ENUM _ => src | _ => X 16
          val code = switchCodeInto fsz live
            (LS.SWITCH(SS.PHREG_ATY selector,map (fn ((_,k),body) => (tag k,body)) cases,default)) code
          val code = case kind of
              LS.ENUM _ => code
            | LS.BOXED _ => loadInto (src,0,X 16) code
            | LS.UNBOXED_HIGH _ => A.lsr (R(X 16),R(src),I(48)) :: code
            | LS.UNBOXED _ =>
                if Con.eq(con,Con.con_NIL) orelse Con.eq(con,Con.con_CONS) then
                  instruction A.and_ (R(X 16),R(src),I(3)) code
                else (instruction A.and_ (R(X 17),R(src),I(3))
               ++ instruction A.cmp (R(X 17),I(3))
               ++ instruction A.csel (R(X 16),R(src),R(X 17),C EQ)) code
        in
          load code
        end
    | constructorSwitchInto _ _ _ _ = unsupported "empty constructor switch"
  and numericSwitchInto fsz live signed precision (LS.SWITCH(a,cases,default)) code =
    let
      val tag = precision = 31 orelse precision = 63 orelse ((precision = 8 orelse precision = 32) andalso tagged())
      val box = tagged() andalso precision = 64
      fun value n =
        let val n = if precision = 32 then IntInf.mod(n,4294967296) else n
        in if tag then 2*n+1 else n
        end
      val (src,load) = operandInto fsz a (X 16)
      val narrow = precision = 31 orelse (precision = 32 andalso not(tagged()))
      val selector = if box orelse narrow then X 16 else src
      val code = switchCodeInto fsz live
        (LS.SWITCH(SS.PHREG_ATY selector,map (fn (n,rhs) => (value n,rhs)) cases,default)) code
      (* Int31 values from packed tables have only their encoded low 32 bits.
       * Normalise into scratch storage without modifying an allocated source. *)
      val code = if narrow then
          let val input = if box then X 16 else src
              val low = case input of X n => W n | _ => unsupported "numeric switch register"
          in (if signed andalso precision <> 32 then A.sxtw else A.uxtw) (R(X 16),R low) :: code
          end
        else code
      val code = if box then loadInto (src,8,X 16) code else code
    in
      load code
    end
  and flowInto fsz live (t,f,yes,no) code =
    let
      val done = localFresh()
    in
      (one (Label(LocalLab t))
       ++ stmtsInto fsz live yes
       ++ instruction A.b (L(done))
       ++ one (Label(LocalLab f))
       ++ stmtsInto fsz live no
       ++ one (Label done)) code
    end
  and switchCodeInto fsz live (LS.SWITCH(a,cases,default)) code =
    let
      (* Order every selector by its signed 64-bit machine representation.
       * This also handles Word64 and tagged Word63 cases across the sign bit. *)
      val modulus = IntInf.pow(2,64)
      val sign = IntInf.pow(2,63)
      fun machineValue n =
        let val n = IntInf.mod(n,modulus)
        in if n >= sign then n-modulus else n
        end
      val cases = map (fn (v,body) => (machineValue v,body)) cases
      val (src,load) = operandInto fsz a (X 16)
      fun compare branch (lab,value,code) =
        (compareConstantInto src value
           ++ instruction branch (L(lab))) code
      fun label (lab,code) = Label lab :: code
      fun jump (lab,code) = instruction A.b (L(lab)) code
      fun compile (body,code) = stmtsInto fsz live body code
      fun header (lab,start,_,code) =
        (* Bounds have already been checked by JumpTables. Entries are signed
         * offsets from the table, so linked and REPL code need no data fixups. *)
        (constantInto (start,X 17)
           ++ instruction A.sub (R(X 16),R(src),R(X 17))
           ++ addressInto (lab,X 17)
           ++ instruction A.ldr (R(X 16),Indexed(X 17,X 16,LSL,3))
           ++ instruction A.add (R(X 16),R(X 17),R(X 16))
           ++ instruction A.br (R(X 16))
           ++ one (Directive(Align 3))) code
      fun entry (lab,table,code) =
        Directive(Quad [pr_lab lab ^ " - " ^ pr_lab table]) :: code
      val code = JumpTables.binary_search_new
        (cases,default,fn (_,code) => code,fn _ => localFresh(),
         compare A.b_ne,compare A.b_lt,compare A.b_gt,compile,label,jump,
         fn (a,rhs) => IntInf.abs(a-rhs),header,entry,
         fn (a,rhs) => eq_lab(a,rhs),fn _ => NONE,code)
    in
      load code
    end

  val unitGCStub : A.lab option ref = ref NONE
  (* x16 points at [mask,skipped,results,args] metadata; BL supplies the
   * stub continuation in x30. The incoming ML return PC is already in the
   * function header and the root walker continues to read it there. *)
  fun gcStubInto lab code =
    let
      val finish = localFresh()
      val name = stringData("<gc-stub>" ^ pr_lab lab)
      val () = codeRanges := [pr_lab lab,pr_lab finish,pr_lab(!rpUnit),
                             pr_lab name,pr_lab(!rpSource),pr_lab(!allocationIR)] :: !codeRanges
      val code = Label finish :: code
      val registers = List.filter (fn n => n<>18) (List.tabulate(31,fn i => i))
      val floats = List.tabulate(8,fn i => i)
      val code = (stackInto (false,352) ++ (one A.ret)) code
      val code = foldr (fn (n,code) => loadInto (SP,8*(31-n),X n) code) code registers
      val code = foldr (fn (i,code) => loadInto (SP,8*(39-i),D i) code) code floats
      val code = (loadInto (X 16,0,X 2)
         ++ moveInto (X 28,X 0)
         ++ moveInto (SP,X 1)
         ++ instruction A.bl (L(NameLab "gc"))) code
      val code = foldr (fn (i,code) =>
        (loadInto (X 16,8*(i+1),X 17)
         ++ storeInto (X 17,SP,320+8*i)) code) code [0,1,2]
      val code = (addOffsetInto (SP,352,X 17)
         ++ storeInto (X 17,SP,0)
         ++ storeInto (X 17,SP,344)
         ++ constantInto (0,X 17)
         ++ storeInto (X 17,SP,104)) code
      val code = foldr (fn (i,code) => storeInto (D i,SP,8*(39-i)) code) code floats
      val code = foldr (fn (n,code) => storeInto (X n,SP,8*(31-n)) code) code registers
    in
      (one (Directive(Text)) ++ one (Directive(Align 2))
       ++ one (Label lab) ++ stackInto (true,352)) code
    end
  fun entryGCInto cc code =
    if not(gc()) then code
    else
      let
        val done = localFresh()
        val stub = case !unitGCStub of
            SOME l => l
          | NONE =>
              let val l = localFresh()
                  val () = unitGCStub := SOME l
                  val () = addStatic (gcStubInto l [])
              in l
              end
        val ac = CallConv.get_ccf_size cc
        val rc = CallConv.get_rcf_size cc
        val skip = length(CallConv.get_spilled_region_and_float_args cc)
        val mask = foldl (fn (lv,w) =>
          case A.RI.lv_to_reg lv of
            X n => Word32.orb(w,Word32.<<(0w1,Word.fromInt n))
          | _ => w) 0w0 (CallConv.get_register_args_excluding_region_and_float_args cc)
        val metadata = localFresh()
        val () = addStatic
          [Directive(Data),Directive(Align 3),Label metadata,
           Directive(Quad ["0x" ^ Word32.fmt StringCvt.HEX mask]),
           Directive(Quad [Int.toString skip]),
           Directive(Quad [Int.toString rc]),
           Directive(Quad [Int.toString ac])]
        val code = (addressInto (NameLab "disable_gc",X 16)
           ++ loadInto (X 16,0,X 16)
           ++ instruction A.cbnz (R(X 16),L(done))
           ++ addressInto (metadata,X 16)
           ++ instruction A.bl (L(stub))
           ++ one (Label done)) code
      in
        if extra_gc_checks() then code
        else (addressInto (NameLab "time_to_gc",X 16)
           ++ loadInto (X 16,0,X 16)
           ++ instruction A.cbz (R(X 16),L(done))) code
      end
  (* Match the IR, not an assembly pattern: every operand must already be
   * in its incoming argument register, with identical argument/result shapes.
   * The unused local frame can then be omitted along with its header saves. *)
  fun identityTail cc statements =
    let
      val incoming = CallConv.decompose_cc cc
      fun sameLength (xs,ys) = length xs = length ys
      fun find [LS.SCOPE {scope,...}] = find scope
        | find [LS.LETREGION {rhos,body}] =
            if List.all (fn ((_,LS.WORDS _),_) => true | _ => false) rhos
            then find body else NONE
        | find [LS.JMP {opr,args,reg_args,fargs,clos,res,...}] =
            let val gp = (case clos of NONE => [] | SOME a => [a]) @ args @ reg_args
            in
              if CallConv.get_ccf_size cc = 0 andalso length gp <= 8 andalso length fargs <= 8
                 andalso sameLength(args,#args incoming)
                 andalso sameLength(reg_args,#reg_args incoming)
                 andalso sameLength(fargs,#fargs incoming)
                 andalso Option.isSome clos = Option.isSome(#clos incoming)
                 andalso sameLength(res,#res incoming) andalso length res <= 3
                 andalso registersPlaced (map X AbiArm64.mlArgumentGPRs) gp
                 andalso registersPlaced (map D AbiArm64.mlArgumentFPRs) fargs
                 andalso registersPlaced (map X AbiArm64.mlResultGPRs) res
              then SOME opr else NONE
            end
        | find _ = NONE
    in find statements
    end
  (* A self-tail jump can re-enter the body with the same fixed layout.
   * Finite regions are stack slots; infinite regions and handlers have
   * dynamic lifetimes and keep the normal tail-call path. *)
  fun loopStatements self statements = List.all (loopStatement self) statements
  and loopStatement (self as (label,recursive)) ls =
    case ls of
      LS.SCOPE {scope,...} => loopStatements self scope
    | LS.LETREGION {rhos,body} =>
        List.all (fn ((_,LS.WORDS _),_) => true | _ => false) rhos
        andalso loopStatements self body
    | LS.SWITCH_I {switch,...} => loopSwitch self (switchParts switch)
    | LS.SWITCH_W {switch,...} => loopSwitch self (switchParts switch)
    | LS.SWITCH_C switch => loopSwitch self (switchParts switch)
    | LS.ASSIGN _ => true
    | LS.PRIM _ => true
    | LS.FLUSH _ => true
    | LS.FETCH _ => true
    | LS.FUNCALL _ => true
    | LS.FNCALL _ => true
    | LS.CCALL _ => true
    | LS.CCALL_AUTO _ => true
    | LS.JMP {opr,...} => (if AddressLabels.eq(opr,label) then recursive := true else (); true)
    | LS.RAISE _ => true
    | _ => false
  and loopSwitch self (_,cases,default) =
    loopStatements self default andalso List.all (loopStatements self) cases
  (* Delay private spill-slot writes until their value is needed or its source
   * register changes. At a small branch, copy a short continuation into each
   * arm so a call-free path can read the original register/record directly.
   * This is only used for no-GC loops without addressable frame objects: GC
   * maps and aliases of stack slots must never observe an uncommitted write. *)
  fun sinkLoopSpills fsz body =
    let
      val budget = ref 32
      fun flat [] = []
        | flat (LS.SCOPE {scope,...}::rest) = flat scope @ flat rest
        | flat (LS.LETREGION {rhos = [],body}::rest) = flat body @ flat rest
        | flat (ls::rest) = ls :: flat rest
      fun mentioned off statements =
        let val found = ref false
            fun visit a = (case a of SS.STACK_ATY n => if n = off then found := true else ()
                                  | _ => (); a)
            val _ = LS.map_lss visit (fn n => (if n = off then found := true else (); n)) (fn x => x) statements
        in !found
        end
      fun source bind = case bind of
          LS.ATOM {aty = SS.PHREG_ATY r} => SOME r
        | LS.SELECT(_,SS.PHREG_ATY r) => SOME r
        | _ => NONE
      fun lookup pending off = List.find (fn (n,_) => n = off) pending
      fun commit entries = map (fn (off,bind) => LS.ASSIGN {pat = SS.STACK_ATY off,bind = bind}) entries
      fun atom pending a = case a of
          SS.STACK_ATY off => (case lookup pending off of
              SOME(_,LS.ATOM {aty = rhsBind}) => rhsBind | _ => a)
        | _ => a
      fun simple pending bind = case bind of
          LS.ATOM {aty = a as SS.STACK_ATY off} =>
            (case lookup pending off of SOME(_,rhsBind) => rhsBind | NONE => LS.ATOM {aty = a})
        | LS.ATOM {aty = a} => LS.ATOM {aty = a}
        | LS.SELECT(i,a) => LS.SELECT(i,atom pending a)
        | LS.DEREF {index=index,aty} => LS.DEREF {index=index,aty = atom pending aty}
        | LS.DECON {con,con_kind,con_aty} => LS.DECON {con = con,con_kind = con_kind,con_aty = atom pending con_aty}
        | _ => bind
      fun pure bind = case bind of
          LS.ATOM {aty = SS.FLOW_VAR_ATY _} => false
        | LS.ATOM _ => true | LS.SELECT _ => true | LS.DEREF _ => true | LS.DECON _ => true
        | LS.RECORD {elems = [],...} => true
        | LS.BLOCKF64 {elems = [],...} => true
        | LS.CON0 {con_kind,aux_regions = [],alloc = LS.IGNORE,...} =>
            (case con_kind of LS.BOXED _ => false | _ => true)
        | _ => false
      fun short rest = length rest <= 4 andalso List.all
        (fn LS.ASSIGN {pat = SS.FLOW_VAR_ATY _,...} => false
          | LS.ASSIGN {bind,...} => pure bind | LS.JMP _ => true | _ => false) rest
      fun walk pending statements =
        case statements of
          [] => []
        | all as ls::rest =>
          let
            fun barrier () = commit (List.filter (fn (off,_) => mentioned off all) pending) @
              (ls :: walk [] rest)
            fun branch make (LS.SWITCH(a,cases,default)) =
              if (case a of SS.FLOW_VAR_ATY _ => true | _ => false) orelse
                 not(short rest) orelse length cases > 2 orelse !budget <= 0 then barrier()
              else
                let
                  val () = budget := !budget-1
                  val a = atom pending a
                  val needed = List.filter (fn (off,_) => SS.eq_aty(a,SS.STACK_ATY off)) pending
                  val pending = List.filter (fn (off,_) => not(SS.eq_aty(a,SS.STACK_ATY off))) pending
                in commit needed @ [make(LS.SWITCH(a,
                     map (fn (key,arm) => (key,walk pending (flat arm @ rest))) cases,
                     walk pending (flat default @ rest)))]
                end
          in
            case ls of
              LS.ASSIGN {pat,bind} =>
                if not(pure bind) orelse (case pat of SS.FLOW_VAR_ATY _ => true | _ => false) then barrier()
                else
                  let
                    val bind = simple pending bind
                    val rewritten = LS.ASSIGN {pat = pat,bind = bind}
                    val reads = List.filter (fn (off,_) => mentioned off [LS.ASSIGN {pat = SS.UNIT_ATY,bind = bind}]) pending
                    val pending = List.filter (fn (off,_) => not(List.exists (fn (n,_) => n = off) reads)) pending
                    val pending = List.filter (fn (off,_) => not(SS.eq_aty(pat,SS.STACK_ATY off))) pending
                    val (killed,kept) = List.partition
                      (fn (_,rhsBind) => case source rhsBind of SOME r => SS.eq_aty(pat,SS.PHREG_ATY r) | NONE => false) pending
                    val killed = List.filter (fn (off,_) => mentioned off rest) killed
                    val delayed = case (pat,source bind) of
                        (SS.STACK_ATY off,SOME (X n)) =>
                          if off >= 0 andalso off < fsz andalso n <> 16 andalso n <> 17 andalso
                             length kept < 8 then SOME(off,bind) else NONE
                      | _ => NONE
                  in
                    commit reads @ commit killed @
                    (case delayed of SOME entry => walk (kept @ [entry]) rest
                     | NONE => rewritten :: walk kept rest)
                  end
            | LS.SWITCH_C sw => branch LS.SWITCH_C sw
            | LS.SWITCH_I {switch,precision} =>
                branch (fn sw => LS.SWITCH_I {switch = sw,precision = precision}) switch
            | LS.SWITCH_W {switch,precision} =>
                branch (fn sw => LS.SWITCH_W {switch = sw,precision = precision}) switch
            | _ => barrier()
          end
    in walk [] (flat body)
    end
  fun topInto (l,cc,body) code =
    let
      val finish = if codeMetadata() then localFresh() else NameLab "unused_rp_function_end"
      val suffix = if codeMetadata() then Label finish :: code else code
      val () = if codeMetadata() then
        codeRanges := [pr_lab(MLFunLab l),pr_lab finish,pr_lab(!rpUnit),
                       pr_lab(!rpName(AddressLabels.pr_label l)),pr_lab(!rpSource),
                       pr_lab(!allocationIR)] :: !codeRanges
        else ()
      val () = allocationFunction := AddressLabels.pr_label l
      val ac = CallConv.get_ccf_size cc
      val () = currentArgs := ac
      val () = currentResults := CallConv.get_rcf_size cc
      val fsz = CallConv.get_frame_size cc
      val () = rpFrame := fsz
      val () = rpArgs := ac
      val () = rpRegions := []
      (* Return values remain live through a final region release. Stack
       * results are already stored; the three register result slots suffice. *)
      val results = first (length(CallConv.get_res_lvars cc)) [X 0,X 1,X 2]
      val () = functionRegs := results
      val () = hoistScratchAvailable := true
      val addressableFrame = ref false
      val spillSafe = ref true
      fun remember a =
        (functionRegs := unionRegs(atyRegs a,!functionRegs);
         (if hoistScratch a then hoistScratchAvailable := false else ());
         (case a of SS.PHREG_ATY (X n) => if n = 16 orelse n = 17 then spillSafe := false else ()
                  | _ => ());
         (case a of SS.REG_I_ATY _ => addressableFrame := true
                  | SS.REG_F_ATY _ => addressableFrame := true | _ => ()); a)
      val _ = LS.map_lss remember (fn x => x) (fn x => x) body
      val () = conservativeRegionCalls := false
      val () = insideHandler := false
      val optimiseFrame = not(extra_gc_checks())
      val wrapper = if optimiseFrame andalso not(sampledProfile()) then identityTail cc body else NONE
      val recursive = ref false
      (* The back edge skips the entry GC check and prologue. A callee
       * can still collect: its continuation sees the usual caller frame
       * and stack map. Keep the entry path for functions that poll there. *)
      val loop =
        if optimiseFrame andalso not(sampledProfile()) andalso ac = 0
           andalso length(CallConv.get_res_lvars cc) <= 3
           andalso (not(gc()) orelse not(LS.allocating body))
           andalso loopStatements (l,recursive) body andalso !recursive
        then SOME (LocalLab(AddressLabels.new_named "arm64_loop")) else NONE
      val () = currentLoop := Option.map (fn loop => (l,loop)) loop
      val body =
        if not(gc()) andalso fsz > 0 andalso !spillSafe andalso not(!addressableFrame)
           andalso Option.isSome loop
        then sinkLoopSpills fsz body else body
      val exit = epilogueInto fsz suffix
      val code =
        case loop of
            NONE => stmtsInto fsz results body exit
          | SOME lab =>
              if fsz = 0 then rotateLoop lab NONE (stmtsInto fsz results body []) @ exit
              else Label lab :: stmtsInto fsz results body exit
      val code = rpPollInto fsz code

    in
      case wrapper of
        SOME target => (functionInto (MLFunLab l)
          ++ instruction A.b (L(MLFunLab target))) suffix
      | NONE => (functionInto (MLFunLab l)
       ++ storeInto (X 29,SP,8*even ac)
       ++ storeInto (X 30,SP,8*(even ac+1))
       ++ addOffsetInto (SP,8*even ac,X 29)
       ++ (if extra_gc_checks() orelse LS.allocating body then entryGCInto cc
           else fn code => code)
       ++ stackInto (true,8*fsz)) code
    end
  (* Check the final calling convention independently of OptLambda.
   * A local loop cannot allocate, have a frame of its own, or call out.
   * The caller's call-clobber information remains valid after expansion. *)
  (* Future explicit recursive join points should replace this ad-hoc
   * recognition and local-loop emission path. *)
  fun localLoopCandidates (main,externalLabels,decls) =
    let
      fun directRegisters (clos,args,reg_args,fargs,res) =
        let val gp = (case clos of NONE => [] | SOME a => [a]) @ args @ reg_args
        in length gp <= 8 andalso length fargs <= 8 andalso length res = 1
           andalso registersPlaced (map X AbiArm64.mlArgumentGPRs) gp
           andalso registersPlaced (map D AbiArm64.mlArgumentFPRs) fargs
           andalso registersPlaced [X 0] res
        end
      fun children visit statement =
        let fun branches (LS.SWITCH(_,arms,default)) =
              (List.app (fn (_,body) => visit body) arms; visit default)
        in case statement of
               LS.SCOPE {scope,...} => visit scope
             | LS.LETREGION {body,...} => visit body
             | LS.HANDLE {default,handl=(h,_),handl_return=(r,_,_),...} =>
                 (visit default; visit h; visit r)
             | LS.SWITCH_I {switch,...} => branches switch
             | LS.SWITCH_W {switch,...} => branches switch
             | LS.SWITCH_C switch => branches switch
             | LS.SWITCH_E switch => branches switch
             | LS.SWITCH_S switch => branches switch
             | _ => ()
        end
      fun loopPrim p =
        case p of
            PrimName.Plus_int63 => true | PrimName.Plus_int64ub => true
          | PrimName.Plus_word63 => true | PrimName.Plus_word64ub => true
          | PrimName.Minus_int63 => true | PrimName.Minus_int64ub => true
          | PrimName.Mul_int63 => true | PrimName.Mul_int64ub => true
          | PrimName.Equal_int63 => true | PrimName.Equal_int64ub => true
          | PrimName.Less_int63 => true | PrimName.Less_int64ub => true
          | PrimName.Lesseq_int63 => true | PrimName.Lesseq_int64ub => true
          | PrimName.Bytetable_sub => true | PrimName.Word_sub0 => true
          | _ => false
      fun eligible (label,body) =
        let exception Reject
            val backEdge = ref false
            fun checkAty a =
              case a of
                  SS.STACK_ATY _ => raise Reject
                | SS.REG_I_ATY _ => raise Reject
                | SS.REG_F_ATY _ => raise Reject
                | SS.PHREG_ATY SP => raise Reject
                | SS.PHREG_ATY (X 29) => raise Reject
                | SS.PHREG_ATY (X 30) => raise Reject
                | _ => a
            fun walk statements = List.app check statements
            and check statement =
              (case statement of
                   LS.ASSIGN {bind,...} =>
                     (case bind of
                          LS.ATOM _ => ()
                        | LS.SELECT _ => ()
                        | LS.STRING _ => ()
                        | LS.RECORD {elems=[],...} => ()
                        | LS.CON0 {con_kind=LS.ENUM _,aux_regions=[],alloc=LS.IGNORE,...} => ()
                        | _ => raise Reject)
                 | LS.PRIM {name,...} => if loopPrim name then () else raise Reject
                 | LS.JMP {opr,clos,args,reg_args,fargs,res,...} =>
                     if AddressLabels.eq(label,opr) andalso
                        directRegisters(clos,args,reg_args,fargs,res)
                     then backEdge := true else raise Reject
                 | LS.SCOPE _ => ()
                 | LS.LETREGION {rhos,...} =>
                     if List.all (fn ((_,LS.WORDS _),_) => true | _ => false) rhos
                     then () else raise Reject
                 | LS.SWITCH_I _ => ()
                 | LS.SWITCH_W _ => ()
                 | LS.SWITCH_C _ => ()
                 | LS.RAISE _ => ()
                 | _ => raise Reject;
               children walk statement)
        in ((ignore (LS.map_lss checkAty (fn n => n) (fn a => a) body);
             walk body; !backEdge) handle Reject => false)
        end
      fun singleUse label =
        let val count = ref 0
            val safe = ref true
            fun same lab = AddressLabels.eq(label,lab)
            fun address lab = if same lab then safe := false else ()
            fun walk statements = List.app visit statements
            and visit statement =
              (case statement of
                   LS.FUNCALL {opr,clos,args,reg_args,fargs,res,...} =>
                     if same opr then
                       (count := !count+1;
                        if directRegisters(clos,args,reg_args,fargs,res) then () else safe := false)
                     else ()
                 | LS.JMP {opr,...} => address opr
                 | LS.EXPORT {clos_lab,...} => address clos_lab
                 | LS.ASSIGN {bind=LS.CLOS_RECORD {label,...},...} => address label
                 | LS.ASSIGN {bind=LS.LOAD lab,...} => address lab
                 | LS.ASSIGN {bind=LS.STORE(_,lab),...} => address lab
                 | _ => ();
               children walk statement)
            fun inspect (LS.FUN(lab,_,body)) = if same lab then () else walk body
              | inspect (LS.FN(_,_,body)) = walk body
        in List.app inspect decls; !safe andalso !count = 1
        end
      fun candidate (LS.FUN(label,cc,body)) =
            if String.isPrefix "__mlkit_local_loop" (AddressLabels.pr_label label)
               andalso not(List.exists (fn lab => AddressLabels.eq(label,lab)) (main::externalLabels))
               andalso CallConv.get_frame_size cc = 0 andalso CallConv.get_ccf_size cc = 0
               andalso length(CallConv.get_res_lvars cc) = 1 andalso not(LS.allocating body)
               andalso eligible(label,body) andalso singleUse label
            then SOME(label,body) else NONE
        | candidate _ = NONE
    in List.mapPartial candidate decls
    end
  fun CG {main_lab,code,imports,exports,safe} =
    let
      val () = unitMaySpawn := false
      val () = staticChunks := []
      val () = unitGCStub := NONE
      val () = unitOverflowStub := NONE
      val () = dataLabels := []
      val () = rpNames := []
      val () = rpName := stringData
      val () = if codeMetadata() then rpSource := stringData(!Flags.current_source_file) else ()
      val () = allocationSites := []
      val () = codeRanges := []
      val () = if codeMetadata() then allocationIR := stringData (!IRLocations.currentIdentity) else ()
      val () = if codeMetadata() then rpUnit := stringData(AddressLabels.pr_label main_lab) else ()
      val () = if codeMetadata() then
        addStatic [Directive(Data),Directive(Align 3),Directive(Global(rpSourceSlot main_lab)),
                   Label(rpSourceSlot main_lab),Directive(Quad [pr_lab(!rpSource) ^ " + 8"])] else ()
      val (importsFun,importsData) = imports
      val (exportsFun,exportsData) = exports
      val () = localLoops := (
        if Flags.is_on "local_recursive_loops" andalso not(sampledProfile())
           andalso not(extra_gc_checks()) andalso not(parallel())
        then localLoopCandidates (main_lab,importsFun @ importsData @ exportsFun @ exportsData,code)
        else [])
      fun emitFunction (x as (label,_,_),code) =
        if List.exists (fn (lab,_) => AddressLabels.eq(lab,label)) (!localLoops)
        then code else topInto x code
      val text = foldr (fn (LS.FUN x,code) => emitFunction (x,code)
                        | (LS.FN x,code) => topInto x code) [] code
      val text = case !unitOverflowStub of
                     NONE => text
                   | SOME target => overflowStubInto target text
      val () = unitOverflowStub := NONE
      val () = localLoops := []
      val () = if codeMetadata() then
        addStatic [Directive(Data),Directive(Align 3),Directive(Global(rpCodeUnit main_lab)),
                   Label(rpCodeUnit main_lab),
                   Directive(Quad ((if timeProfile() then "2" else "1") :: Int.toString(length(!codeRanges)) ::
                                   List.concat(!codeRanges)))]
        else ()
      fun data (l,code) =
        (one (Directive(Data))
           ++ one (Directive(Align 3))
           ++ one (Directive(Global (DatLab l)))
           ++ one (Label(DatLab l))
           ++ one (Directive(Quad ["1"]))) code
      fun marker suffix code =
        let
          val l = unitSymbol main_lab suffix
        in
          (one (Directive(Data))
             ++ one (Directive(Align 3))
             ++ one (Directive(Global (l)))
             ++ one (Label l)) code
        end
      (* Metadata is discovered while lowering the functions. Put data before
       * text so the completed instruction stream need not be copied. *)
      val code = marker "begin" (foldr data (staticDataInto (marker "end" text)) (!dataLabels))
    in
      if not(gc()) then code
      else marker "roots" (Directive(Quad [Int.toString(length(!dataLabels))]) ::
        foldr (fn (l,code) => Directive(Quad [pr_lab(DatLab l)]) :: code) code (!dataLabels))
    end
  (* Runtime main enters code with the context in x0. This entry terminates
   * the process; returning foreign callbacks need a separate preserving bridge. *)
  fun registerUnitsInto labs code =
    foldr (fn (l,code) => registerUnitInto l code) code labs
  fun callUnitsInto (labs,pcs) code =
    ListPair.foldr (fn (l,pc,code) =>
      (stackInto (true,16)
         ++ callInto (Direct l) pc
         ++ (if sampledProfile() then
               one (Directive(Align 3))
               ++ one (Directive(Quad ["-1"]))
               ++ one (Directive(Quad ["0x52504d34"]))
             else if gc() then
               one (Directive(Align 3))
               ++ one (Directive(Quad ["-1"]))
               ++ one (Directive(Quad ["0"]))
               ++ one (Directive(Quad ["0"]))
             else fn code => code)
         ++ one (Label pc)) code) code (labs,pcs)
  fun preservingStubInto lab setup target code =
    let
      val bytes = 16*((length savedRegs+2) div 2)
      val code =
        (loadInto (SP,8*length savedRegs,X 30)
         ++ stackInto (false,bytes)
         ++ (one A.ret)) code
      val code = foldri (fn (i,reg,code) => loadInto (SP,8*i,reg) code) code savedRegs
      val code = (instruction A.bl (L(target))
         ++ moveInto (X 0,X 16)) code
      val code = setup bytes code
      val code = storeInto (X 30,SP,8*length savedRegs) code
      val code = foldri (fn (i,reg,code) => storeInto (reg,SP,8*i) code) code savedRegs
    in
      (functionInto lab
         ++ stackInto (true,bytes)) code
    end
  fun allocationStubsInto code =
    let
      (* Parallel allocation uses reserved FP scratch registers rather than a
       * stack frame before entering the full preserving C stub. x16 is the
       * region/result and x17 the words; d30 saves x0 and d31 saves LR.
       * All allocatable ML registers survive. No memory accesses occur between
       * ldaxr and stlxr. An acquire reservation observes allocGen's release
       * publication of an initialized page; a failed reservation delegates
       * retries and expansion to allocGen, just as X64 allocinreg does. *)
      fun fast lab protected slow untag code =
        let
          val ordinary = localFresh()
          val atomic = localFresh()
          val abandon = localFresh()
          val fallback = localFresh()
          val success = localFresh()
          fun restore code =
            (instruction A.fmov (R(X 0),R(D 30))
             ++ instruction A.fmov (R(X 30),R(D 31))) code
          fun space code =
            (instruction A.sub (R(X 30),R(X 0),I(1))
             ++ instruction A.orr (R(X 30),R(X 30),imm(BackendInfo.size_region_page()-1))
             ++ instruction A.add (R(X 30),R(X 30),I(1))
             ++ instruction A.add (R(X 0),R(X 0),Shifted(X 17,LSL,3))
             ++ instruction A.cmp (R(X 0),R(X 30))) code
          (* Only generated sites with a protected descriptor and a request
           * bounded to the ordinary page capacity call this entry. *)
          val code = (functionInto protected
             ++ instruction A.fmov (R(D 30),R(X 0))
             ++ instruction A.fmov (R(D 31),R(X 30))
             ++ instruction A.and_ (R(X 16),R(X 16),I(~4))
             ++ instruction A.b (L(atomic))) code
          val code = (one (Label fallback)
             ++ instruction A.orr (R(X 16),R(X 16),I(1))
             ++ restore
             ++ instruction A.b (L(slow))) code
          val code = (one (Label abandon)
             ++ one A.clrex
             ++ instruction A.b (L(fallback))) code
          val code = (one (Label success)
             ++ instruction A.sub (R(X 16),R(X 0),Shifted(X 17,LSL,3))
             ++ (if untag then adjustInto A.sub (X 16) 8 else fn c => c)
             ++ restore
             ++ one A.ret) code
          val code = (one (Label ordinary)
             ++ loadInto(X 16,0,X 0)
             ++ space
             ++ instruction A.b_hi (L(fallback))
             ++ storeInto(X 0,X 16,0)
             ++ instruction A.b (L(success))) code
          val code = (instruction A.and_ (R(X 16),R(X 16),I(~4))
             ++ countInto (X 30) (BackendInfo.size_region_page() div 8 - 2)
             ++ instruction A.cmp (R(X 17),R(X 30))
             ++ instruction A.b_hi (L(fallback))
             ++ loadInto(X 16,8*BackendInfo.region_mutex_offset_words(),X 30)
             ++ instruction A.cbz (R(X 30),L(ordinary))
             ++ one (Label atomic)
             ++ instruction A.ldaxr (R(X 0),M(X 16,0))
             ++ space
             ++ instruction A.b_hi (L(abandon))
             ++ instruction A.stlxr (R(W 30),R(X 0),M(X 16,0))
             ++ instruction A.cbnz (R(W 30),L(fallback))
             ++ instruction A.b (L(success))) code
        in
          (functionInto lab
           ++ instruction A.fmov (R(D 30),R(X 0))
           ++ instruction A.fmov (R(D 31),R(X 30))) code
        end
      (* d30/d31 are reserved scratch. Save the original descriptor and LR
       * before using x16/x17/x30; no allocatable register or stack is touched.
       * Layout.c checks these offsets, including profiling configurations. *)
      fun resetFast lab slow code =
        let
          val offsets = if gengc() then [0,16] else [0]
          val header = if gengc() then 24 else 16
          val fallback = localFresh()
          fun page off = loadInto(X 16,off+8,X 17)
            ++ instruction A.and_ (R(X 17),R(X 17),I(~32))
          fun check (off,code) = (page off
            ++ loadInto(X 17,0,X 30)
            ++ instruction A.cbnz (R(X 30),L(fallback))) code
          fun reset (off,code) = (page off
            ++ instruction A.add (R(X 17),R(X 17),imm header)
            ++ storeInto(X 17,X 16,off)
            ++ (if gengc() then
                  instruction A.sub (R(X 30),R(X 17),I(8))
                  ++ storeInto(X 17,X 30,0)
                else fn c => c)) code
          fun restore code = (instruction A.fmov (R(X 16),R(D 30))
            ++ instruction A.fmov (R(X 30),R(D 31))) code
          val code = (restore ++ one A.ret ++ one(Label fallback)
            ++ restore ++ instruction A.b (L(slow))) code
          val code = foldr reset code offsets
          val code = foldr check code offsets
        in
          (functionInto lab
            ++ instruction A.fmov (R(D 30),R(X 16))
            ++ instruction A.fmov (R(D 31),R(X 30))
            ++ instruction A.and_ (R(X 16),R(X 16),I(~4))
            ++ loadInto(X 16,if gengc() then 40 else 24,X 17)
            ++ instruction A.cbnz (R(X 17),L(fallback))) code
        end
      fun shared lab name target setup code =
        let val finish = localFresh()
            val unit = stringData("<runtime/C>")
            val source = stringData("<runtime>")
            val identity = stringData ""
            val function = stringData name
            val () = addStatic [Directive(Data),Directive(Align 3),
              Directive(Global(NameLab("mlkit_tp_shared_" ^ name))),
              Label(NameLab("mlkit_tp_shared_" ^ name)),
              Directive(Quad ["1","1",pr_lab lab,pr_lab finish,pr_lab unit,
                              pr_lab function,pr_lab source,pr_lab identity])]
        in
          if name = "mlkit_arm64_reset_preserving" then
            let val slow = NameLab "mlkit_arm64_reset_slow"
            in resetFast lab slow
                 (preservingStubInto slow setup target (Label finish :: code))
            end
          else preservingStubInto lab setup target (Label finish :: code)
        end
      fun setup untag bytes code =
        (moveInto (X 16,X 0)
         ++ moveInto (X 17,X 1)
         ++ countInto (X 2) 0
         ++ countInto (X 3) untag
         ++ (if profiling() then loadInto (SP,bytes,X 4) else countInto (X 4) 0)) code
      fun allocation lab name untag code =
        if parallel() andalso not(unprotected()) andalso not(profiling()) andalso
           Flags.is_on "inline_allocation" then
          let val slow = NameLab(name ^ "_slow")
          in fast lab (NameLab(name ^ "_protected")) slow (untag = 1)
               (shared slow name (NameLab "mlkit_arm64_alloc") (setup untag) code)
          end
        else shared lab name (NameLab "mlkit_arm64_alloc") (setup untag) code
    in
      (allocation allocStub "mlkit_arm64_allocate_preserving" 0
       ++ allocation untaggedAllocStub "mlkit_arm64_allocate_untagged_preserving" 1
       ++ shared resetStub "mlkit_arm64_reset_preserving" (NameLab "resetRegion")
        (fn _ => fn code => moveInto (X 16,X 0) code)) code
    end
  fun linkCode repl spawning (labs,_) =
    let
      val globals = [(Effect.toplevel_region_withtype_top,BackendInfo.toplevel_region_withtype_top_lab),
        (Effect.toplevel_region_withtype_string,BackendInfo.toplevel_region_withtype_string_lab),
        (Effect.toplevel_region_withtype_pair,BackendInfo.toplevel_region_withtype_pair_lab),
        (Effect.toplevel_region_withtype_array,BackendInfo.toplevel_region_withtype_array_lab),
        (Effect.toplevel_region_withtype_ref,BackendInfo.toplevel_region_withtype_ref_lab),
        (Effect.toplevel_region_withtype_triple,BackendInfo.toplevel_region_withtype_triple_lab)]
      val () = staticChunks := []
      fun datum l words code =
        Directive(Data) :: Directive(Align 3) ::
        Directive(Global (l)) :: Label l ::
        foldr (fn (s,code) => Directive(Quad [s]) :: code) code words
      val () = if sampledProfile() then
        (addStatic (datum (NameLab "mlkit_rp_capable") ["0x52504d34"] []);
         addStatic (datum (NameLab "mlkit_rp_globals")
           (List.concat(map (fn (place,l) =>
              [pr_lab(DatLab l),case Effect.get_place_ty place of
                                  NONE => "0" | SOME ty => Int.toString(Effect.ord_runType ty)]) globals) @ ["0","0"]) [])) else ()
      val () = if sampledProfile() then
        let val source = if repl then stringData "REPL" else stringData "unknown source"
            val fallback = NameLab "mlkit_rp_source_fallback"
            val slot = if repl orelse null labs then fallback else rpSourceSlot(List.last labs)
        in addStatic (datum fallback [pr_lab source ^ " + 8"] []);
           addStatic (datum (NameLab "mlkit_rp_main_source_slot") [pr_lab slot] [])
        end
        else ()
      val () = if allocationProfile() then
        (addStatic(datum (NameLab "mlkit_rp_allocation_capable") ["4"] []);
         addStatic(datum (NameLab "mlkit_rp_build_id")
           [pr_lab(stringData(Time.toString(Time.now()))) ^ " + 8"] [])) else ()
      val () = if codeMetadata() then
        (addStatic(datum (NameLab "mlkit_tp_attribution_capable") [if timeProfile() then "2" else "0"] []);
         addStatic(datum (NameLab "mlkit_rp_code_scope") [if repl then "2" else "1"] []);
         addStatic(datum (NameLab "mlkit_rp_code_units")
           ((if repl then [] else map (pr_lab o rpCodeUnit) labs @
             map (pr_lab o NameLab) ["mlkit_tp_shared_mlkit_arm64_allocate_preserving",
               "mlkit_tp_shared_mlkit_arm64_allocate_untagged_preserving",
               "mlkit_tp_shared_mlkit_arm64_reset_preserving"]) @ ["0"]) []))
        else ()
      fun init (place,l) code =
        (stackInto(true,8*even(BackendInfo.size_of_reg_desc()))
          ++ moveInto(X 28,X 0)
          ++ moveInto(SP,X 1)
          ++ constantInto(IntInf.fromInt(regionPolicy true place),X 2)
          ++ instruction A.bl (L(NameLab(regionAllocator place)))
          ++ instruction A.orr (R(X 0),R(X 0),I(1))
          ++ addressInto(DatLab l,X 17)
          ++ storeInto(X 0,X 17,0)
          ++ (if allocationProfile() then
               countInto (X 1) (case Effect.get_place_ty place of NONE => 0 | SOME ty => Effect.ord_runType ty)
               ++ instruction A.bl (L(NameLab "mlkit_rp_bind_global")) else fn c => c)) code
      val exceptions = [("MATCH","Match",BackendInfo.exn_MATCH_lab),
        ("BIND","Bind",BackendInfo.exn_BIND_lab),("OVERFLOW","Overflow",BackendInfo.exn_OVERFLOW_lab),
        ("INTERRUPT","Interrupt",BackendInfo.exn_INTERRUPT_lab),("DIV","Div",BackendInfo.exn_DIV_lab),
        ("SUBSCRIPT","Subscript",BackendInfo.exn_SUBSCRIPT_lab),("SIZE","Size",BackendInfo.exn_SIZE_lab)]
      val exceptionData = mapi (fn (i,(name,display,lab)) =>
        let
          val l = NameLab("exn_" ^ name)
          val textValue = stringData display
          val words = if tagged() then
              ["0x" ^ Word.toString(BackendInfo.tag_exname true),pr_lab l ^ "+16",
               "0x" ^ Word.toString(BackendInfo.tag_excon0 true),Int.toString i,pr_lab textValue]
            else [pr_lab l ^ "+8",Int.toString i,pr_lab textValue]
        in
          (l,words,lab)
        end) exceptions
      fun data code =
        foldr (fn ((_,l),code) => datum (DatLab l) ["0"] code)
          (datum (NameLab "exnameCounter") ["7"]
            (foldr (fn ((l,words,lab),code) =>
              (datum l words
                 ++ datum (DatLab lab) [pr_lab l]) code) code exceptionData)) globals
      val alloc = NameLab "mlkit_arm64_alloc"
      val finite = localFresh()
      val noreset = localFresh()
      val reset = NameLab "mlkit_arm64_reset"
      val resetDone = localFresh()
      val raising = NameLab "raise_exn"
      val unwind = localFresh()
      val unwound = localFresh()
      val uncaught = localFresh()
      val linkBegin = NameLab "arm64_link_begin"
      val linkEnd = NameLab "arm64_link_end"
      val returnLabels = map(fn _ => localFresh()) labs
      fun gcInit code =
        if not(gc()) then
          code
        else
          (registerUnitsInto labs
            ++ addressInto(linkBegin,X 0)
            ++ moveInto(X 0,X 1)
            ++ addressInto(linkEnd,X 2)
            ++ constantInto(0,X 3)
            ++ constantInto(0,X 4)
            ++ instruction A.bl (L(NameLab "mlkit_arm64_register_static_image"))
            ++ instruction A.bl (L(NameLab "mlkit_arm64_seal_main_image"))
            ++ addressInto(NameLab "stack_bot_gc",X 16)
            ++ moveInto(SP,X 17)
            ++ storeInto(X 17,X 16,0)) code
      fun gcData code =
        if not(gc()) then
          code
        else
          (datum (NameLab "data_begin_addr") [pr_lab linkBegin]
            ++ datum (NameLab "data_end_addr") [pr_lab linkEnd]) code

      fun initGlobals () code = foldr (fn (g,code) => init g code) code globals
      (* Discover shared descriptors before serializing the static data. *)
      val allocationStubs = allocationStubsInto []
      val code = gcData []
      val code =
        (loadInto(X 19,16,X 16)
         ++ storeInto(X 16,X 28,8)
         ++ (if timeProfile() andalso gc() then
               addressInto(NameLab "disable_gc",X 17)
               ++ loadInto(X 19,24,X 16)
               ++ instruction A.and_ (R(X 16),R(X 16),I(1))
               ++ storeInto(X 16,X 17,0)
             else fn c => c)
         ++ loadInto(X 19,24,X 16)
         ++ (if timeProfile() andalso gc() then
               instruction A.and_ (R(X 16),R(X 16),I(~2)) else fn c => c)
         ++ moveInto(X 16,SP)
         ++ loadInto(X 19,32,X 29)
         ++ loadInto(X 19,0,X 30)
         ++ loadInto(X 19,8,X 0)
         ++ moveInto(X 27,X 1)
         ++ loadInto(X 0,payload(),X 17)
         ++ stackInto(true,16)
         ++ instruction A.br (R(X 17))
         ++ one (Label uncaught)
         ++ moveInto(X 28,X 0)
         ++ loadInto(X 27,payload(),X 16)
         ++ loadInto(X 16,8+payload(),X 1)
         ++ loadInto(X 16,payload(),X 2)
         ++ moveInto(X 27,X 3)
         ++ instruction A.b (L(NameLab "uncaught_exception"))
         ++ one (Directive(Data))
         ++ one (Directive(Align 3))
         ++ one (Label linkBegin)
         ++ data
         ++ staticDataInto
         ++ one (Label linkEnd)) code
      val code = if profiling() then
          (moveInto(X 28,X 0)
            ++ moveInto(X 19,X 1)
            ++ instruction A.bl (L(NameLab "deallocateRegionsUntil"))) code
        else
          (one (Label unwind)
            ++ loadInto(X 28,0,X 16)
            ++ loadInto(X 19,40,X 17)
            ++ instruction A.cmp (R(X 16),R(X 17))
            ++ instruction A.b_eq (L(unwound))
            ++ moveInto(X 28,X 0)
            ++ instruction A.bl (L(NameLab "deallocateRegion"))
            ++ instruction A.b (L(unwind))
            ++ one (Label unwound)) code
      val code =
        ((one A.ret)
         ++ functionInto reset
         ++ instruction A.tbz (R(X 0),I(0),Forward 1)
         ++ instruction A.cmp (R(X 1),I(2))
         ++ instruction A.b_eq (Forward 2)
         ++ instruction A.tbz (R(X 0),I(1),Forward 1)
         ++ one (Directive(NumericLabel 2))
         ++ instruction A.b (L(NameLab "resetRegion"))
         ++ one (Directive(NumericLabel 1))
         ++ (one A.ret)
         ++ functionInto raising
         ++ moveInto(X 0,X 28)
         ++ moveInto(X 1,X 27)
         (* Nonlocal exception transfer abandons C-call save slots. A caught
          * exception resumes ML; callback bridges restore their outer token. *)
         ++ (if timeProfile() then
               addressInto(NameLab "mlkit_tp_context",X 16)
               ++ constantInto(0,X 17) ++ storeInto(X 17,X 16,0)
             else fn c => c)
         ++ loadInto(X 28,8,X 19)
         ++ instruction A.cbz (R(X 19),L(uncaught))) code
      val code =
        (constantInto(0,X 0)
         ++ instruction A.b (L(NameLab "terminateML"))
         ++ (fn code => allocationStubs @ code)
         ++ functionInto alloc
         ++ instruction A.tbz (R(X 0),I(0),L(finite))
         ++ stackInto(true,48)
         ++ storeInto(X 19,SP,0)
         ++ storeInto(X 20,SP,8)
         ++ storeInto(X 30,SP,16)
         ++ storeInto(X 21,SP,24)
         ++ storeInto(X 22,SP,32)
         ++ moveInto(X 4,X 22)
         ++ moveInto(X 3,X 21)
         ++ moveInto(X 0,X 19)
         ++ moveInto(X 1,X 20)
         ++ instruction A.cmp (R(X 2),I(2))
         ++ instruction A.b_eq (L(resetDone))
         ++ instruction A.cbz (R(X 2),L(noreset))
         ++ instruction A.tbz (R(X 0),I(1),L(noreset))
         ++ one (Label resetDone)
         ++ instruction A.bl (L(NameLab "resetRegion"))
         ++ one (Label noreset)
         ++ moveInto(X 19,X 0)
         ++ moveInto(X 20,X 1)
         ++ moveInto(X 22,X 2)
         ++ (if profiling() then instruction A.add (R(X 1),R(X 1),I(1)) else fn c => c)
         ++ instruction A.bl (if parallel() andalso unprotected() then L(NameLab "alloc_unprotected") else L(NameLab "alloc"))
         ++ (if profiling() then storeInto(X 22,X 0,0)
               ++ instruction A.add (R(X 0),R(X 0),I(8)) else fn c => c)
         ++ instruction A.sub (R(X 0),R(X 0),Shifted(X 21,LSL,3))
         ++ loadInto(SP,32,X 22)
         ++ loadInto(SP,24,X 21)
         ++ loadInto(SP,0,X 19)
         ++ loadInto(SP,8,X 20)
         ++ loadInto(SP,16,X 30)
         ++ stackInto(false,48)
         ++ (one A.ret)
         ++ one (Label finite)
         ++ instruction A.and_ (R(X 0),R(X 0),I(~4))) code
      val code = if repl then
          (moveInto(X 28,X 0)
            ++ instruction A.bl (L(NameLab "repl_interp"))) code
        else
          callUnitsInto (labs,returnLabels) code
      val code =
        (initGlobals ()
         ++ gcInit) code

    in
      (functionInto(NameLab "code")
       ++ moveInto(X 0,X 28)
       ++ (if parallel() then
             addressInto(NameLab "mlkit_regions_may_spawn",X 16)
             ++ countInto (X 17) (if repl orelse spawning then 1 else 0)
             ++ storeInto(X 17,X 16,0)
           else fn c => c)) code
    end
  fun generate_link_code args = linkCode false true args
  fun generate_link_code_with_policy (labs,exports,spawning) = linkCode false spawning (labs,exports)
  fun generate_repl_init_code () = linkCode true true ([],([],[]))
  fun generate_repl_link_code (name,labs) =
    let
      val join = localFresh()
      val handler = localFresh()
      val closure = localFresh()
      val beginData = localFresh()
      val endData = localFresh()
      val pcs = map(fn _ => localFresh()) labs
      fun metadata code =
        if not(gc()) then
          code
        else
          (registerUnitsInto labs
            ++ addressInto(beginData,X 0)
            ++ moveInto(X 0,X 1)
            ++ addressInto(endData,X 2)
            ++ constantInto(0,X 3)
            ++ constantInto(0,X 4)
            ++ instruction A.bl (L(NameLab "mlkit_arm64_register_static_image"))) code
      val code = []
      val code = (one (Directive(Quad [pr_lab handler]))
         ++ one (Label endData)) code
      val code = if tagged() then
          Directive(Quad ["0x" ^ Word.toString(BackendInfo.tag_clos(true,1,1))]) :: code
        else
          code
    in
      (functionInto(NameLab name)
       ++ saveCInto()
       ++ addressInto(NameLab "top_ctx",X 16)
       ++ loadInto(X 16,0,X 28)
       ++ metadata
       ++ stackInto(true,48)
       ++ addressInto(join,X 16)
       ++ storeInto(X 16,SP,0)
       ++ addressInto(closure,X 16)
       ++ storeInto(X 16,SP,8)
       ++ loadInto(X 28,8,X 16)
       ++ storeInto(X 16,SP,16)
       ++ moveInto(SP,X 16)
       ++ storeInto(X 16,SP,24)
       ++ storeInto(X 29,SP,32)
       ++ loadInto(X 28,0,X 16)
       ++ storeInto(X 16,SP,40)
       ++ moveInto(SP,X 16)
       ++ storeInto(X 16,X 28,8)
       ++ callUnitsInto (labs,pcs)
       ++ one (Label join)
       ++ loadInto(SP,16,X 16)
       ++ storeInto(X 16,X 28,8)
       ++ stackInto(false,48)
       ++ restoreCInto()
       ++ (one A.ret)
       ++ one (Label handler)
       ++ storeInto(X 30,SP,8)
       ++ moveInto(X 1,X 3)
       ++ loadInto(X 1,payload(),X 16)
       ++ loadInto(X 16,8+payload(),X 1)
       ++ loadInto(X 16,payload(),X 2)
       ++ moveInto(X 28,X 0)
       ++ instruction A.bl (L(NameLab "uncaught_exception"))
       ++ loadInto(SP,8,X 30)
       ++ stackInto(false,16)
       ++ (one A.ret)
       ++ one (Directive(Data))
       ++ one (Directive(Align 3))
       ++ one (Label beginData)
       ++ one (Label closure)) code
    end

end
