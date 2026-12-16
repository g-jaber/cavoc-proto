(* MakeBase is left unsealed for Definability.MakeWithDirectStyle to include;
   Make is its sealed alias. *)
module MakeBase (OpLang : Language.WITHAVAL_INOUT) = struct
  module EvalMonad = OpLang.EvalMonad
  module BranchMonad = OpLang.AVal.BranchMonad

  type computation = OpLang.term
  type store = OpLang.Store.store [@@deriving to_yojson]
  type opconf = computation * OpLang.Store.store

  let pp_opconf fmt (term, store) =
    Format.fprintf fmt "@[(@[Computation: %a@] @| @[Store: %a@])@]"
      OpLang.pp_term term OpLang.Store.pp_store store

  let string_of_opconf = Format.asprintf "%a" pp_opconf
  let string_of_store = OpLang.Store.string_of_store
  let pp_store = OpLang.Store.pp_store

  module Storectx = OpLang.Store.Storectx

  let infer_type_store = OpLang.Store.infer_type_store

  (*

  (* the typing context for an evaluation contexts is a pair (σ,τ),
     with σ the type of the hole and τ the return type *)
     type ectx_typ = OpLang.typ * OpLang.typ

  let ectx_typ_to_string (ty1, ty2) =
    OpLang.string_of_type ty1 ^ " ⇝ " ^ OpLang.string_of_type ty2

  let pp_ectx_typ fmt (ty1, ty2) =
    Format.fprintf fmt "%a ⇝ %a" OpLang.pp_type ty1 OpLang.pp_type ty2

  let ectx_typ_to_yojson etyp = `String (ectx_typ_to_string etyp)
*)
  module Stackctx = Typectx.Make_List_Unit (struct
    type t = OpLang.typ

    let pp = OpLang.pp_type
    let to_yojson = OpLang.typ_to_yojson
  end)

  module UnitNames = Stackctx.Names
  module Names = Names.MakeAggregate (OpLang.Names) (UnitNames)

  let inj_name nn = Either.Left nn
  let inj_cname () = Either.Right ()

  module Namectx = Typectx.Aggregate (OpLang.Namectx) (Stackctx) (Names)

  module StackRenaming =
    Renaming.MakeInjectiveRenaming (Renaming.MakeUnitWeakening (Stackctx))

  module Renaming =
    Renaming.AggregateInjectiveRenaming (OpLang.Renaming) (StackRenaming)
      (Namectx)

  module StackEnv =
    Ienv.Make_Stack
      (StackRenaming)
      (struct
        type t = OpLang.eval_context [@@deriving to_yojson]

        let embed_name () =
          failwith "Embeding names is not implemented for Stacks. Please report"

        let renam_act _renam ectx =
          ectx (*No need to rename as there are no names*)

        let pp = OpLang.pp_eval_context
      end)

  (* Interactive environments γ are pairs formed by partial maps from functional names to functional values,
     and a stack of evaluation contexts. *)

  module IEnv = Ienv.Aggregate (OpLang.IEnv) (StackEnv) (Renaming)
  module AStore = Interactive.Abstract_store (OpLang)

  type abstract_normal_form =
    ( OpLang.AVal.abstract_val,
      unit,
      OpLang.Names.name,
      UnitNames.name )
    OpLang.Nf.nf_term
    * AStore.t

  let store_ctx_of_a_nf (_, (astore : AStore.t)) = astore.storectx

  let is_raise_a_nf ((a_nf_term, _) : abstract_normal_form) =
    OpLang.Nf.case_nf_term
      ~on_call:(fun _ _ _ -> false)
      ~on_return:(fun _ _ -> false)
      ~on_raise:(fun _ _ -> true)
      ~on_error:(fun _ -> false)
      a_nf_term

  let get_subject_name ((a_nf_term, _) : abstract_normal_form) :
      IEnv.Renaming.Namectx.Names.name =
    let f_fn nn = (nn, Some (inj_name nn)) in
    match snd @@ OpLang.Nf.map_fn None f_fn a_nf_term with
    | Some res -> res
    | None -> inj_cname ()

  let fold_free_names_of_a_nf f acc ((a_nf_term, _) as a_nf) =
    let acc' = f acc (get_subject_name a_nf) in
    OpLang.Nf.apply_val acc'
      (OpLang.AVal.fold_free_names_of_abstract_val
         (fun acc'' nn -> f acc'' (inj_name nn))
         acc')
      a_nf_term

  let map_free_names_of_a_nf f (a_nf_term, astore) =
    let f_oplang nn =
      match f (inj_name nn) with
      | Either.Left nn' -> nn'
      | Either.Right () ->
          failwith
            "Error: mapping a free functional name to a stack frame. Please \
             report." in
    let f_cn () =
      match f (inj_cname ()) with
      | Either.Right () -> ()
      | Either.Left _ ->
          failwith
            "Error: mapping the return frame to a functional name. Please \
             report." in
    let a_nf_term' =
      OpLang.Nf.map ~f_fn:f_oplang ~f_cn
        ~f_val:(OpLang.AVal.map_free_names_of_abstract_val f_oplang)
        ~f_ectx:Fun.id a_nf_term in
    (a_nf_term', astore)

  let pp_a_nf_in ~pp_dir ~pp_free_name ~pp_bound_name fmt (a_nf_term, astore) =
    let pp_ectx fmt () = Format.pp_print_string fmt "" in
    let pp_cn fmt () = Format.pp_print_string fmt "ret" in
    let embed pp fmt nn = pp fmt (inj_name nn) in
    let pp_fn = embed pp_free_name in
    let pp_aval =
      OpLang.AVal.pp_abstract_val_in ~pp_free_name:(embed pp_free_name)
        ~pp_bound_name:(embed pp_bound_name) in
    let pp_a_nf_term =
      OpLang.Nf.pp_nf_term ~pp_dir pp_aval pp_ectx pp_fn pp_cn in
    if AStore.is_printable astore then
      Format.fprintf fmt "%a,%a" pp_a_nf_term a_nf_term
        (AStore.pp_in ~pp_free_name:(embed pp_free_name)
           ~pp_bound_name:(embed pp_bound_name))
        astore
    else pp_a_nf_term fmt a_nf_term

  let pp_a_nf ~pp_dir =
    let pp_name = IEnv.Renaming.Namectx.Names.pp_name in
    pp_a_nf_in ~pp_dir ~pp_free_name:pp_name ~pp_bound_name:pp_name

  let string_of_a_nf dir =
    let pp_dir fmt = Format.pp_print_string fmt dir in
    Format.asprintf "%a" (pp_a_nf ~pp_dir)

  let abstract_normal_form_to_yojson a_nf =
    let sub_name_str =
      IEnv.Renaming.Namectx.Names.name_to_yojson @@ get_subject_name a_nf in
    `Assoc
      [
        ("subjectName", sub_name_str);
        ("string", `String (string_of_a_nf "" a_nf));
      ]

  let renaming_a_nf (frenaming, _) (a_nf_term, astore) =
    let a_nf_term' =
      OpLang.Nf.map
        ~f_val:(fun aval -> OpLang.AVal.rename aval frenaming)
        ~f_fn:Fun.id ~f_cn:Fun.id ~f_ectx:Fun.id a_nf_term in
    (a_nf_term', AStore.rename astore frenaming)

  let concretize_a_nf store ienv (a_nf, renaming) =
    let lnamectx = Renaming.dom renaming in
    let (a_nf_term', astore') = renaming_a_nf renaming a_nf in
    let ((fname_env, stack_ctx) as ienv') = IEnv.weaken_r ienv lnamectx in
    let f_cn () =
      match StackEnv.get_last stack_ctx with
      | Some (ectx, stack_ctx') -> (ectx, (fname_env, stack_ctx'))
      | None ->
          failwith
            "Error: trying to concretize a returning abstract normal form in \
             an empty stack. Please report" in
    let get_type_fname fn =
      snd
        (OpLang.get_input_type
           (OpLang.Namectx.lookup_exn (OpLang.IEnv.dom fname_env) fn)) in
    let get_type_cname () = Stackctx.lookup_exn (StackEnv.dom stack_ctx) () in
    let typed_term =
      OpLang.type_annotating_val ~inj_ty:Fun.id ~get_type_fname ~get_type_cname
        a_nf_term' in
    (* The store part first: it allocates the locations the value mentions. *)
    let newstore = AStore.concretize store fname_env astore' in
    let f_val (aval, ty) =
      (OpLang.AVal.subst_pnames fname_env newstore ty aval, ()) in
    let f_fn fn = (OpLang.IEnv.lookup_exn fname_env fn, ()) in
    let (nf_term, ()) = OpLang.Nf.map_val () f_val typed_term in
    let (nf_term', ()) = OpLang.Nf.map_fn () f_fn nf_term in
    let (nf_term'', ienv'') = OpLang.Nf.map_cn ienv' f_cn nf_term' in
    Util.Debug.print_debug @@ "New Opponent context is "
    ^ Namectx.to_string (IEnv.im ienv'');
    ((OpLang.refold_nf_term nf_term'', newstore), ienv'')

  let abstracting_nf_term nf_term ((fnamectxO, stackctxO) as namectxO) store =
    Util.Debug.print_debug @@ "Abstracting_nf_term in the context "
    ^ Namectx.to_string namectxO;
    let ty_out = Stackctx.lookup_exn stackctxO () in
    Util.Debug.print_debug @@ "Return type is " ^ OpLang.string_of_type ty_out;
    let inj_ty ty = ty in
    let get_type_fname fn =
      let nty = OpLang.Namectx.lookup_exn fnamectxO fn in
      snd @@ OpLang.get_input_type nty
      (* TODO: we should do something with the tvar_l *) in
    let get_type_cname () = ty_out in
    let nf_typed_term =
      OpLang.type_annotating_val ~inj_ty ~get_type_fname ~get_type_cname nf_term
    in
    let get_type_fname fn =
      let nty = OpLang.Namectx.lookup_exn fnamectxO fn in
      OpLang.get_output_type nty in
    let nf_typed_term' =
      OpLang.type_annotating_ectx ~get_type_fname ty_out nf_typed_term in
    (* We could probably simplify type_annotating_ectx *)
    let f_val (value, nty) =
      let (aval, fname_env, store') =
        OpLang.AVal.abstracting_value value fnamectxO store nty in
      (aval, (fname_env, store')) in
    let empty_stack = StackEnv.empty stackctxO in
    let f_ectx (ectx, (ty_hole, _)) =
      let ((), stack) = StackEnv.add_fresh empty_stack "" ty_hole ectx in
      ((), stack) in
    let empty_res = (OpLang.IEnv.empty fnamectxO, store) in
    let (a_nf_term, (fname_env, store')) =
      OpLang.Nf.map_val empty_res f_val nf_typed_term' in
    let (a_nf_term', stack) = OpLang.Nf.map_ectx empty_stack f_ectx a_nf_term in
    (a_nf_term', (fname_env, stack), store')

  let abstracting_nf (nf_term, store) namectxO =
    let (a_nf_term, (fname_env, stack), store') =
      abstracting_nf_term nf_term namectxO store in
    if OpLang.Nf.is_error a_nf_term then None
    else
      let (astore, fname_env', store'') =
        AStore.abstracting store' [] store' fname_env in
      Some ((a_nf_term, astore), (fname_env', stack), store'')

  let eval (opconf, namectxO, _storectx) =
    let open EvalMonad in
    let* (term', store') = OpLang.normalize_opconf opconf in
    let nf_term = OpLang.get_nf_term term' in
    match abstracting_nf (nf_term, store') namectxO with
    | Some (a_nf, ienv, store'') ->
        let lnamectx = IEnv.dom ienv in
        return ((a_nf, lnamectx, store_ctx_of_a_nf a_nf), ienv, store'')
    | None -> stop ()

  let disclose_heap = OpLang.Store.disclose_heap

  let complete_abstract_store store
      ((a_nf_term, (astore : AStore.t)), (fname_env, stack)) =
    let (astore', fname_env', _) =
      AStore.abstracting store astore.values astore.constraints fname_env in
    ((a_nf_term, astore'), (fname_env', stack))

  let fill_abstract_val storectx fnamectxP nf_skeleton =
    let gen_val in_ty =
      (*TODO: We should take into account the type var list*)
      OpLang.AVal.generate_abstract_val storectx OpLang.Namectx.empty fnamectxP
        in_ty in
    OpLang.Nf.abstract_nf_term_m ~gen_val nf_skeleton

  let generate_a_nf_call storectx ((fnamectxP, _stackctxP) as namectxP) =
    let fnamectxP_pmap = OpLang.Namectx.to_pmap fnamectxP in
    let fnamectxP_split =
      Util.Pmap.filter_map
        (fun (nn, ty) ->
          if OpLang.Names.is_callable nn then
            let (_, in_ty) = OpLang.get_input_type ty in
            Some (nn, (in_ty, OpLang.get_output_type ty))
          else None)
        fnamectxP_pmap in
    let open BranchMonad in
    let* (skel, typ) = OpLang.generate_nf_term_call fnamectxP_split in
    (* TODO: There are cases in which the behavior is strange.
             - If the input type is exn, no move will be generated.
             This is caused by the storectx always being empty.
             There's a comment in init_pconf (ogs/ogslts.ml)
             waying that we suppose the initial storectx to be
             empty, but it is never filled with anything in
             subsequent calls to o_trans_gen.
             - generate_abstract_val does not handle ref types, for
             some reason. *)
    let* (a_nf_term, (storectx, lfnamectx)) =
      fill_abstract_val storectx fnamectxP skel in
    let* (astore, (_, lfnamectx)) =
      AStore.generate fnamectxP storectx lfnamectx in
    let ((), stackctx) = Stackctx.singleton typ in
    Util.Debug.print_debug @@ "Pushing on the stack "
    ^ Stackctx.to_string stackctx;
    return ((a_nf_term, astore), (lfnamectx, stackctx), namectxP)

  let[@warning "-8"] generate_a_nf_ret storectx (fnamectxP, stackctxP) =
    let open BranchMonad in
    Util.Debug.print_debug @@ "Generating a_nf ret in stackctxP :"
    ^ Stackctx.to_string stackctxP;
    if Stackctx.is_empty stackctxP then fail ()
    else
      let ty_hole = Stackctx.lookup_exn stackctxP () in
      let (Some stackctx') = Stackctx.is_last stackctxP () ty_hole in
      let cnamectx_pmap = Util.Pmap.singleton ((), (ty_hole, ty_hole)) in
      (* We could remove the second ty_hole by simplifying generate_nf_term_ret *)
      let inj_ty ty = ty in
      let* (skel, _typ) = OpLang.generate_nf_term_ret inj_ty cnamectx_pmap in
      let* (a_nf_term, (storectx, lfnamectx)) =
        fill_abstract_val storectx fnamectxP skel in
      let* (astore, (_, lfnamectx)) =
        AStore.generate fnamectxP storectx lfnamectx in
      let namectxP' = (fnamectxP, stackctx') in
      Util.Debug.print_debug @@ "We get the following return :"
      ^ string_of_a_nf "" (a_nf_term, astore);
      return ((a_nf_term, astore), (lfnamectx, Stackctx.empty), namectxP')

  let generate_a_nf storectx namectxP =
    BranchMonad.para_pair
      (generate_a_nf_call storectx namectxP)
      (generate_a_nf_ret storectx namectxP)

  let[@warning "-8"] type_check_a_nf storectx
      ((fnamectxP, stackctxP) as namectxP) (fnamectxO, _)
      ((nf_term, astore), (lnamectx, _stackctx)) =
    let inj_ty ty = ty in
    let empty_res = namectxP in
    let get_type_fname fn = OpLang.Namectx.lookup_exn fnamectxP fn in
    let get_type_cname () =
      let ty_hole = Stackctx.lookup_exn stackctxP () in
      (ty_hole, ty_hole) in
    let type_check_oplang_val ty (aval, lnamectx) =
      match
        OpLang.AVal.type_check_abstract_val storectx OpLang.Namectx.empty
          fnamectxP fnamectxO ty aval
      with
      | Some (storectx', lnamectx') ->
          AStore.type_check fnamectxP fnamectxO storectx' lnamectx'
            (astore, lnamectx)
      | None -> false in
    let type_check_call aval nty =
      let (_, ty_arg) = OpLang.get_input_type nty in
      (*let ty_out' = OpLang.get_output_type nty in*)
      if type_check_oplang_val ty_arg (aval, lnamectx) then Some namectxP
      else None in
    let type_check_ret aval ty_hole _ty_out =
      match Stackctx.is_last stackctxP () ty_hole with
      | None -> None
      | Some stackctxP' -> begin
          (* We could also check Stackctx.is_last stackctx () ty_out *)
          let namectxP' = (fnamectxP, stackctxP') in
          if type_check_oplang_val ty_hole (aval, lnamectx) then Some namectxP'
          else None
        end in
    OpLang.type_check_nf_term ~inj_ty ~empty_res ~get_type_fname ~get_type_cname
      ~type_check_call ~type_check_ret nf_term

  let is_equiv_a_nf ~compare_heaps (anf1, (astore1 : AStore.t))
      (anf2, (astore2 : AStore.t)) =
    OpLang.Nf.equiv_nf_term
      (OpLang.AVal.is_equiv_abstract_val astore1.constraints
         astore2.constraints)
      anf1 anf2
    && AStore.is_equiv ~compare_heaps astore1 astore2

  let get_typed_namectx lexBuffer_signature =
    (OpLang.get_typed_namectx lexBuffer_signature, Stackctx.empty)

  let get_typed_ienv ?opponent_signature lexBuffer_implem lexBuffer_signature =
    let (ienv, store, namectxP, namectxO) =
      OpLang.get_typed_ienv ?opponent_signature lexBuffer_implem
        lexBuffer_signature in
    ( (ienv, StackEnv.empty Stackctx.empty),
      store,
      (namectxP, Stackctx.empty),
      (namectxO, Stackctx.empty) )

  let get_typed_opconf ?opponent_signature nbprog inBuffer =
    let (opconf, ty, namectxO) =
      OpLang.get_typed_opconf ?opponent_signature nbprog inBuffer in
    let ((), stackctx) = Stackctx.singleton ty in
    (opconf, (namectxO, stackctx))
end

module Make (OpLang : Language.WITHAVAL_INOUT) :
  Interactive.LANG_WITH_INIT with type 'a EvalMonad.r = 'a OpLang.EvalMonad.r =
  MakeBase (OpLang)
