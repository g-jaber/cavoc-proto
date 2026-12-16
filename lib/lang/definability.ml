(* This file provides the operations used to synthesize a program from a strategy.
   We only consider well-bracketed strategies, without disclosure of locations
   nor polymorphic names given back. *)

module type OPLANG_OPS = sig
  type name
  type typ
  type value
  type term
  type abstract_val

  type source_pattern

  (* The private store of the synthesized program *)
  type store

  (* The first two arguments provide the values of the free names and of the bound names *)
  val value_of_abstract_val :
    (name -> value) -> (name -> value) -> abstract_val -> value

  type branch = {
    pattern: abstract_val;
    guard: source_pattern option;
    identifier_of_bound_name: name -> string;
    body: (name -> value) -> term;
  }

  (* pattern_matching_abstraction t x τ branches returns the function
     λx:τ. match x with branches, where the guards are matched against t *)
  val pattern_matching_abstraction :
    term option -> string -> typ -> branch list -> value

  (* pattern_matching_call t r γ f V branches returns the term
     let r = γ(f) V in match r with branches, where the guards are matched against t *)
  val pattern_matching_call :
    term option ->
    string ->
    (name -> value) ->
    name ->
    value ->
    branch list ->
    term

  val term_of_returned_value : value -> term

  val sequence : term -> term -> term

  (* allocate_store S t returns the term t preceded by the allocation of the
     references of S *)
  val allocate_store : store -> term -> term
end

module type WITHAVAL_INOUT_DEFINABILITY = sig
  include Language.WITHAVAL_INOUT

  module Definability :
    OPLANG_OPS
      with type name = Names.name
       and type typ = typ
       and type value = value
       and type term = term
       and type abstract_val = AVal.abstract_val
end

module type INTERACTIVE_OPS = sig
  module Renaming : Renaming.INJECTIVE_RENAMING

  type abstract_normal_form

  include
    OPLANG_OPS
      with type name := Renaming.Namectx.Names.name
       and type typ := Renaming.Namectx.typ

  val abstract_val_of_a_nf : abstract_normal_form -> abstract_val
end

module type WITHAVAL_NEG_DEFINABILITY = sig
  include Language.WITHAVAL_NEG

  module Definability :
    INTERACTIVE_OPS
      with module Renaming = Renaming
       and type abstract_normal_form =
        (AVal.abstract_val, unit, Names.name, Names.name) Nf.nf_term
        * ( AVal.abstract_val,
            Store.Storectx.t,
            Store.store )
          Interactive.abstract_store
end

(* MakeCompBase has no signature because MakeWithDirectStyle uses its concrete types. *)
module MakeCompBase (OpLang : WITHAVAL_INOUT_DEFINABILITY) () = struct
  include Cps.MakeCompBase (OpLang) ()

  module Definability = struct
    module Renaming = Renaming

    type abstract_normal_form =
      (AVal.abstract_val, unit, Names.name, Names.name) Nf.nf_term
      * (AVal.abstract_val, Store.Storectx.t, Store.store) Interactive.abstract_store

    type abstract_val = OpLang.AVal.abstract_val
    type value = OpLang.value
    type term = OpLang.term
    type source_pattern = OpLang.Definability.source_pattern
    type store = OpLang.Definability.store

    let abstract_val_of_a_nf
        (a_nf_term, (astore : _ Interactive.abstract_store)) =
      if astore.values <> [] then
        failwith
          "Definability: a move discloses locations, outside the definable \
           fragment.";
      Nf.case_nf_term
        ~on_call:(fun _ aval () ->
          match aval with
          | APair (oplang_abstract_val, _) -> oplang_abstract_val
          | APack _ ->
              failwith
                "Definability: existential packs are outside the definable \
                 fragment."
          | AVal _ ->
              failwith
                "Definability: a call without a continuation component. Please \
                 report.")
        ~on_return:(fun _ aval ->
          match aval with
          | AVal oplang_abstract_val -> oplang_abstract_val
          | APair _ | APack _ ->
              failwith
                "Definability: a return carrying a continuation component. \
                 Please report.")
        ~on_raise:(fun _ _ ->
          failwith "Definability: raises are outside the definable fragment.")
        ~on_error:(fun _ ->
          failwith "Definability: error moves are never emitted. Please report.")
        a_nf_term

    let value_of_abstract_val value_of_free_name value_of_bound_name
        oplang_abstract_val =
      OpLang.Definability.value_of_abstract_val
        (fun nn -> value_of_free_name (inj_name nn))
        (fun nn -> value_of_bound_name (inj_name nn))
        oplang_abstract_val

    type branch = {
      pattern: abstract_val;
      guard: source_pattern option;
      identifier_of_bound_name: Names.name -> string;
      body: (Names.name -> value) -> term;
    }

    let adapt_branch (branch : branch) : OpLang.Definability.branch =
      {
        pattern= branch.pattern;
        guard= branch.guard;
        identifier_of_bound_name=
          (fun nn -> branch.identifier_of_bound_name (inj_name nn));
        body=
          (fun value_of_bound_name ->
            branch.body (fun aggregate_name ->
                match aggregate_name with
                | Either.Left nn -> value_of_bound_name nn
                | Either.Right _ ->
                    failwith
                      "Definability: a continuation name has no pattern \
                       binder. Please report."));
      }

    let pattern_matching_abstraction state_reading argument_identifier nty
        branches =
      match nty with
      | Either.Left oplang_nty -> begin
          match OpLang.get_input_type oplang_nty with
          | ([], input_typ) ->
              OpLang.Definability.pattern_matching_abstraction state_reading
                argument_identifier input_typ
                (List.map adapt_branch branches)
          | (_ :: _, _) ->
              failwith
                "Definability: universally quantified types are outside the \
                 definable fragment."
        end
      | Either.Right _ ->
          failwith
            "Definability: a continuation is matched where it is introduced, \
             not as a value. Please report."

    let pattern_matching_call state_reading result_identifier value_of_free_name
        callee argument branches =
      match callee with
      | Either.Left oplang_callee ->
          OpLang.Definability.pattern_matching_call state_reading
            result_identifier
            (fun nn -> value_of_free_name (inj_name nn))
            oplang_callee argument
            (List.map adapt_branch branches)
      | Either.Right _ ->
          failwith
            "Definability: a continuation name is answered, never called. \
             Please report."

    let term_of_returned_value = OpLang.Definability.term_of_returned_value
    let sequence = OpLang.Definability.sequence
    let allocate_store = OpLang.Definability.allocate_store
  end
end

module MakeComp (OpLang : WITHAVAL_INOUT_DEFINABILITY) () :
  WITHAVAL_NEG_DEFINABILITY
    with module EvalMonad = OpLang.EvalMonad
     and type negative_type = (OpLang.negative_type, OpLang.typ) Either.t
     and type Definability.abstract_val = OpLang.AVal.abstract_val
     and type Definability.value = OpLang.value
     and type Definability.term = OpLang.term
     and type Definability.source_pattern = OpLang.Definability.source_pattern
     and type Definability.store = OpLang.Definability.store =
  MakeCompBase (OpLang) ()

(* This signature contains both the CPS and the direct-style version of a language,
   with a translation from the moves of the latter to the moves of the former. *)
module type WITH_DIRECT_STYLE = sig
  module Cps : WITHAVAL_NEG_DEFINABILITY
  module Direct : Interactive.LANG_WITH_INIT

  (* cps_namectx is only defined when the stack context is empty *)
  val cps_namectx : Direct.IEnv.Renaming.Namectx.t -> Cps.Renaming.Namectx.t

  (* pending is the continuation name used to translate the returns *)
  val move_of_direct_style :
    pending:Cps.Names.name option ->
    Direct.abstract_normal_form * Direct.IEnv.Renaming.Namectx.t ->
    Cps.Definability.abstract_normal_form * Cps.Renaming.Namectx.t
end

module MakeWithDirectStyle (OpLang : WITHAVAL_INOUT_DEFINABILITY) () :
  WITH_DIRECT_STYLE
    with module Cps.EvalMonad = OpLang.EvalMonad
     and type Cps.negative_type = (OpLang.negative_type, OpLang.typ) Either.t
     and type Cps.Definability.abstract_val = OpLang.AVal.abstract_val
     and type Cps.Definability.value = OpLang.value
     and type Cps.Definability.term = OpLang.term
     and type Cps.Definability.source_pattern =
      OpLang.Definability.source_pattern
     and type Cps.Definability.store = OpLang.Definability.store
     and module Direct.EvalMonad = OpLang.EvalMonad = struct
  module Cps = MakeCompBase (OpLang) ()
  module Direct = Direct.MakeBase (OpLang)

  let cps_namectx (fnamectx, stackctx) =
    if not (Direct.Stackctx.is_empty stackctx) then
      failwith
        "Definability: a direct-style position with a pending evaluation \
         context has no CPS form here. Please report.";
    Cps.embed_name_ctx fnamectx

  let move_of_direct_style ~pending
      ( (nf_term, (astore : _ Interactive.abstract_store)),
        (lfnamectx, stackctx) ) =
    let (cnamectx, cps_value_of) =
      OpLang.Nf.case_nf_term
        ~on_call:(fun _ _ () ->
          let (cn, cnamectx) =
            Cps.CNamectx.singleton (Direct.Stackctx.lookup_exn stackctx ())
          in
          (cnamectx, fun aval -> Cps.APair (aval, cn)))
        ~on_return:(fun () _ -> (Cps.CNamectx.empty, fun aval -> Cps.AVal aval))
        ~on_raise:(fun () _ ->
          failwith "Definability: raises are outside the definable fragment.")
        ~on_error:(fun () ->
          failwith "Definability: error moves are never emitted. Please report.")
        nf_term in
    let f_cn () =
      match pending with
      | Some cn -> cn
      | None ->
          failwith
            "Definability: a direct-style answer with no pending question. \
             Please report." in
    let cps_nf_term =
      OpLang.Nf.map ~f_cn ~f_fn:Cps.inj_name ~f_val:cps_value_of ~f_ectx:Fun.id
        nf_term in
    let cps_astore : _ Interactive.abstract_store =
      { astore with values= List.map (fun aval -> Cps.AVal aval) astore.values }
    in
    ((cps_nf_term, cps_astore), (lfnamectx, cnamectx))
end
