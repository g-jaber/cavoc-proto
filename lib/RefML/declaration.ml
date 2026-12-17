open Type_ctx

type signature_decl =
  | PrivateTypeDecl of Types.id
  | PublicTypeDecl of (Types.id * Types.typ)
  | PublicValDecl of (Syntax.id * Types.typ)
  | PublicExnDecl of (Syntax.constructor * Types.typ option)

let lift_exn_ty = function
  | None -> Types.TExn
  | Some param_ty -> Types.TArrow (param_ty, Types.TExn)

let string_of_signature_decl = function
  | PrivateTypeDecl tid -> "type " ^ tid
  | PublicTypeDecl (tid, ty) -> "type " ^ tid ^ " = " ^ Types.string_of_typ ty
  | PublicValDecl (var, ty) -> " val " ^ var ^ " : " ^ Types.string_of_typ ty
  | PublicExnDecl (c, ty) ->
      "exception "
      ^ Syntax.string_of_constructor c
      ^ " of "
      ^ Types.string_of_typ (lift_exn_ty ty)

let string_of_signature signature =
  String.concat "\n" ((List.map string_of_signature_decl) signature)

type implem_decl =
  | TypeDecl of (Types.id * Types.typ)
  | ValDecl of (Syntax.id * Syntax.term)
  | ExnDecl of (Syntax.constructor * Types.typ option)

let string_of_implem_decl = function
  | TypeDecl (tid, ty) -> "type " ^ tid ^ " = " ^ Types.string_of_typ ty
  | ValDecl (var, term) -> " let " ^ var ^ " = " ^ Syntax.string_of_term term
  | ExnDecl (c, None) -> "Exception " ^ Syntax.string_of_constructor c
  | ExnDecl (c, Some param_ty) ->
      "Exception "
      ^ Syntax.string_of_constructor c
      ^ " of "
      ^ Types.string_of_typ param_ty

let string_of_prog prog =
  String.concat "\n" ((List.map string_of_implem_decl) prog)

let extract_type_subst signature =
  let rec aux = function
    | [] -> []
    | TypeDecl (tid, ty) :: l -> (tid, ty) :: aux l
    | _ :: l -> aux l in
  Util.Pmap.list_to_pmap (aux signature)

let split_implem_decl_list implem_decl_l =
  let rec aux (val_decl_l, type_decl_l, exn_l) = function
    | [] -> (val_decl_l, type_decl_l, exn_l)
    | TypeDecl td :: implem_decl_l' ->
        aux (val_decl_l, td :: type_decl_l, exn_l) implem_decl_l'
    | ValDecl vd :: implem_decl_l' ->
        aux (vd :: val_decl_l, type_decl_l, exn_l) implem_decl_l'
    | ExnDecl (c, ty_opt) :: implem_decl_l' ->
        aux
          (val_decl_l, type_decl_l, (c, lift_exn_ty ty_opt) :: exn_l)
          implem_decl_l' in
  aux ([], [], []) implem_decl_l

(* The public variables, the abstract types, the public type declarations and
   the exception declarations of a signature, in that order. *)
let split_signature_decl_list signature_decl_l =
  let rec aux (var_decl_l, type_priv_decl_l, type_publ_decl_l, exn_l) = function
    | [] -> (var_decl_l, type_priv_decl_l, type_publ_decl_l, exn_l)
    | PublicTypeDecl (tid, ty) :: signature_decl_l' ->
        Util.Debug.print_debug @@ "The type id " ^ tid
        ^ " is implemented publicly by the type " ^ Types.string_of_typ ty;
        aux
          (var_decl_l, type_priv_decl_l, (tid, ty) :: type_publ_decl_l, exn_l)
          signature_decl_l'
    | PrivateTypeDecl tid :: signature_decl_l' ->
        aux
          (var_decl_l, tid :: type_priv_decl_l, type_publ_decl_l, exn_l)
          signature_decl_l'
    | PublicValDecl vd :: signature_decl_l' ->
        aux
          (vd :: var_decl_l, type_priv_decl_l, type_publ_decl_l, exn_l)
          signature_decl_l'
    | PublicExnDecl (c, ty_opt) :: signature_decl_l' ->
        aux
          ( var_decl_l,
            type_priv_decl_l,
            type_publ_decl_l,
            (c, lift_exn_ty ty_opt) :: exn_l )
          signature_decl_l' in
  aux ([], [], [], []) signature_decl_l

type comp_env = (Syntax.id * Syntax.term) list

let rec type_priv_included implem_type_decls = function
  | [] -> ()
  | tid :: tid_l -> begin
      match Util.Pmap.lookup tid implem_type_decls with
      | None ->
          Util.Error.fail_error
            ("Error: the type declaration " ^ tid
           ^ " is not present in the implementation.")
      | Some _ -> type_priv_included implem_type_decls tid_l
    end

(* equal_after_unfolding tenv τ τ' compares τ and τ' once the type definitions
   of tenv are unfolded, algebraic types being compared as written. *)
let equal_after_unfolding unfolded_type_env ty ty' =
  match (ty, ty') with
  | (Types.TAlgebraic _, _) | (_, Types.TAlgebraic _) -> ty = ty'
  | _ ->
      Types.apply_type_env ty unfolded_type_env
      = Types.apply_type_env ty' unfolded_type_env

let rec type_decl_coincide unfolded_type_env implem_type_decls = function
  | [] -> ()
  | (tid, ty) :: sign_type_decl_l -> begin
      match Util.Pmap.lookup tid implem_type_decls with
      | None ->
          Util.Error.fail_error
            ("Error: the type declaration " ^ tid
           ^ " is not present in the implementation.")
      | Some ty' when equal_after_unfolding unfolded_type_env ty ty' ->
          type_decl_coincide unfolded_type_env implem_type_decls
            sign_type_decl_l
      | Some ty' ->
          Util.Error.fail_error
            ("Error: the type declaration of " ^ tid
           ^ " does not match between the signature (" ^ Types.string_of_typ ty
           ^ ") and its implementation (" ^ Types.string_of_typ ty' ^ ")")
    end

let rec exn_included unfolded_type_env implem_exns = function
  | [] -> ()
  | (c, ty) :: exn_l -> begin
      match Util.Pmap.lookup c implem_exns with
      | None ->
          Util.Error.fail_error
            ("Error: the exception declaration " ^ c
           ^ " is not present in the implementation.")
      | Some ty' when equal_after_unfolding unfolded_type_env ty ty' ->
          exn_included unfolded_type_env implem_exns exn_l
      | Some ty' ->
          Util.Error.fail_error
            ("Error: the type of the exception declaration " ^ c
           ^ " does not match between the signature (" ^ Types.string_of_typ ty
           ^ ") and its implementation (" ^ Types.string_of_typ ty' ^ ")")
    end

let rec var_decl_included comp_decl_l = function
  | [] -> ()
  | (x, _) :: var_decl_l ->
      if List.mem_assoc x comp_decl_l then
        var_decl_included comp_decl_l var_decl_l
      else
        Util.Error.fail_error
          ("Error: the variable declaration " ^ x
         ^ " is not present in the implementation.")

let typing_decl_l type_ctx var_decls comp_decl_l =
  let rec aux comp_env type_ctx = function
    | [] ->
        let name_ctx = Type_ctx.get_name_ctx type_ctx in
        (comp_env, name_ctx)
    | (var, expr) :: val_decl_l -> begin
        match Util.Pmap.lookup var var_decls with
        | None ->
            let (type_ctx', ty) = Type_checker.typing_expr type_ctx expr in
            let type_ctx'' = Type_ctx.extend_var_ctx type_ctx' var ty in
            aux ((var, expr) :: comp_env) type_ctx'' val_decl_l
        | Some ty ->
            let (type_ctx', ty') = Type_checker.checking_expr type_ctx expr ty in
            let type_ctx'' = Type_ctx.extend_var_ctx type_ctx' var ty' in
            aux ((var, expr) :: comp_env) type_ctx'' val_decl_l
      end in
  aux [] type_ctx comp_decl_l

let update_field_ctx field_ctx (newTId, ty) =
  let add_new_field field_ctx (field_name, _ty) =
    match Util.Pmap.failadd (field_name, newTId) field_ctx with
    | Some field_ctx' -> field_ctx'
    | None ->
        Util.Error.fail_error
          ("Error: the field " ^ field_name ^ " of the record type " ^ newTId
         ^ " is already declared in the record type "
          ^ Util.Pmap.lookup_exn field_name field_ctx
          ^ ".")
  in
  let accumulate_fields fields = Util.Pmap.fold add_new_field field_ctx fields in
  match ty with
  | Types.TRecord fields -> accumulate_fields fields
  | _ -> field_ctx

let create_field_ctx type_decl_l = 
  let rec aux l field_ctx = match l with
    | [] -> field_ctx
    | elt::l' -> aux l' (update_field_ctx field_ctx elt)
  in aux type_decl_l Type_ctx.empty_field_ctx

(* Every constructor of an algebraic type of [type_env], at the type it builds. *)
let add_algebraic_constructors cons_ctx type_env =
  let add_constructor type_id cons_ctx = function
    | (cons, None) -> Util.Pmap.add (cons, Types.TName type_id) cons_ctx
    | (cons, Some ty) ->
        Util.Pmap.add (cons, Types.TArrow (ty, Types.TName type_id)) cons_ctx in
  let add_type cons_ctx = function
    | (type_id, Types.TAlgebraic cons_list) ->
        Util.Pmap.fold (add_constructor type_id) cons_ctx cons_list
    | _ -> cons_ctx in
  Util.Pmap.fold add_type cons_ctx type_env

(* Unfold the type definitions of type_env, given in the order of the
   declarations, in the types of the arguments of exceptions. *)
let unfold_exn_types type_env exn_cons_ctx =
  let unfolded_type_env = Types.unfold_type_env type_env in
  Util.Pmap.map_im
    (fun ty -> Types.apply_type_env ty unfolded_type_env)
    exn_cons_ctx

(* The exceptions of exn_cons_ctx hide the imported ones. *)
let add_imported_exceptions exn_cons_ctx import_cons_ctx =
  Util.Pmap.concat exn_cons_ctx
    (Util.Pmap.filter_dom
       (fun c -> not (Util.Pmap.mem c exn_cons_ctx))
       import_cons_ctx)

(* The abstract types of a signature, defined as the type names of a context. *)
let add_type_names name_ctx type_priv_decl_l =
  List.fold_left
    (fun name_ctx tid ->
      snd (Namectx.Namectx.add_fresh name_ctx tid Types.TypeUniverse))
    name_ctx type_priv_decl_l

(* An imported signature declares names the module may use but does not
   implement, its abstract types being type names of the Opponent. *)
let get_imported_name_env import_decl_l =
  let (var_decl_l, type_priv_decl_l, type_publ_decl_l, exn_l) =
    split_signature_decl_list import_decl_l in
  let type_env = Util.Pmap.list_to_pmap type_publ_decl_l in
  let unfolded_type_env = Types.unfold_type_env type_env in
  let rec aux ((val_env, var_ctx, name_ctx) as acc) = function
    | [] -> acc
    | (var, ty) :: tl -> begin
        let ty' =
          Types.generalize_type Types.TVarSet.empty
          @@ Types.apply_type_env ty unfolded_type_env in
        match ty' with
        | Types.TArrow _ | Types.TForall _ | Types.TName _ ->
            let (nn, name_ctx') =
              Namectx.Namectx.add_fresh name_ctx var
                (Types.force_negative_type ty') in
            aux
              ( Util.Pmap.add (var, Syntax.Name nn) val_env,
                Util.Pmap.add (var, ty') var_ctx,
                name_ctx' )
              tl
        | _ ->
            Util.Debug.print_debug
              ("The imported identifier " ^ Syntax.string_of_id var
             ^ " is ignored because it is of non-negative type "
             ^ Types.string_of_typ ty');
            aux acc tl
      end in
  let (val_env, var_ctx, name_ctx) =
    aux
      ( Syntax.empty_val_env,
        Type_ctx.empty_var_ctx,
        add_type_names Namectx.Namectx.empty type_priv_decl_l )
      var_decl_l in
  (val_env, var_ctx, name_ctx, type_env, Util.Pmap.list_to_pmap exn_l)

let get_typed_comp_env ?(import_var_ctx = Type_ctx.empty_var_ctx)
    ?(import_name_ctx = Namectx.Namectx.empty)
    ?(import_type_env = Types.empty_type_env)
    ?(import_cons_ctx = Type_ctx.empty_cons_ctx) implem_decl_l sign_decl_l =
  let (comp_decl_l, implem_type_decl_l, implem_exn_l) =
    split_implem_decl_list implem_decl_l in
  let (var_decl_l, type_priv_decl_l, type_publ_decl_l, sign_exn_l) =
    split_signature_decl_list sign_decl_l in
  let type_env =
    Util.Pmap.concat
      (Util.Pmap.list_to_pmap implem_type_decl_l)
      import_type_env in
  let field_ctx =
    Util.Pmap.concat
      (create_field_ctx implem_type_decl_l)
      (create_field_ctx (Util.Pmap.to_list import_type_env)) in
  let exn_cons_ctx =
    add_imported_exceptions
      (Util.Pmap.list_to_pmap implem_exn_l)
      import_cons_ctx in
  let cons_ctx = add_algebraic_constructors exn_cons_ctx type_env in
  var_decl_included comp_decl_l var_decl_l;
  type_priv_included type_env type_priv_decl_l;
  let unfolded_type_env =
    Types.unfold_type_env
      (Util.Pmap.concat import_type_env
         (Util.Pmap.list_to_pmap implem_type_decl_l)) in
  type_decl_coincide unfolded_type_env type_env type_publ_decl_l;
  exn_included unfolded_type_env
    (Util.Pmap.list_to_pmap implem_exn_l)
    sign_exn_l;
  let name_ctxO = import_name_ctx in
  let var_decls = Util.Pmap.list_to_pmap var_decl_l in
  (* TODO: Should we also put domain of type_env in name_ctx ?*)
  let type_ctx =
    {
      var_ctx= import_var_ctx;
      loc_ctx= Type_ctx.empty_loc_ctx;
      name_ctx= name_ctxO;
      cons_ctx;
      type_env;
      field_ctx;
    } in
  let (comp_env, name_ctxO') = typing_decl_l type_ctx var_decls comp_decl_l in
  (* The abstract types of the signature are not unfolded. *)
  let exn_type_env =
    Util.Pmap.concat import_type_env
      (Util.Pmap.filter_dom
         (fun tid -> not (List.mem tid type_priv_decl_l))
         (Util.Pmap.list_to_pmap implem_type_decl_l)) in
  let sign_cons_ctx =
    add_imported_exceptions (Util.Pmap.list_to_pmap sign_exn_l) import_cons_ctx
  in
  ( comp_env,
    name_ctxO',
    add_algebraic_constructors
      (unfold_exn_types exn_type_env exn_cons_ctx)
      type_env,
    unfold_exn_types exn_type_env sign_cons_ctx )

(* [namectxO] is the Opponent context the values of the interactive environment
   may mention. Copairing later requires the module's actual one, imports
   included. *)
let get_typed_val_env ?(namectxO = Namectx.Namectx.empty)
    ?(import_type_env = Types.empty_type_env) var_val_env sign_decl_l =
  let (var_ctx_l, type_priv_decl_l, type_publ_decl_l, _) =
    split_signature_decl_list sign_decl_l in
  let type_env =
    Types.unfold_type_env
      (Util.Pmap.concat import_type_env (Util.Pmap.list_to_pmap type_publ_decl_l))
  in
  (* The abstract types of the signature are the Proponent's type names. *)
  let ienv =
    Ienv.IEnv.weaken_r (Ienv.tnames_ienv type_priv_decl_l) namectxO in
  let rec partition_env ienv = function
    | [] -> (ienv, Ienv.IEnv.dom ienv)
    | (var, ty) :: tl -> begin
        let value = Util.Pmap.lookup_exn var var_val_env in
        let ty' =
          Types.generalize_type Types.TVarSet.empty
          @@ Types.apply_type_env ty type_env in
        match ty' with
        | Types.TArrow _ | Types.TForall _ | Types.TName _ ->
            let nval = Syntax.force_negative_val value in
            let (_, ienv') = Ienv.IEnv.add_fresh ienv var ty' nval in
            partition_env ienv' tl
        | _ ->
            Util.Debug.print_debug
              ("The identifier " ^ Syntax.string_of_id var
             ^ " is not included in the environment because it is of \
                non-negative type " ^ Types.string_of_typ ty');
            partition_env ienv tl
      end in
  partition_env ienv var_ctx_l
