(* This file handles the various declarations found in modules, programmes and signatures. *)

type signature_decl =
  | PrivateTypeDecl of Types.id
  | PublicTypeDecl of (Types.id * Types.typ)
  | PublicValDecl of (Syntax.id * Types.typ)
  | PublicExnDecl of (Syntax.constructor * Types.typ option)

val string_of_signature_decl : signature_decl -> string
val string_of_signature : signature_decl list -> string

type implem_decl =
  | TypeDecl of (Types.id * Types.typ)
  | ValDecl of (Syntax.id * Syntax.term)
  | ExnDecl of (Syntax.constructor * Types.typ option)

val string_of_implem_decl : implem_decl -> string
val string_of_prog : implem_decl list -> string
val extract_type_subst : implem_decl list -> Types.type_subst

type comp_env = (Syntax.id * Syntax.term) list

(* create_field_ctx maps each field of the declared record types to the name of its record type. *)
val create_field_ctx : (Types.id * Types.typ) list -> Type_ctx.field_ctx

(* get_imported_name_env works on signature of *imported* declarations: its
   abstract types enter the returned context as type names of the Opponent. *)
val get_imported_name_env :
  signature_decl list ->
  Syntax.val_env
  * Type_ctx.var_ctx
  * Namectx.Namectx.t
  * Types.type_env
  * Type_ctx.cons_ctx

(* unfold_exn_types type_env cons_ctx unfolds the type definitions of type_env
   in the arguments of the exceptions of cons_ctx. We suppose that type_env is
   given in the order of the declarations *)
val unfold_exn_types : Types.type_env -> Type_ctx.cons_ctx -> Type_ctx.cons_ctx

(* The second cons_ctx returned by get_typed_comp_env contains the exceptions
   declared in the signature, and the imported ones *)
val get_typed_comp_env :
  ?import_var_ctx:Type_ctx.var_ctx ->
  ?import_name_ctx:Namectx.Namectx.t ->
  ?import_type_env:Types.type_env ->
  ?import_cons_ctx:Type_ctx.cons_ctx ->
  implem_decl list ->
  signature_decl list ->
  comp_env * Namectx.Namectx.t * Type_ctx.cons_ctx * Type_ctx.cons_ctx

(* get_typed_val_env val_env decls returns the interactive environment γ with
   one Proponent name per declaration of decls, bound to the value of its
   identifier in val_env, together with Γₚ. The Opponent names of these values
   are in namectxO *)
val get_typed_val_env :
  ?namectxO:Namectx.Namectx.t ->
  ?import_type_env:Types.type_env ->
  Syntax.val_env ->
  signature_decl list ->
  Ienv.IEnv.t * Namectx.Namectx.t
