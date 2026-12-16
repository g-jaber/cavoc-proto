type typevar = string [@@deriving to_yojson]
type id = string

module TVarSet : Set.S with type elt = id

type typ =
  | TUnit
  | TInt
  | TBool
  | TArrow of typ * typ
  | TProd of typ * typ
  | TSum of typ * typ
  | TRecord of (id, typ) Util.Pmap.pmap
  | TAlgebraic of (id, typ option) Util.Pmap.pmap
  | TRef of typ
  | TExn
  | TVar of typevar
  | TForall of typevar list * typ
  | TName of id
  | TypeUniverse
  | TUndef [@@deriving to_yojson]
(* Used to represent the absence of type annotation in fun and fix terms *)

val string_of_typ : typ -> string
val pp_typ : Format.formatter -> typ -> unit
val fresh_typevar : unit -> typ
val fresh_typename : unit -> id
val free_vars_of_type : typ -> TVarSet.t
val pp_tvar_l : Format.formatter -> typevar list -> unit
val subst_type : typevar -> typ -> typ -> typ
(**
  Generalizes a type
 *)
val generalize_type : TVarSet.t -> typ -> typ

type type_subst = (typevar, typ) Util.Pmap.pmap

val empty_type_subst : type_subst
val string_of_type_subst : type_subst -> string
val apply_type_subst : typ -> type_subst -> typ
val compose_type_subst : type_subst -> type_subst -> type_subst

type type_env = (id, typ) Util.Pmap.pmap

val empty_type_env : type_env
val apply_type_env : typ -> type_env -> typ

(* unfold_type_env tenv unfolds in each definition of tenv the type names defined
   before it, so that apply_type_env unfolds chains of type definitions.
   We suppose that tenv is given in the order of the declarations. *)
val unfold_type_env : type_env -> type_env

val mgu_type : type_env -> typ * typ -> type_subst option
val refresh_forall : typ -> typ

type negative_type = typ [@@deriving to_yojson]

val pp_negative_type : Format.formatter -> negative_type -> unit
val force_negative_type : typ -> negative_type
val string_of_negative_type : negative_type -> string
val get_input_type : negative_type -> typevar list * typ
val get_output_type : negative_type -> typ
