module type AVAL = sig
  (*To be instantiated*)
  type name
  type renaming

  (* labels are elements of domain of stores, 
     like locations or constructors*)
  type label
  type value
  (* The values filling the holes of abstracted values are negative values *)

  type negative_val
  type typ
  (* The names appearing in abstracted values are types by negative types *)

  type negative_type
  type name_ctx
  type store_ctx
  type store
  (* Interactive environments γ are partial maps from names to interactive values*)

  type interactive_env
  (* *)

  (* Abstracted values correspond to the observable part of a value.
        They are also called ultimate patterns.
  *)
  type abstract_val [@@deriving to_yojson]

  val pp_abstract_val : Format.formatter -> abstract_val -> unit

  (* Like pp_abstract_val, with bound and free names displayed by the
     provided printers. *)
  val pp_abstract_val_in :
    pp_free_name:(Format.formatter -> name -> unit) ->
    pp_bound_name:(Format.formatter -> name -> unit) ->
    Format.formatter ->
    abstract_val ->
    unit

  val string_of_abstract_val : abstract_val -> string
  val names_of_abstract_val : abstract_val -> name list
  val labels_of_abstract_val : abstract_val -> label list

  (* The free names of A are the ones that already belong to the name contexts,
     while its bound names are the fresh names introduced by A. *)
  val fold_free_names_of_abstract_val :
    ('a -> name -> 'a) -> 'a -> abstract_val -> 'a

  (* map_free_names_of_abstract_val f A renames the free names of A along f,
     leaving its bound names untouched. *)
  val map_free_names_of_abstract_val :
    (name -> name) -> abstract_val -> abstract_val

  (* The typed focusing process implemented by abstracting_value
     decomposes typed values (V,τ) into:
      - an abstract value A for the observable part,
      - a typed interactive environment γ for the negative part.
    The type τ is needed to guide this abstracting process for polymorphic languages. *)
  (* The locations of V that are not yet disclosed in μ become disclosed,
     using fresh location names. *)
  val abstracting_value :
    value -> name_ctx -> store -> typ -> abstract_val * interactive_env * store

  (* abstracting_store γ μ values completes values with the abstract values of
     the other locations disclosed by μ.
     This is an iterative process, since these values might disclose new locations. *)
  val abstracting_store :
    interactive_env ->
    store ->
    abstract_val list ->
    abstract_val list * interactive_env * store

  (* subst_pnames γ μ τ A returns the value A{γ}, where the location names of A
     are replaced by their locations in μ. *)
  val subst_pnames : interactive_env -> store -> typ -> abstract_val -> value

  (* concretize_store γ μ Σ values updates μ with values, after allocating
     the locations of Σ that are not yet disclosed in μ. *)
  val concretize_store :
    interactive_env -> store -> store_ctx -> abstract_val list -> store

  (* Taking ρ : Δ → Γ + Δ, rename A ρ replaces the bound names of A using ρ *)
  val rename : abstract_val -> renaming -> abstract_val

  (* The typing judgment of an abstracted value Σ;Γ_P;Γ_O ⊢ A : τ ▷ Δ
     extends the contexts Σ and Δ, provided as first arguments,
     with the locations and the fresh names introduced by A.
     It returns None when the type checking fails.
     The contexts Γ_P and Γ_O are used to retrieve the existing polymorphic names. *)
  val type_check_abstract_val :
    store_ctx ->
    name_ctx ->
    name_ctx ->
    name_ctx ->
    typ ->
    abstract_val ->
    (store_ctx * name_ctx) option

  module BranchMonad : Util.Monad.BRANCH

  (* From the store context Σ, the interactive name context Γ_P and a type τ,
     we generate all the possible pairs (A,Δ) such that
     Σ;Γ_P;_ ⊢ A : τ ▷ Δ
     Names that appear in Δ are de Bruijn levels, so that we do not need to provide Γ_O.
     The first two arguments are the contexts Σ and Δ to extend. *)
  val generate_abstract_val :
    store_ctx ->
    name_ctx ->
    name_ctx ->
    typ ->
    (abstract_val * (store_ctx * name_ctx)) BranchMonad.m

  (* The stores are used to retrieve the constraints on symbolic values *)
  val is_equiv_abstract_val : store -> store -> abstract_val -> abstract_val -> bool
end
