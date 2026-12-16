(* This file provides a functor to represent a strategy as a module of type
   Interactive.LANG, where the store contains the strategy. *)

(* t is the type of the states of the strategy, and value the type of what
   the interactive environment associates to Player names. *)
module type STRATEGY = sig
  module TypingLTS : Typing.LTS

  type abstract_normal_form
  type t

  val pp : Format.formatter -> t -> unit

  type value

  val pp_value : Format.formatter -> value -> unit
  val value_to_yojson : value -> Yojson.Safe.t

  (* initial_values s Γₒ Δ returns the values associated to the names Δ
     introduced by the initial move *)
  val initial_values :
    t ->
    TypingLTS.Moves.Renaming.Namectx.t ->
    TypingLTS.Moves.Renaming.Namectx.t ->
    value list

  (* answer s v Γₒ ρ m returns the Player move answering to the Opponent move m,
     with the values associated to the names it introduces and the new state.
     v is the value associated to the subject of m,
     and ρ the weakening of its local context. *)
  val answer :
    t ->
    value ->
    TypingLTS.Moves.Renaming.Namectx.t ->
    TypingLTS.Moves.Renaming.t ->
    TypingLTS.Moves.move ->
    (TypingLTS.Moves.move * value list * t) option
end

module Make
    (A_nf : Lang.Interactive.TYPED_A_NF)
    (TypingLTS :
      Typing.LTS
        with module Moves.Renaming = A_nf.IEnv.Renaming
         and module BranchMonad = A_nf.BranchMonad
         and type Moves.copattern =
          A_nf.abstract_normal_form * A_nf.IEnv.Renaming.Namectx.t
         and type store_ctx = A_nf.Storectx.t)
    (Strategy :
      STRATEGY
        with module TypingLTS = TypingLTS
         and type abstract_normal_form = A_nf.abstract_normal_form)
    (EvalMonad : Util.Monad.RUNNABLE) =
struct
  (* We take the abstract normal forms of A_nf, but not its environments *)
  include (
    A_nf :
      Lang.Interactive.A_NF
        with module IEnv := A_nf.IEnv
         and type abstract_normal_form = A_nf.abstract_normal_form)

  module Moves = TypingLTS.Moves
  module Renaming = Moves.Renaming
  module EvalMonad = EvalMonad
  module BranchMonad = TypingLTS.BranchMonad
  module Storectx = A_nf.Storectx

  module IEnv =
    Lang.Ienv.Make_PMAP
      (Renaming)
      (struct
        type t = Strategy.value

        let to_yojson = Strategy.value_to_yojson
        let renam_act _renaming value = value

        let embed_name _ =
          failwith
            "No strategy value is derivable from a bare name. Please report."

        let pp = Strategy.pp_value
      end)

  type store = { strategy: Strategy.t; storectx: Storectx.t }

  let pp_store fmt store = Strategy.pp fmt store.strategy
  let string_of_store = Format.asprintf "%a" pp_store
  let store_to_yojson store = `String (string_of_store store)

  let initial_store strategy position =
    { strategy; storectx= TypingLTS.get_storectx position }

  let infer_type_store store = store.storectx
  let store_ctx_of_a_nf = A_nf.store_ctx_of_a_nf
  let disclose_all = Fun.id
  let complete_abstract_store _ = Fun.id

  (* The Opponent move to answer to, or the initial move of the strategy *)
  type pending_move =
    | OpponentMove of {
        move: Moves.move;
        weakening: Renaming.t;
        namectxP: Renaming.Namectx.t;
            (* only used for printing *)
        subject_value: Strategy.value;
      }
    | InitialMove of Moves.move

  type opconf = pending_move * store

  let pp_opconf fmt (pending_move, store) =
    match pending_move with
    | OpponentMove { move; weakening; namectxP; _ } ->
        Format.fprintf fmt "⟨%a | %a⟩"
          (Moves.pp_move_in
             ~show_name:(Renaming.Namectx.show_name_in namectxP)
             weakening)
          move pp_store store
    | InitialMove initial_move ->
        Format.fprintf fmt "⟨initial move %a | %a⟩" Moves.pp_move initial_move
          pp_store store

  let string_of_opconf = Format.asprintf "%a" pp_opconf

  let initial_move_opconf initial_move store =
    (InitialMove (Moves.erase_display_hints initial_move), store)

  let generate_a_nf = A_nf.generate_a_nf
  let type_check_a_nf = A_nf.type_check_a_nf

  let bind_fresh_names namectxO local_namectx values =
    List.fold_left2
      (fun ienv local_name value ->
        let typ = Renaming.Namectx.lookup_exn local_namectx local_name in
        snd (IEnv.add_fresh ienv "" typ value))
      (IEnv.empty namectxO)
      (Renaming.Namectx.get_names local_namectx)
      values

  let eval ((pending_move, store), namectxO, storectx) =
    match pending_move with
    | InitialMove initial_move ->
        let local_namectx = Moves.get_namectx initial_move in
        EvalMonad.return
          ( (fst initial_move, local_namectx, storectx),
            bind_fresh_names namectxO local_namectx
              (Strategy.initial_values store.strategy namectxO local_namectx),
            store )
    | OpponentMove { move; weakening; subject_value; _ } -> begin
        match
          Strategy.answer store.strategy subject_value namectxO weakening move
        with
        | None -> EvalMonad.stop ()
        | Some ((a_nf, local_namectx), values, strategy) ->
            EvalMonad.return
              ( (a_nf, local_namectx, storectx),
                bind_fresh_names namectxO local_namectx values,
                { store with strategy } )
      end

  (* We have ienv : Γₚ → Γₒ and we return an environment Γₚ → Γₒ + Δ *)
  let concretize_a_nf store ienv (a_nf, weakening) =
    let move = (a_nf, Renaming.dom weakening) in
    ( ( OpponentMove
          {
            move;
            weakening;
            namectxP= IEnv.dom ienv;
            subject_value= IEnv.lookup_exn ienv (Moves.get_subject_name move);
          },
        store ),
      IEnv.weaken_r ienv (Moves.get_namectx move) )
end
