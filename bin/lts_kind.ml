(* ================================================
   LTS_KIND: Type definitions and LTS construction
   ================================================
   Core types and builders for LTS configuration:
   - Type definitions: oplang, control_structure, restriction, kind_lts
   - build_lts: Instantiates the appropriate LTS module
   - build_intlts: Creates intermediate language LTS
   - build_oplang: Creates operational language module
   - build_interactive_build: Creates interactive evaluation builder
*)

type oplang = RefML [@@deriving yojson]
type control_structure = DirectStyle | CPS [@@deriving yojson]
type restriction = Visibility | WellBracketing | Innocence | ExceptionFree
[@@deriving yojson]

type kind_lts = {
  oplang: oplang;
  symbolic: bool;
  control: control_structure;
  restrictions: restriction list;
}
[@@deriving yojson]

(* This is only needed because parametrized types in package constraints
   (i.e. mod constraints in package types (first class modules)) are not
   supported by OCaml (as of 5.4) *)
module type SINGLE_OPLANG =
  Lang.Language.WITHAVAL_INOUT with type 'a EvalMonad.r = 'a

module type MULTI_OPLANG =
  Lang.Language.WITHAVAL_INOUT with type 'a EvalMonad.r = 'a list

module type SINGLE_INTLANG =
  Lang.Interactive.LANG_WITH_INIT with type 'a EvalMonad.r = 'a

module type MULTI_INTLANG =
  Lang.Interactive.LANG_WITH_INIT with type 'a EvalMonad.r = 'a list

module type SINGLE_RESULT_LTS_WITH_INIT =
  Lts.Strategy.LTS_WITH_INIT with type 'a EvalMonad.r = 'a

module type MULTI_RESULT_LTS_WITH_INIT =
  Lts.Strategy.LTS_WITH_INIT with type 'a EvalMonad.r = 'a list

module type SINGLE_RESULT_COMPOSITION_WITH_INIT =
  Ogs.Compose_lts.COMPOSITION_WITH_INIT with type 'a EvalMonad.r = 'a

module type SINGLE_RESULT_ARENA = sig
  module TypingLTS : Lts.Typing.LTS

  (* The arena a signature declares, with no implementation on either
     side. *)
  val initial_position : Lexing.lexbuf -> TypingLTS.position

  (* The moves of the given direction provided at a position: the well-typed
     ones the play so far still leaves definable. *)
  (* The prototype does not consume answered continuations, so moves answering
     them are still provided though neither participant can implement them. *)
  val offered_moves :
    arena:TypingLTS.position ->
    TypingLTS.position ->
    TypingLTS.Moves.direction ->
    TypingLTS.Moves.pol_move list ->
    (TypingLTS.Moves.pol_move * TypingLTS.Moves.Renaming.t * TypingLTS.position)
    list

  (* The two participants the play defines, the moves chronological and in the
     module's own polarity; None until that side has been played. *)
  val synthesize_module_source :
    TypingLTS.position -> TypingLTS.Moves.pol_move list -> string option

  val synthesize_client_source :
    TypingLTS.position -> TypingLTS.Moves.pol_move list -> string option
end

module type SINGLE_RESULT_LTS_WITH_CLIENT = sig
  include SINGLE_RESULT_LTS_WITH_INIT

  (* The source of the client whose play is the recorded one, None until the
     module has been played against; absent where no synthesis exists. *)
  val synthesize_client_source :
    (TypingLTS.position -> TypingLTS.Moves.pol_move list -> string option)
    option
end

let build_oplang kind : (module SINGLE_OPLANG) =
  match kind.oplang with
  | RefML -> (module Refml.RefML.WithAValConcrete (Util.Monad.ListB))

let build_oplang_multi kind : (module MULTI_OPLANG) =
  match kind.oplang with
  | RefML -> (module Refml.RefML.WithAValSymbolic (Util.Monad.ListB))

let build_intlang kind (module OpLang : SINGLE_OPLANG) : (module SINGLE_INTLANG)
    =
  match kind.control with
  | DirectStyle -> (module Lang.Direct.Make (OpLang))
  | CPS ->
      let module CpsLang = Lang.Cps.MakeComp (OpLang) () in
      (module Lang.Interactive.Make (CpsLang))

let build_intlang_multi kind (module OpLang : MULTI_OPLANG) :
    (module MULTI_INTLANG) =
  match kind.control with
  | DirectStyle -> (module Lang.Direct.Make (OpLang))
  | CPS ->
      let module CpsLang = Lang.Cps.MakeComp (OpLang) () in
      (module Lang.Interactive.Make (CpsLang))

(* The definability-equipped stack: the concrete CPS language, its typing LTS,
   and the two syntheses over it. *)
module MakeDefinabilityStack () = struct
  module OpLang = Refml.Definability.WithAValConcrete (Util.Monad.ListB)
  module Languages = Lang.Definability.MakeWithDirectStyle (OpLang) ()
  module CpsLang = Languages.Cps
  module IntLang = Lang.Interactive.Make (CpsLang)
  module TypingLTS = Ogs.Typing.Make (IntLang)
  module Namectx = IntLang.IEnv.Renaming.Namectx

  (* An extra memory over this stack. *)
  module type MEMORY = sig
    include
      Lts.Extra_memory.EXTRA_MEMORY
        with type move = TypingLTS.Moves.move
         and type name = Namectx.Names.name
         and type namectx = Namectx.t
         and type renaming = TypingLTS.Moves.Renaming.t

    include
      Definability.Reification.REIFICATION
        with type move := move
         and type name := name
         and type pattern := pattern
         and type state := state
         and type oplang_store = Refml.Definability.Ops.store
         and type oplang_term = Refml.Syntax.term
         and type oplang_pattern = Refml.Syntax.pattern
         and type oplang_value = Refml.Syntax.value
  end

  (* The syntheses run over the plain typing LTS whatever restriction the
     interaction runs under, the enriched ones sharing its moves. *)
  let plain_position ~storectx ~namectxP ~namectxO =
    TypingLTS.init_pas_pos storectx namectxP namectxO

  let identifier_of namectxP nn = Namectx.show_name_in namectxP nn

  (* The client's final move: the one answer on a continuation of type unit. *)
  let client_final_move =
    let continuation_namectx =
      snd (Namectx.add_fresh Namectx.empty "" (Either.Right Refml.Types.TUnit))
    in
    match
      TypingLTS.BranchMonad.run
        (TypingLTS.generate_moves
           (TypingLTS.init_act_pos IntLang.Storectx.empty Namectx.empty
              continuation_namectx)
           TypingLTS.Moves.Output)
    with
    | [ ((_, move), _, _) ] -> (continuation_namectx, move)
    | _ -> failwith "Definability: no single answer (). Please report."

  (* The two syntheses over one memory. *)
  module MakeSyntheses (Memory : MEMORY) = struct
    module ViewFunction = Lts.View_function.Make (IntLang) (TypingLTS) (Memory)

    module Synthesis =
      Definability.Synthesis.Make (CpsLang.Definability) (ViewFunction) (Memory)

    let synthesize_client_source ~storectx ~namectxP ~namectxO moves =
      Option.map Refml.Definability.string_of_source_term
        (Synthesis.synthesize_client_program_of_play
           ~final_move:client_final_move
           (plain_position ~storectx ~namectxP ~namectxO) moves (fun nn ->
             Refml.Syntax.Var (identifier_of namectxP nn)))

    let synthesize_module_source ~storectx ~namectxP ~namectxO moves =
      Option.map
        (fun (exports, memory) ->
          Refml.Definability.source_of_definability_implementation
            ~private_declarations:
              (Refml.Definability.private_declarations_of_store
                 (Memory.reify_store_declarations memory))
            ~exports:
              (List.map
                 (fun (nn, value) -> (identifier_of namectxP nn, value))
                 exports)
            ())
        (Synthesis.synthesize_module_program_of_play
           (plain_position ~storectx ~namectxP ~namectxO)
           moves)
  end

  module OverInnocent =
    MakeSyntheses (Refml.Definability.InnocentMemory (TypingLTS.Moves))

  module OverClock =
    MakeSyntheses (Refml.Definability.ClockMemory (TypingLTS.Moves))

  module OverHigherOrderStore =
    MakeSyntheses (Refml.Definability.HigherOrderStoreMemory (TypingLTS.Moves))

  (* A play is synthesized over the least memory needed to build its strategy.
     So an innocent play gives a pure program. *)
  let over_least_memory ~innocent ~clock ~higher_order_store =
    try innocent ()
    with Failure _ -> ( try clock () with Failure _ -> higher_order_store ())

  let synthesize_client_source ~storectx ~namectxP ~namectxO moves =
    over_least_memory
      ~innocent:(fun () ->
        OverInnocent.synthesize_client_source ~storectx ~namectxP ~namectxO
          moves)
      ~clock:(fun () ->
        OverClock.synthesize_client_source ~storectx ~namectxP ~namectxO moves)
      ~higher_order_store:(fun () ->
        OverHigherOrderStore.synthesize_client_source ~storectx ~namectxP
          ~namectxO moves)

  let synthesize_module_source ~storectx ~namectxP ~namectxO moves =
    over_least_memory
      ~innocent:(fun () ->
        OverInnocent.synthesize_module_source ~storectx ~namectxP ~namectxO
          moves)
      ~clock:(fun () ->
        OverClock.synthesize_module_source ~storectx ~namectxP ~namectxO moves)
      ~higher_order_store:(fun () ->
        OverHigherOrderStore.synthesize_module_source ~storectx ~namectxP
          ~namectxO moves)

  (* The concrete LTS over a typing LTS with the same moves, the client
     synthesized from the plays it records. *)
  module WithClientSynthesis
      (RunTypingLTS :
        Lts.Typing.LTS
          with module Moves = TypingLTS.Moves
           and type store_ctx = TypingLTS.store_ctx) =
  struct
    include Ogs.Ogslts.MakeWithInit (IntLang) (RunTypingLTS)

    let synthesize_client_source =
      Some
        (fun position ->
          synthesize_client_source
            ~storectx:(RunTypingLTS.get_storectx position)
            ~namectxP:(RunTypingLTS.get_namectxP position)
            ~namectxO:(RunTypingLTS.get_namectxO position))
  end

  (* The direct-style stack over the same operational language: its plays
     are translated into CPS for the syntheses, the evaluation contexts becoming
     continuations. *)
  module DirectLang = Languages.Direct
  module DirectTypingLTS = Ogs.Typing.Make (DirectLang)

  module DirectStyle =
    Definability.Direct_style.Make (Languages) (DirectTypingLTS.Moves)
      (TypingLTS)

  (* A synthesis of a direct-style play, from the contexts of its initial
     position. *)
  let of_direct_style synthesize ~namectxP ~namectxO moves =
    let storectx = IntLang.Storectx.empty in
    let namectxP = Languages.cps_namectx namectxP in
    let namectxO = Languages.cps_namectx namectxO in
    synthesize ~storectx ~namectxP ~namectxO
      (DirectStyle.cps_play
         (plain_position ~storectx ~namectxP ~namectxO)
         moves)

  let client_source_of_direct_style = of_direct_style synthesize_client_source
  let module_source_of_direct_style = of_direct_style synthesize_module_source

  module WithDirectStyleClientSynthesis
      (RunTypingLTS :
        Lts.Typing.LTS
          with module Moves = DirectTypingLTS.Moves
           and type store_ctx = DirectTypingLTS.store_ctx) =
  struct
    include Ogs.Ogslts.MakeWithInit (DirectLang) (RunTypingLTS)

    let synthesize_client_source =
      Some
        (fun position ->
          client_source_of_direct_style
            ~namectxP:(RunTypingLTS.get_namectxP position)
            ~namectxO:(RunTypingLTS.get_namectxO position))
  end
end

(* Both innocence and open composition work only in CPS*)
let check_innocence_in_cps kind =
  if kind.control = DirectStyle && List.mem Innocence kind.restrictions then
    failwith "Innocence is only enforced in CPS."

let check_composition_in_cps kind =
  if kind.control = DirectStyle then
    failwith "Composition is only available in CPS."

(* Direct style is intrinsically well-bracketed: well-bracketing needs no
   enforcement, and visibility is enforced by the stack-based LTS alone. *)
let build_direct_style_lts kind : (module SINGLE_RESULT_LTS_WITH_CLIENT) =
  check_innocence_in_cps kind;
  let module Stack = MakeDefinabilityStack () in
  let module TypingLTS = Stack.DirectTypingLTS in
  let exception_free = List.mem ExceptionFree kind.restrictions in
  let module WithExceptionFree
      (RunTypingLTS :
        Lts.Typing.LTS
          with module Moves = TypingLTS.Moves
           and type store_ctx = TypingLTS.store_ctx) =
  struct
    let lts : (module SINGLE_RESULT_LTS_WITH_CLIENT) =
      if exception_free then
        (module Stack.WithDirectStyleClientSynthesis
                  (Ogs.Exception_free.Make (Stack.DirectLang) (RunTypingLTS)))
      else (module Stack.WithDirectStyleClientSynthesis (RunTypingLTS))
  end in
  if List.mem Visibility kind.restrictions then
    let module Restricted =
      WithExceptionFree (Ogs.Vis_lts.MakeStackBased (TypingLTS)) in
    Restricted.lts
  else
    let module Restricted = WithExceptionFree (TypingLTS) in
    Restricted.lts

(* The CPS stack carries the definability-equipped language, so that the
   interaction can be synthesized back into a client program. *)
let build_cps_lts kind : (module SINGLE_RESULT_LTS_WITH_CLIENT) =
  let module Stack = MakeDefinabilityStack () in
  let module TypingLTS = Stack.TypingLTS in
  let innocence = List.mem Innocence kind.restrictions in
  let exception_free = List.mem ExceptionFree kind.restrictions in
  let module WithInnocence
      (RunTypingLTS :
        Lts.Typing.LTS
          with module Moves = TypingLTS.Moves
           and type store_ctx = TypingLTS.store_ctx) =
  struct
    let lts : (module SINGLE_RESULT_LTS_WITH_CLIENT) =
      match (innocence, exception_free) with
      | (true, true) ->
          (module Stack.WithClientSynthesis
                    (Ogs.Exception_free.Make (Stack.IntLang)
                       (Ogs.Innocence_lts.Make (Stack.IntLang) (RunTypingLTS))))
      | (true, false) ->
          (module Stack.WithClientSynthesis
                    (Ogs.Innocence_lts.Make (Stack.IntLang) (RunTypingLTS)))
      | (false, true) ->
          (module Stack.WithClientSynthesis
                    (Ogs.Exception_free.Make (Stack.IntLang) (RunTypingLTS)))
      | (false, false) -> (module Stack.WithClientSynthesis (RunTypingLTS))
  end in
  match
    ( List.mem WellBracketing kind.restrictions,
      List.mem Visibility kind.restrictions )
  with
  | (false, false) ->
      let module Restricted = WithInnocence (TypingLTS) in
      Restricted.lts
  | (true, false) ->
      let module WBLTS = Ogs.Wblts.Make (TypingLTS.Moves) in
      let module Restricted =
        WithInnocence (Lts.Product_lts.Make (TypingLTS) (WBLTS)) in
      Restricted.lts
  | (false, true) ->
      let module Restricted =
        WithInnocence (Ogs.Vis_lts.MakeNameIndexed (TypingLTS)) in
      Restricted.lts
  | (true, true) ->
      let module WBLTS = Ogs.Wblts.Make (TypingLTS.Moves) in
      let module ProductLTS = Lts.Product_lts.Make (TypingLTS) (WBLTS) in
      let module Restricted =
        WithInnocence (Ogs.Vis_lts.MakeNameIndexed (ProductLTS)) in
      Restricted.lts

(* An arena over a typing LTS with the syntheses of its plays. *)
module MakeArena
    (RunTypingLTS : Lts.Typing.LTS)
    (Syntheses : sig
      val initial_position : Lexing.lexbuf -> RunTypingLTS.position

      val synthesize_module_source :
        RunTypingLTS.position ->
        RunTypingLTS.Moves.pol_move list ->
        string option

      val synthesize_client_source :
        RunTypingLTS.position ->
        RunTypingLTS.Moves.pol_move list ->
        string option
    end) =
struct
  module TypingLTS = RunTypingLTS
  include Syntheses

  let offered_moves ~arena position direction play =
    let keeps_the_play_definable move =
      let play = play @ [ move ] in
      try
        ignore (synthesize_module_source arena play);
        ignore (synthesize_client_source arena play);
        true
      with Failure _ -> false in
    List.filter
      (fun (move, _, _) -> keeps_the_play_definable move)
      (RunTypingLTS.BranchMonad.run
         (RunTypingLTS.generate_moves position direction))
end

(* Both participants being synthesized, visibility and well-bracketing are
   forced here rather than read off the options, which the page locks; the
   control structure is the options'. *)
let build_arena kind : (module SINGLE_RESULT_ARENA) =
  let module Stack = MakeDefinabilityStack () in
  match kind.control with
  | CPS ->
      let module WBLTS = Ogs.Wblts.Make (Stack.TypingLTS.Moves) in
      let module ProductLTS = Lts.Product_lts.Make (Stack.TypingLTS) (WBLTS) in
      let module RunTypingLTS = Ogs.Vis_lts.MakeNameIndexed (ProductLTS) in
      (module MakeArena
                (RunTypingLTS)
                (struct
                  let initial_position signature =
                    RunTypingLTS.init_pas_pos Stack.IntLang.Storectx.empty
                      (Stack.IntLang.get_typed_namectx signature)
                      Stack.Namectx.empty

                  let synthesize_at synthesize position =
                    synthesize
                      ~storectx:(RunTypingLTS.get_storectx position)
                      ~namectxP:(RunTypingLTS.get_namectxP position)
                      ~namectxO:(RunTypingLTS.get_namectxO position)

                  let synthesize_module_source =
                    synthesize_at Stack.synthesize_module_source

                  let synthesize_client_source =
                    synthesize_at Stack.synthesize_client_source
                end))
  | DirectStyle ->
      let module RunTypingLTS =
        Ogs.Vis_lts.MakeStackBased (Stack.DirectTypingLTS) in
      (module MakeArena
                (RunTypingLTS)
                (struct
                  let initial_position signature =
                    RunTypingLTS.init_pas_pos Stack.DirectLang.Storectx.empty
                      (Stack.DirectLang.get_typed_namectx signature)
                      Stack.DirectLang.IEnv.Renaming.Namectx.empty

                  let synthesize_at synthesize position =
                    synthesize
                      ~namectxP:(RunTypingLTS.get_namectxP position)
                      ~namectxO:(RunTypingLTS.get_namectxO position)

                  let synthesize_module_source =
                    synthesize_at Stack.module_source_of_direct_style

                  let synthesize_client_source =
                    synthesize_at Stack.client_source_of_direct_style
                end))

let build_concrete_lts kind : (module SINGLE_RESULT_LTS_WITH_CLIENT) =
  match kind.control with
  | DirectStyle -> build_direct_style_lts kind
  | CPS -> build_cps_lts kind

let build_compose_lts kind : (module SINGLE_RESULT_COMPOSITION_WITH_INIT) =
  check_innocence_in_cps kind;
  check_composition_in_cps kind;
  let (module OpLang) = build_oplang kind in
  let (module IntLang) = build_intlang kind (module OpLang) in
  let module TypingLTS = Ogs.Typing.Make (IntLang) in
  let innocence = List.mem Innocence kind.restrictions in
  let module WithInnocence
      (RunTypingLTS :
        Lts.Typing.LTS
          with module Moves = TypingLTS.Moves
           and type store_ctx = TypingLTS.store_ctx) =
  struct
    let lts : (module SINGLE_RESULT_COMPOSITION_WITH_INIT) =
      if innocence then
        (module Ogs.Compose_lts.Make (IntLang) (TypingLTS)
                  (Ogs.Innocence_lts.Make (IntLang) (RunTypingLTS)))
      else (module Ogs.Compose_lts.Make (IntLang) (TypingLTS) (RunTypingLTS))
  end in
  match
    ( List.mem WellBracketing kind.restrictions,
      List.mem Visibility kind.restrictions,
      kind.control )
  with
  | (false, false, _) ->
      let module Restricted = WithInnocence (TypingLTS) in
      Restricted.lts
  | (true, false, CPS) ->
      let module WBLTS = Ogs.Wblts.Make (TypingLTS.Moves) in
      let module Restricted =
        WithInnocence (Lts.Product_lts.Make (TypingLTS) (WBLTS)) in
      Restricted.lts
  | (false, true, CPS) ->
      let module Restricted =
        WithInnocence (Ogs.Vis_lts.MakeNameIndexed (TypingLTS)) in
      Restricted.lts
  | (true, true, CPS) ->
      let module WBLTS = Ogs.Wblts.Make (TypingLTS.Moves) in
      let module ProductLTS = Lts.Product_lts.Make (TypingLTS) (WBLTS) in
      let module Restricted =
        WithInnocence (Ogs.Vis_lts.MakeNameIndexed (ProductLTS)) in
      Restricted.lts
  (* Direct style is intrinsically well-bracketed: well-bracketing needs no
     enforcement, and visibility is enforced by the stack-based LTS alone. *)
  | (true, false, DirectStyle) ->
      (module Ogs.Compose_lts.Make (IntLang) (TypingLTS) (TypingLTS))
  | (_, true, DirectStyle) ->
      (module Ogs.Compose_lts.Make (IntLang) (TypingLTS)
                (Ogs.Vis_lts.MakeStackBased (TypingLTS)))

let build_symbolic_lts kind : (module MULTI_RESULT_LTS_WITH_INIT) =
  check_innocence_in_cps kind;
  let (module OpLang) = build_oplang_multi kind in
  let (module IntLang) = build_intlang_multi kind (module OpLang) in
  let module TypingLTS = Ogs.Typing.Make (IntLang) in
  let innocence = List.mem Innocence kind.restrictions in
  let module WithInnocence
      (RunTypingLTS :
        Lts.Typing.LTS
          with module Moves = TypingLTS.Moves
           and type store_ctx = TypingLTS.store_ctx) =
  struct
    let lts : (module MULTI_RESULT_LTS_WITH_INIT) =
      if innocence then
        (module Ogs.Ogslts.MakeWithInit
                  (IntLang)
                  (Ogs.Innocence_lts.Make (IntLang) (RunTypingLTS)))
      else (module Ogs.Ogslts.MakeWithInit (IntLang) (RunTypingLTS))
  end in
  match
    ( List.mem WellBracketing kind.restrictions,
      List.mem Visibility kind.restrictions,
      kind.control )
  with
  | (false, false, _) ->
      let module Restricted = WithInnocence (TypingLTS) in
      Restricted.lts
  | (true, false, CPS) ->
      let module WBLTS = Ogs.Wblts.Make (TypingLTS.Moves) in
      let module Restricted =
        WithInnocence (Lts.Product_lts.Make (TypingLTS) (WBLTS)) in
      Restricted.lts
  | (false, true, CPS) ->
      let module Restricted =
        WithInnocence (Ogs.Vis_lts.MakeNameIndexed (TypingLTS)) in
      Restricted.lts
  | (true, true, CPS) ->
      let module WBLTS = Ogs.Wblts.Make (TypingLTS.Moves) in
      let module ProductLTS = Lts.Product_lts.Make (TypingLTS) (WBLTS) in
      let module Restricted =
        WithInnocence (Ogs.Vis_lts.MakeNameIndexed (ProductLTS)) in
      Restricted.lts
  (* Direct style is intrinsically well-bracketed: well-bracketing needs no
     enforcement, and visibility is enforced by the stack-based LTS alone. *)
  | (true, false, DirectStyle) ->
      (module Ogs.Ogslts.MakeWithInit (IntLang) (TypingLTS))
  | (_, true, DirectStyle) ->
      let module TypingLTS = Ogs.Vis_lts.MakeStackBased (TypingLTS) in
      (module Ogs.Ogslts.MakeWithInit (IntLang) (TypingLTS))
