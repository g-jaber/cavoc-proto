(* Strategies are represented as view functions, i.e. partial maps from
   P-views, Opponent moves and guards of the extra memory to Player moves. *)

module type VIEWFUNCTION = sig
  module TypingLTS : Typing.LTS
  module Play : module type of Play.Make (TypingLTS)
  module View : module type of View.Make (TypingLTS.Moves.Renaming)

  module ExtraMemory :
    Extra_memory.EXTRA_MEMORY
      with type move = TypingLTS.Moves.move
       and type name = TypingLTS.Moves.Renaming.Namectx.Names.name
       and type namectx = TypingLTS.Moves.Renaming.Namectx.t
       and type renaming = TypingLTS.Moves.Renaming.t

  type op_move = { o: TypingLTS.Moves.move; p: TypingLTS.Moves.move }
  type view_play = op_move list

  val pp_view_play : Format.formatter -> view_play -> unit

  (* The pointed view of a Player name is the P-view when it was introduced.
     o_support is the thinning of the Opponent names of this P-view
     into the Opponent context. *)
  type pointed_view = {
    view_play: view_play;
    subject: TypingLTS.Moves.Renaming.Namectx.Names.name;
    o_support: View.t;
  }

  val pp_pointed_view : Format.formatter -> pointed_view -> unit
  val pointed_view_to_yojson : pointed_view -> Yojson.Safe.t

  (* The argument of the view function: a P-view, an Opponent move on the name
     subject of this P-view, and a guard of the extra memory. *)
  type argument = {
    view_play: view_play;
    subject: TypingLTS.Moves.Renaming.Namectx.Names.name;
    pattern: TypingLTS.Moves.move;
    guard: ExtraMemory.pattern;
  }

  val pp_argument : Format.formatter -> argument -> unit

  (* the abstract type for the view function *)
  type t

  val empty : t
  val pp : Format.formatter -> t -> unit
  val to_yojson : t -> Yojson.Safe.t

  (* initial_pointed_view Γₒ n returns the empty P-view pointed at n *)
  val initial_pointed_view :
    TypingLTS.Moves.Renaming.Namectx.t ->
    TypingLTS.Moves.Renaming.Namectx.Names.name ->
    pointed_view

  (* The view function built so far, with the pointed view of each Player name
     and the extra memory *)
  type recording = {
    view_function: t;
    pointed_views:
      (TypingLTS.Moves.Renaming.Namectx.Names.name, pointed_view) Util.Pmap.pmap;
    memory: ExtraMemory.state;
    initial_namectxP: TypingLTS.Moves.Renaming.Namectx.t;
  }

  val pp_recording : Format.formatter -> recording -> unit
  val recording_to_yojson : recording -> Yojson.Safe.t

  (* initial_recording Γₚ Γₒ returns the recording of the empty play *)
  val initial_recording :
    TypingLTS.Moves.Renaming.Namectx.t ->
    TypingLTS.Moves.Renaming.Namectx.t ->
    recording

  (* An Opponent move seen as an argument of the view function,
     with the two renamings used to localize the Player move answering to it. *)
  type localized_opponent_move = {
    argument: argument;
    o_support: View.t;
    provided_reading: TypingLTS.Moves.Renaming.t;
  }

  (* localize_opponent_step r Γₒ ρ m returns the localization of m and the
     recording updated with m, with Γₒ the Opponent context after m
     and ρ the weakening of its local context. *)
  val localize_opponent_step :
    recording ->
    TypingLTS.Moves.Renaming.Namectx.t ->
    TypingLTS.Moves.Renaming.t ->
    TypingLTS.Moves.move ->
    localized_opponent_move * recording

  (* record_player_step returns None when a different Player move is already
     recorded for this argument. *)
  val record_player_step :
    recording ->
    localized_opponent_move ->
    TypingLTS.Moves.Renaming.t ->
    TypingLTS.Moves.move ->
    recording option

  (* localize_incoming_move renames the subject of the move to the one of the
     pointed view. We suppose that the move has no other free names. *)
  val localize_incoming_move :
    pointed_view -> TypingLTS.Moves.move -> TypingLTS.Moves.move

  (* localize_player_move ρ σ m renames the free names of m using the inverse
     of the o_support ρ, and the inverse of the provided_reading σ for the names
     that are not in the view. *)
  val localize_player_move :
    View.t ->
    TypingLTS.Moves.Renaming.t ->
    TypingLTS.Moves.move ->
    TypingLTS.Moves.move

  (* instantiate_player_move ρ σ is the inverse of localize_player_move ρ σ.
     It returns None when a name is neither in the domain of ρ nor of σ. *)
  val instantiate_player_move :
    View.t ->
    TypingLTS.Moves.Renaming.t ->
    TypingLTS.Moves.move ->
    TypingLTS.Moves.move option

  (* The guards are only used when different Player moves are recorded for the
     same P-view and the same Opponent move. *)
  val player_move_at :
    t ->
    view_play ->
    TypingLTS.Moves.Renaming.Namectx.Names.name ->
    TypingLTS.Moves.move ->
    ExtraMemory.state ->
    TypingLTS.Moves.move option

  (* guarded_branches_at f V n returns the restriction of f to the P-view V
     pointed at n, as a map from Opponent moves to guarded Player moves. *)
  val guarded_branches_at :
    t ->
    view_play ->
    TypingLTS.Moves.Renaming.Namectx.Names.name ->
    ( TypingLTS.Moves.move,
      (ExtraMemory.pattern, TypingLTS.Moves.move) Util.Pmap.pmap )
    Util.Pmap.pmap

  (* We suppose that the Player moves do not depend on the guards *)
  val innocent_branches_at :
    t ->
    view_play ->
    TypingLTS.Moves.Renaming.Namectx.Names.name ->
    (TypingLTS.Moves.move, TypingLTS.Moves.move) Util.Pmap.pmap

  (* player_context_of_view Γₚ V returns Γₚ extended with the names introduced
     by the Player moves of V *)
  val player_context_of_view :
    TypingLTS.Moves.Renaming.Namectx.t ->
    view_play ->
    TypingLTS.Moves.Renaming.Namectx.t

  (* opponent_context_of_view Γₒ V returns Γₒ extended with the names introduced
     by the Opponent moves of V *)
  val opponent_context_of_view :
    TypingLTS.Moves.Renaming.Namectx.t ->
    view_play ->
    TypingLTS.Moves.Renaming.Namectx.t

  (* fresh_names_weakening Γₚ V m : Δ → player_context_of_view Γₚ V + Δ,
     with Δ the local context of m *)
  val fresh_names_weakening :
    TypingLTS.Moves.Renaming.Namectx.t ->
    view_play ->
    TypingLTS.Moves.move ->
    TypingLTS.Moves.Renaming.t

  (* add_player_move fails when a different Player move is already recorded for
     this argument. *)
  val add_player_move : t -> argument -> TypingLTS.Moves.move -> t

  (* add_play also returns the extra memory at the end of the play *)
  val add_play : t -> Play.t -> t * ExtraMemory.state
end

module Make
    (A_nf : Lang.Interactive.A_NF)
    (TypingLTS :
      Typing.LTS
        with module Moves.Renaming = A_nf.IEnv.Renaming
         and type Moves.copattern =
          A_nf.abstract_normal_form * A_nf.IEnv.Renaming.Namectx.t)
    (ExtraMemory :
      Extra_memory.EXTRA_MEMORY
        with type move = TypingLTS.Moves.move
         and type name = TypingLTS.Moves.Renaming.Namectx.Names.name
         and type namectx = TypingLTS.Moves.Renaming.Namectx.t
         and type renaming = TypingLTS.Moves.Renaming.t) :
  VIEWFUNCTION
    with module TypingLTS = TypingLTS
     and module ExtraMemory = ExtraMemory = struct
  module TypingLTS = TypingLTS
  module ExtraMemory = ExtraMemory
  module Moves = TypingLTS.Moves
  module Renaming = Moves.Renaming
  module Namectx = Renaming.Namectx
  module Play = Play.Make (TypingLTS)
  module View = View.Make (Moves.Renaming)

  type op_move = { o: Moves.move; p: Moves.move }
  type view_play = op_move list

  let pp_op_move fmt op_move =
    Format.fprintf fmt "%a ↦ %a" Moves.pp_move op_move.o Moves.pp_move op_move.p

  let pp_view_play fmt = function
    | [] -> Format.pp_print_string fmt "ε"
    | view_play ->
        let pp_sep fmt () = Format.fprintf fmt "@ · " in
        Format.fprintf fmt "@[%a@]"
          (Format.pp_print_list ~pp_sep pp_op_move)
          view_play

  type pointed_view = {
    view_play: view_play;
    subject: Namectx.Names.name;
    o_support: View.t;
  }

  let pp_pointed_view fmt pointed_view =
    Format.fprintf fmt "@[⟨%a in %a |@, O: %a⟩@]" Namectx.Names.pp_name
      pointed_view.subject pp_view_play pointed_view.view_play Moves.Renaming.pp
      pointed_view.o_support

  let pointed_view_to_yojson pointed_view =
    `Assoc
      [
        ( "viewPlay",
          `List
            (List.map
               (fun op_move ->
                 `Assoc
                   [
                     ("o", Moves.move_to_yojson op_move.o);
                     ("p", Moves.move_to_yojson op_move.p);
                   ])
               pointed_view.view_play) );
        ("subject", Namectx.Names.name_to_yojson pointed_view.subject);
        ("oSupport", View.to_yojson pointed_view.o_support);
      ]

  type argument = {
    view_play: view_play;
    subject: Namectx.Names.name;
    pattern: Moves.move;
    guard: ExtraMemory.pattern;
  }

  type t = (argument, Moves.move) Util.Pmap.pmap

  let empty = Util.Pmap.empty

  let pp_argument fmt argument =
    Format.fprintf fmt "(%a, %a, %a, %a)" pp_view_play argument.view_play
      Namectx.Names.pp_name argument.subject Moves.pp_move argument.pattern
      ExtraMemory.pp_pattern argument.guard

  let pp fmt strategy =
    let pp_empty fmt () = Format.pp_print_string fmt "⋅" in
    let pp_p_view fmt (argument, player_move) =
      Format.fprintf fmt "@[%a ↦ %a@]" pp_argument argument Moves.pp_move
        player_move in
    Util.Pmap.pp_pmap ~pp_empty pp_p_view fmt strategy

  let to_yojson strategy =
    `List
      (List.map
         (fun (argument, player_move) ->
           `Assoc
             [
               ("argument", `String (Format.asprintf "%a" pp_argument argument));
               ("playerMove", Moves.move_to_yojson player_move);
             ])
         (Util.Pmap.to_list strategy))

  let initial_pointed_view namectxO name =
    { view_play= []; subject= name; o_support= Moves.Renaming.id namectxO }

  let localize_incoming_move (pointed_view : pointed_view) (move : Moves.move) :
      Moves.move =
    let ambient_subject = Moves.get_subject_name move in
    let remap name =
      if name = ambient_subject then pointed_view.subject
      else
        Util.Error.failwithf
          "View_function: the name %a occurs free besides the subject %a; a \
           polymorphic name given back is outside the fragment."
          Namectx.Names.pp_name name Namectx.Names.pp_name ambient_subject in
    Moves.erase_display_hints (Moves.map_free_names remap move)

  (* The provided names are put after the Opponent names of the view *)
  let provided_context_weakening o_support provided_context =
    Moves.Renaming.weak_r provided_context (Moves.Renaming.dom o_support)

  let localize_player_move o_support provided_reading (move : Moves.move) :
      Moves.move =
    let weakening =
      provided_context_weakening o_support (Moves.Renaming.dom provided_reading)
    in
    let convert name =
      match Moves.Renaming.lookup_inv o_support name with
      | Some level -> level
      | None -> begin
          match Moves.Renaming.lookup_inv provided_reading name with
          | Some provided_level ->
              Moves.Renaming.lookup weakening provided_level
          | None ->
              Util.Error.failwithf
                "View_function: the name %a is neither in the view nor \
                 provided; outside the fragment."
                Namectx.Names.pp_name name
        end in
    Moves.erase_display_hints (Moves.map_free_names convert move)

  let instantiate_player_move o_support provided_reading (move : Moves.move) =
    let weakening =
      provided_context_weakening o_support (Moves.Renaming.dom provided_reading)
    in
    let missing = ref false in
    let instantiate level =
      if Moves.Renaming.is_in_dom o_support level then
        Moves.Renaming.lookup o_support level
      else
        match Moves.Renaming.lookup_inv weakening level with
        | Some provided_level ->
            Moves.Renaming.lookup provided_reading provided_level
        | None ->
            missing := true;
            level in
    let instantiated = Moves.map_free_names instantiate move in
    if !missing then None else Some instantiated

  let guarded_branches_at strategy view_play subject =
    Util.Pmap.fold
      (fun curried ((argument : argument), player_move) ->
        if argument.view_play = view_play && argument.subject = subject then
          let at_pattern =
            Option.value ~default:Util.Pmap.empty
              (Util.Pmap.lookup argument.pattern curried) in
          Util.Pmap.modadd
            ( argument.pattern,
              Util.Pmap.modadd (argument.guard, player_move) at_pattern )
            curried
        else curried)
      Util.Pmap.empty strategy

  let agreeing_player_move guarded_player_moves =
    match Util.Pmap.codom guarded_player_moves with
    | [] -> None
    | player_move :: others ->
        if List.for_all (( = ) player_move) others then Some player_move
        else None

  let player_move_at strategy view_play subject pattern state =
    let guarded_player_moves =
      Option.value ~default:Util.Pmap.empty
        (Util.Pmap.lookup pattern
           (guarded_branches_at strategy view_play subject)) in
    match agreeing_player_move guarded_player_moves with
    | Some player_move -> Some player_move
    | None ->
        Util.Pmap.lookup (ExtraMemory.guard_of_state state) guarded_player_moves

  let innocent_branches_at strategy view_play subject =
    Util.Pmap.map
      (fun (pattern, guarded_player_moves) ->
        match agreeing_player_move guarded_player_moves with
        | Some player_move -> (pattern, player_move)
        | None ->
            Util.Error.failwithf
              "View_function.innocent_branches_at: the P-views at the pattern \
               %a disagree; the strategy is not innocent there."
              Moves.pp_move pattern)
      (guarded_branches_at strategy view_play subject)

  let try_add_player_move strategy argument player_move =
    match Util.Pmap.lookup argument strategy with
    | Some recorded -> if recorded = player_move then Some strategy else None
    | None -> Some (Util.Pmap.modadd (argument, player_move) strategy)

  let conflict_message =
    "View_function.add_player_move: conflicting Player moves at the same \
     argument"

  let add_player_move strategy argument player_move =
    match try_add_player_move strategy argument player_move with
    | Some strategy -> strategy
    | None -> failwith conflict_message

  let player_context_of_view initial_namectxP view_play =
    List.fold_left
      (fun context op_move ->
        Namectx.concat context (Moves.get_namectx op_move.p))
      (Namectx.erase_display_hints initial_namectxP)
      view_play

  let opponent_context_of_view initial_namectxO view_play =
    List.fold_left
      (fun context op_move ->
        Namectx.concat context (Moves.get_namectx op_move.o))
      (Namectx.erase_display_hints initial_namectxO)
      view_play

  let fresh_names_weakening initial_namectxP view_play move =
    Renaming.weak_r (Moves.get_namectx move)
      (player_context_of_view initial_namectxP view_play)

  type recording = {
    view_function: t;
    pointed_views: (Namectx.Names.name, pointed_view) Util.Pmap.pmap;
    memory: ExtraMemory.state;
    initial_namectxP: Namectx.t;
  }

  let pp_pointed_views fmt pointed_views =
    let pp_empty fmt () = Format.pp_print_string fmt "⋅" in
    let pp_binding fmt (name, pointed_view) =
      Format.fprintf fmt "%a ↦ %a" Namectx.Names.pp_name name pp_pointed_view
        pointed_view in
    Util.Pmap.pp_pmap ~pp_empty pp_binding fmt pointed_views

  let pp_recording fmt recording =
    Format.fprintf fmt "@[⟨%a |@, Pointed views: %a |@, Memory: %a⟩@]" pp
      recording.view_function pp_pointed_views recording.pointed_views
      ExtraMemory.pp_state recording.memory

  let recording_to_yojson recording =
    `Assoc
      [
        ("viewFunction", to_yojson recording.view_function);
        ( "pointedViews",
          `Assoc
            (List.map
               (fun (name, pointed_view) ->
                 ( Namectx.Names.string_of_name name,
                   pointed_view_to_yojson pointed_view ))
               (Util.Pmap.to_list recording.pointed_views)) );
        ( "memory",
          `String (Format.asprintf "%a" ExtraMemory.pp_state recording.memory)
        );
      ]

  let initial_recording namectxP namectxO =
    {
      view_function= empty;
      pointed_views=
        Util.Pmap.list_to_pmap
          (List.map
             (fun name -> (name, initial_pointed_view namectxO name))
             (Namectx.get_names namectxP));
      memory= ExtraMemory.initial_state;
      initial_namectxP= namectxP;
    }

  type localized_opponent_move = {
    argument: argument;
    o_support: View.t;
    provided_reading: Moves.Renaming.t;
  }

  let localize_opponent_step recording mid_namectxO weakening opponent_move =
    let ambient_subject = Moves.get_subject_name opponent_move in
    let pointed_view =
      match Util.Pmap.lookup ambient_subject recording.pointed_views with
      | Some (pointed_view : pointed_view) -> pointed_view
      | None ->
          Util.Error.failwithf
            "View_function: the name %a has no pointed view. Please report."
            Namectx.Names.pp_name ambient_subject in
    let o_support =
      View.restore_view pointed_view.o_support mid_namectxO
        (Moves.fresh_names weakening opponent_move) in
    ( {
        argument=
          {
            view_play= pointed_view.view_play;
            subject= pointed_view.subject;
            pattern= localize_incoming_move pointed_view opponent_move;
            guard= ExtraMemory.guard_of_state recording.memory;
          };
        o_support;
        provided_reading=
          ExtraMemory.provided_reading recording.memory mid_namectxO;
      },
      {
        recording with
        memory= ExtraMemory.advance weakening opponent_move recording.memory;
      } )

  let record_player_step recording localized weakening ambient_player_move =
    let player_move =
      localize_player_move localized.o_support localized.provided_reading
        ambient_player_move in
    Option.map
      (fun view_function ->
        let view_play = localized.argument.view_play in
        let extended_view =
          view_play @ [ { o= localized.argument.pattern; p= player_move } ]
        in
        let fresh_pointed_views =
          List.map2
            (fun ambient_name view_level ->
              ( ambient_name,
                {
                  view_play= extended_view;
                  subject= view_level;
                  o_support= localized.o_support;
                } ))
            (Moves.fresh_names weakening ambient_player_move)
            (Moves.fresh_names
               (fresh_names_weakening recording.initial_namectxP view_play
                  player_move)
               player_move) in
        {
          recording with
          view_function;
          pointed_views=
            Util.Pmap.concat recording.pointed_views
              (Util.Pmap.list_to_pmap fresh_pointed_views);
        })
      (try_add_player_move recording.view_function localized.argument
         player_move)

  let add_play strategy play =
    let initial_position = Play.initial_position play in
    let rec insert_op_moves recording play =
      match Play.opponent_step play with
      | None -> (recording.view_function, recording.memory)
      | Some (opponent_step, rest) -> (
          let (player_step, rest) = Play.player_step rest in
          let (localized, recording) =
            localize_opponent_step recording
              (TypingLTS.get_namectxO opponent_step.target)
              opponent_step.weakening opponent_step.move in
          match
            record_player_step recording localized player_step.weakening
              player_step.move
          with
          | Some recording -> insert_op_moves recording rest
          | None -> failwith conflict_message) in
    insert_op_moves
      {
        (initial_recording
           (TypingLTS.get_namectxP initial_position)
           (TypingLTS.get_namectxO initial_position))
        with
        view_function= strategy;
      }
      play
end

(* The following functor creates a module of type Interactive.LANG
   whose stores contain a view function. *)
module MakeLang
    (A_nf : Lang.Interactive.TYPED_A_NF)
    (ViewFunction :
      VIEWFUNCTION
        with type TypingLTS.Moves.copattern =
          A_nf.abstract_normal_form * A_nf.IEnv.Renaming.Namectx.t
         and module TypingLTS.Moves.Renaming = A_nf.IEnv.Renaming
         and module TypingLTS.BranchMonad = A_nf.BranchMonad
         and type TypingLTS.store_ctx = A_nf.Storectx.t)
    (EvalMonad : Util.Monad.RUNNABLE) =
struct
  module Strategy = struct
    module TypingLTS = ViewFunction.TypingLTS
    module Moves = TypingLTS.Moves
    module Renaming = Moves.Renaming

    type abstract_normal_form = A_nf.abstract_normal_form

    type t = {
      view_function: ViewFunction.t; (* immutable during the run *)
      initial_namectxP: Renaming.Namectx.t;
      memory: ViewFunction.ExtraMemory.state;
    }

    let pp fmt strategy =
      Format.fprintf fmt "@[⟨%a |@, Memory: %a⟩@]" ViewFunction.pp
        strategy.view_function ViewFunction.ExtraMemory.pp_state strategy.memory

    type value = ViewFunction.pointed_view

    let pp_value = ViewFunction.pp_pointed_view
    let value_to_yojson = ViewFunction.pointed_view_to_yojson

    (* We do not weaken these names, since the Player context is empty before
       the initial move *)
    let initial_values _strategy namectxO local_namectx =
      List.map
        (ViewFunction.initial_pointed_view namectxO)
        (Renaming.Namectx.get_names local_namectx)

    let answer strategy subject_view namectxO weakening move =
      let pattern = ViewFunction.localize_incoming_move subject_view move in
      let o_support =
        ViewFunction.View.restore_view subject_view.ViewFunction.o_support
          namectxO
          (Moves.fresh_names weakening move) in
      Option.bind
        (ViewFunction.player_move_at strategy.view_function
           subject_view.ViewFunction.view_play subject_view.ViewFunction.subject
           pattern strategy.memory) (fun player_move ->
          Option.map
            (fun (instantiated_player_move : Moves.move) ->
              let extended_view =
                subject_view.ViewFunction.view_play
                @ [ { ViewFunction.o= pattern; p= player_move } ] in
              let pointed_views =
                List.map
                  (fun view_level ->
                    {
                      ViewFunction.view_play= extended_view;
                      subject= view_level;
                      o_support;
                    })
                  (Moves.fresh_names
                     (ViewFunction.fresh_names_weakening
                        strategy.initial_namectxP
                        subject_view.ViewFunction.view_play player_move)
                     instantiated_player_move) in
              ( instantiated_player_move,
                pointed_views,
                {
                  strategy with
                  memory=
                    ViewFunction.ExtraMemory.advance weakening move
                      strategy.memory;
                } ))
            (ViewFunction.instantiate_player_move o_support
               (ViewFunction.ExtraMemory.provided_reading strategy.memory
                  namectxO)
               player_move))
  end

  include
    Strategy_language.Make (A_nf) (ViewFunction.TypingLTS) (Strategy)
      (EvalMonad)

  let initial_store view_function position =
    initial_store
      {
        Strategy.view_function;
        initial_namectxP= ViewFunction.TypingLTS.get_namectxP position;
        memory= ViewFunction.ExtraMemory.initial_state;
      }
      position
end
