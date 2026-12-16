(* The extra memory represents what a strategy remembers of the play beyond
   its P-view. It is trivial for innocent strategies. *)

module type EXTRA_MEMORY = sig
  type move
  type name
  type namectx
  type renaming

  (* Patterns are the guards used to distinguish the Player moves that are not
     determined by the P-view. *)
  type pattern
  type state

  val initial_state : state

  val guard_of_state : state -> pattern

  (* advance ρ m s returns the state after the Opponent move m,
     with ρ the weakening of its local context. *)
  val advance : renaming -> move -> state -> state

  (* provided_context s returns the context Δ of the Opponent names remembered
     by s, in the order in which they were introduced. *)
  val provided_context : state -> namectx

  (* Taking Δ = provided_context s, then provided_reading s Γₒ : Δ → Γₒ *)
  val provided_reading : state -> namectx -> renaming

  (* provided_levels_at p s returns the names of provided_context s introduced
     by the Opponent move played at the guard p. *)
  val provided_levels_at : pattern -> state -> name list
  val pp_pattern : Format.formatter -> pattern -> unit
  val pp_state : Format.formatter -> state -> unit
end

(* For the memories that do not remember names *)
let no_reads reads body =
  match reads with
  | [] ->
      body (fun _name ->
          failwith "Extra_memory: no name was read. Please report.")
  | _ :: _ -> failwith "Extra_memory: this memory provides no names to read."

module InnocentMachine (Moves : Moves.MOVES) = struct
  type move = Moves.move
  type name = Moves.Renaming.Namectx.Names.name
  type namectx = Moves.Renaming.Namectx.t
  type renaming = Moves.Renaming.t
  type pattern = InnocentGuard
  type state = unit

  let initial_state = ()
  let guard_of_state () = InnocentGuard
  let advance _weakening _o_move () = ()
  let provided_context () = Moves.Renaming.Namectx.empty

  let provided_reading () namectxO =
    Moves.Renaming.tabulate Moves.Renaming.Namectx.empty namectxO Fun.id

  let provided_levels_at InnocentGuard () = []
  let pp_pattern fmt InnocentGuard = Format.pp_print_string fmt "⋄"
  let pp_state fmt () = Format.pp_print_string fmt "⋄"
end

module ClockMachine (Moves : Moves.MOVES) = struct
  type move = Moves.move
  type name = Moves.Renaming.Namectx.Names.name
  type namectx = Moves.Renaming.Namectx.t
  type renaming = Moves.Renaming.t
  type pattern = ClockAt of int
  type state = int

  let initial_state = 0
  let guard_of_state clock = ClockAt clock
  let advance _weakening _o_move clock = clock + 1
  let provided_context _clock = Moves.Renaming.Namectx.empty

  let provided_reading _clock namectxO =
    Moves.Renaming.tabulate Moves.Renaming.Namectx.empty namectxO Fun.id

  let provided_levels_at (ClockAt _) _clock = []
  let pp_pattern fmt (ClockAt clock) = Format.fprintf fmt "#%d" clock
  let pp_state fmt clock = Format.fprintf fmt "#%d" clock
end

(* The memory for higher-order store, that contains the names introduced by
   each Opponent move. *)
module HOSMachine (Moves : Moves.MOVES) = struct
  type move = Moves.move
  type name = Moves.Renaming.Namectx.Names.name
  type namectx = Moves.Renaming.Namectx.t
  type renaming = Moves.Renaming.t
  type pattern = ClockAt of int

  type state = {
    clock: int;
    provided_per_move: (name * Moves.Renaming.Namectx.typ) list list;
  }

  let initial_state = { clock= 0; provided_per_move= [] }
  let guard_of_state state = ClockAt state.clock

  (* Continuation names cannot be stored in references, so we ignore them *)
  let provided_of_move weakening o_move =
    let local_namectx = Moves.get_namectx o_move in
    List.filter
      (fun (ambient_name, _typ) ->
        not (Moves.Renaming.Namectx.Names.is_cname ambient_name))
      (List.map2
         (fun ambient_name local_name ->
           ( ambient_name,
             Moves.Renaming.Namectx.lookup_exn local_namectx local_name ))
         (Moves.fresh_names weakening o_move)
         (Moves.Renaming.Namectx.get_names local_namectx))

  let advance weakening o_move state =
    {
      clock= state.clock + 1;
      provided_per_move=
        state.provided_per_move @ [ provided_of_move weakening o_move ];
    }

  let provided_context state =
    List.fold_left
      (fun namectx (_ambient_name, typ) ->
        snd (Moves.Renaming.Namectx.add_fresh namectx "" typ))
      Moves.Renaming.Namectx.empty
      (List.concat state.provided_per_move)

  let provided_reading state namectxO =
    let provided_context = provided_context state in
    let ambient_names =
      List.combine
        (Moves.Renaming.Namectx.get_names provided_context)
        (List.map fst (List.concat state.provided_per_move)) in
    Moves.Renaming.tabulate provided_context namectxO (fun level ->
        List.assoc level ambient_names)

  (* The n-th list contains the names introduced by the move of clock n *)
  let provided_levels_at (ClockAt clock) state =
    let rec block_at clock levels = function
      | [] ->
          failwith
            "HOSMachine.provided_levels_at: the guard is beyond the recording. \
             Please report."
      | provided_by_move :: later_moves ->
          let size = List.length provided_by_move in
          if clock = 0 then List.filteri (fun index _ -> index < size) levels
          else
            block_at (clock - 1)
              (List.filteri (fun index _ -> index >= size) levels)
              later_moves in
    block_at clock
      (Moves.Renaming.Namectx.get_names (provided_context state))
      state.provided_per_move

  let pp_pattern fmt (ClockAt clock) = Format.fprintf fmt "#%d" clock

  let pp_state fmt state =
    let pp_provided fmt (name, _typ) =
      Moves.Renaming.Namectx.Names.pp_name fmt name in
    Format.fprintf fmt "@[#%d providing %a@]" state.clock
      (Format.pp_print_list
         ~pp_sep:(fun fmt () -> Format.pp_print_string fmt ", ")
         pp_provided)
      (List.concat state.provided_per_move)
end
