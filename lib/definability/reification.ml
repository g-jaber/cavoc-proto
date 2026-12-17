(* The reification of the states and moves of an extra memory into terms of the
   programming language *)
module type REIFICATION = sig
  type move
  type name
  type pattern
  type state
  type oplang_store
  type oplang_term
  type oplang_pattern
  type oplang_value

  val reify_state : state -> oplang_store

  (* Evaluating reify_advance o in the store reify_state s yields the store
     reify_state (advance o s). The state it receives is the final state of the
     play *)
  val reify_advance :
    move -> pattern -> (name -> oplang_value) -> state -> oplang_term

  val reify_pattern : pattern -> oplang_pattern

  (* reify_reads ns s body binds around body the provided names ns read by a
     Player move, and gives their values to body *)
  val reify_reads :
    name list -> state -> ((name -> oplang_value) -> oplang_term) -> oplang_term

  (* reify_store_declarations s returns the cells of s with their initial
     values *)
  val reify_store_declarations : state -> oplang_store

  (* reify_state_reading returns a term whose value in the store reify_state s
     is matched by reify_pattern (guard_of_state s) *)
  val reify_state_reading : state -> oplang_term option
end
