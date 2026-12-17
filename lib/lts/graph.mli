(** The tree of a strategy, built incrementally: its nodes are the passive
    configurations where Opponent plays. *)
module Make (IntLTS : Strategy.LTS) : sig
  type node
  type graph

  val start_at_passive_conf : IntLTS.passive_conf -> graph * node

  val start_at_active_conf :
    IntLTS.active_conf ->
    graph
    * (IntLTS.TypingLTS.Moves.pol_move * node) IntLTS.EvalMonad.result list
  (** [start_at_active_conf act_conf] lets Proponent play first, and gives its
      replies as {!explore} does. *)

  val passive_conf : graph -> node -> IntLTS.passive_conf

  val opponent_moves : graph -> node -> IntLTS.TypingLTS.Moves.pol_move list
  (** [opponent_moves graph node] lists the Opponent moves at [node], computed
      once for all. *)

  val explore :
    graph ->
    node ->
    int ->
    graph
    * (IntLTS.TypingLTS.Moves.pol_move * node) IntLTS.EvalMonad.result list
  (** [explore graph node i] plays the [i]-th Opponent move at [node] and gives
      the replies of Proponent, each with the new node it leads to; exploring a
      move again gives back the same replies. *)

  val play_leading_to_node :
    graph -> node -> IntLTS.TypingLTS.Moves.pol_move list
  (** [play_leading_to_node graph node] is the play from the root to [node]. *)

  val string_of_graph : graph -> string
  (** [string_of_graph graph] describes [graph] in the DOT language, with the
      names of the moves shown as in the interaction loop. *)
end
