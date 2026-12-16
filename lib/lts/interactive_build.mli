(** The [Interactive_build] module contains the main interaction loop of the
    prototype. *)

(** The answer of the user to a callback of the interaction loop. *)
type 'a user_action =
  | Chose of 'a
  | Back  (** The user goes back to their previous move. *)
  | Quit  (** The user has left the game. *)

(** The reason why the interaction has stopped. *)
type outcome =
  | Prop_stopped  (** Proponent (i.e. the module) has stopped playing. *)
  | Prop_diverges
  | User_quit  (** Opponent (i.e. the user) has left the game. *)

val string_of_outcome : outcome -> string

type player = Proponent | Opponent

module type IBUILD = sig
  module UserMonad : Util.Monad.MONAD
  (** [UserMonad] is the monad used to interact with the user. The backend does
      not impose any restriction on this monad, it is only here because it could
      be needed by some of the callbacks passed to {!val: interactive_build}. *)

  type conf

  type pol_move

  val interactive_build :
    ?record_move:(pol_move -> unit) ->
    ?undo_moves:(int -> unit) ->
    show_move:(player -> string -> unit) ->
    show_outcome:(outcome -> unit) ->
    show_conf:(Yojson.Safe.t -> unit) ->
    show_moves_list:(Yojson.Safe.t list -> unit) ->
    (* the argument of get_move is the index of the last move *)
    get_move:(int -> int user_action UserMonad.m) ->
    conf ->
    outcome UserMonad.m
  (** [interactive_build] starts the interaction loop. The environment is
      expected to provide callbacks to be called at different stages of the
      interaction.

      @param show_move
        display a textual representation of the move after each turn, together
        with the {!type:player} who made it.
      @param show_outcome
        display why Proponent has stopped, after which the user is offered no
        move, so that they can only go back or quit.
      @param show_conf display the current configuration after each turn
      @param show_moves_list
        display the list of possibles moves when it's the user's turn.
      @param get_move
        returns the move choosen by the user, or {!constructor:Quit} if they
        chose to leave the game instead.
      @param undo_moves
        called with the number of moves removed from the play by going back.
      @param record_move
        called on each move of the play, in order.

      @return the reason why the interaction has stopped. *)
end

(** [RUN_LTS] is used by {!module: Make} to signify that it accepts any
    {{!module-type: Strategy.LTS}LTS}, provided that the LTS is capable of
    resolving non-determinism caused by an interpreter returning multiple
    {{!type: Strategy.LTS.passive_conf}passive configurations}.

    Since resolving non-determinism may require some action of the user, the
    monad {!module: RUN_LTS.UserMonad} is required.

    See {!val: Strategy.LTS.p_trans} See {!module: IBUILD.UserMonad} *)
module type RUN_LTS = sig
  include Strategy.LTS
  module UserMonad : Util.Monad.MONAD

  val choose :
    (TypingLTS.Moves.pol_move * passive_conf) EvalMonad.m ->
    (TypingLTS.Moves.pol_move * passive_conf) EvalMonad.result user_action
    UserMonad.m
end

module Make : functor
  (UserMonad : Util.Monad.MONAD)
  (IntLTS : RUN_LTS with module UserMonad = UserMonad)
  ->
  IBUILD
    with module UserMonad = UserMonad
     and type conf = IntLTS.conf
     and type pol_move = IntLTS.TypingLTS.Moves.pol_move
