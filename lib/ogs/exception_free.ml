(* This restriction prevents Opponent from raising exceptions *)
module Restriction
    (A_nf : Lang.Interactive.A_NF)
    (TypingLTS :
      Lts.Typing.LTS
        with module Moves.Renaming = A_nf.IEnv.Renaming
         and type Moves.copattern =
          A_nf.abstract_normal_form * A_nf.IEnv.Renaming.Namectx.t) :
  Vis_lts.RESTRICTION with module TypingLTS = TypingLTS = struct
  module TypingLTS = TypingLTS

  type conf = unit [@@deriving to_yojson]

  let pp_conf fmt () = Format.pp_print_string fmt "exception-free"
  let init_active_conf _ _ = ()
  let init_passive_conf _ _ = ()

  let check _ _ () (direction, (a_nf, _)) =
    if direction = TypingLTS.Moves.Input && A_nf.is_raise_a_nf a_nf then None
    else Some ()
end

module Make
    (A_nf : Lang.Interactive.A_NF)
    (TypingLTS :
      Lts.Typing.LTS
        with module Moves.Renaming = A_nf.IEnv.Renaming
         and type Moves.copattern =
          A_nf.abstract_normal_form * A_nf.IEnv.Renaming.Namectx.t) =
  Vis_lts.Make (Restriction (A_nf) (TypingLTS))
