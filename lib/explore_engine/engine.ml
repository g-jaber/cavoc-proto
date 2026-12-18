type mode = Explore | Compare | Compose

module Output = Util.Monad.Output (struct
  type t = string

  let show str = str
end)

(* Choisit un coup : reçoit le numéro de l'étape (depuis 0) et le nombre de
   coups possibles ; renvoie l'indice choisi, ou None pour arrêter. *)
type chooser = step:int -> int -> int option

type hooks = {
  show_move : Lts.Interactive_build.player -> string -> unit;
  show_conf : Yojson.Safe.t -> unit;
  show_moves_list : string list -> unit;
}

type result = {
  steps : int;  (** coups choisis *)
  trace : string list;  (** coups joués, ordre chronologique *)
  choices : int list;  (** indices choisis, ordre chronologique *)
  branching : int list;  (** nombre de coups possibles à chaque étape *)
  outcome : Lts.Interactive_build.outcome option;
  exn : exn option;
  last_conf : Yojson.Safe.t option;
  bug : bool;
}

type runner = { run : chooser:chooser -> hooks:hooks -> result }

let silent_hooks =
  {
    show_move = (fun _ _ -> ());
    show_conf = (fun _ -> ());
    show_moves_list = (fun _ -> ());
  }

let random_chooser ?(max_steps = max_int) state : chooser =
 fun ~step count ->
  if step >= max_steps || count <= 0 then None
  else Some (Random.State.int state count)

let string_of_yojson_move (v : Yojson.Safe.t) =
  match v with
  | `Assoc fields -> (
      match List.assoc_opt "string" fields with
      | Some (`String str) -> str
      | _ ->
          failwith
            "The yojson encoding of the move does not have a string field. \
             Please report.")
  | _ ->
      failwith "The yojson encoding of the move is not an Assoc. Please report."

let run_interaction (type a)
    (module IBuild : Lts.Interactive_build.IBUILD with type conf = a)
    (init_conf : a) ~(chooser : chooser) ~(hooks : hooks) : result =
  let steps = ref 0 in
  let trace = ref [] and choices = ref [] and branching = ref [] in
  let last_conf = ref None and last_player = ref None in
  let outcome_ref = ref None in
  let show_move player move =
    let tag =
      match player with
      | Lts.Interactive_build.Proponent -> "P: "
      | Lts.Interactive_build.Opponent -> "O: " in
    trace := (tag ^ move) :: !trace;
    last_player := Some player;
    hooks.show_move player move in
  let show_conf conf_json =
    last_conf := Some conf_json;
    hooks.show_conf conf_json in
  let show_moves_list l =
    hooks.show_moves_list (List.map string_of_yojson_move l) in
  let get_move n =
    let count = n + 1 in
    branching := count :: !branching;
    match chooser ~step:!steps count with
    | None -> IBuild.UserMonad.return Lts.Interactive_build.Quit
    | Some i ->
        incr steps;
        choices := i :: !choices;
        IBuild.UserMonad.return (Lts.Interactive_build.Chose i) in
  let exn_outcome =
    try
      let open IBuild.UserMonad in
      ignore
        (let* o =
           IBuild.interactive_build ~show_move ~show_conf ~show_moves_list
             ~get_move init_conf in
         outcome_ref := Some o;
         return ());
      None
    with e -> Some e in
  let opponent_last = !last_player = Some Lts.Interactive_build.Opponent in
  let bug =
    Option.is_some exn_outcome
    || (!outcome_ref = Some Lts.Interactive_build.Prop_stopped && opponent_last)
  in
  {
    steps = !steps;
    trace = List.rev !trace;
    choices = List.rev !choices;
    branching = List.rev !branching;
    outcome = !outcome_ref;
    exn = exn_outcome;
    last_conf = !last_conf;
    bug;
  }

let open_lexbuf filename =
  let inBuffer = open_in filename in
  let exprBuffer = Lexing.from_channel inBuffer in
  Lexing.set_filename exprBuffer filename;
  exprBuffer

module MakeRunLts (LTS : Lts.Strategy.LTS with type 'a EvalMonad.r = 'a) =
struct
  include LTS
  module UserMonad = Output

  let choose m =
    UserMonad.return (Lts.Interactive_build.Chose (EvalMonad.run m))
end

(* Parse les fichiers une seule fois et renvoie un runner qui peut être lancé
   plusieurs fois (hypothèse : la configuration initiale est réutilisable). *)
let prepare ~mode ~is_program ~(files : string list) kind_lts : runner =
  let file i = List.nth files i in
  match mode with
  | Explore ->
      let (module LTS) = Lts_kind.build_concrete_lts kind_lts in
      let module RunLts = MakeRunLts (LTS) in
      let module IBuild = Lts.Interactive_build.Make (Output) (RunLts) in
      let init_conf =
        if is_program then begin
          Util.Debug.print_debug "Getting the program";
          LTS.Active (LTS.lexing_init_aconf (open_lexbuf (file 0)))
        end
        else begin
          Util.Debug.print_debug "Getting the module declaration";
          LTS.Passive
            (LTS.lexing_init_pconf
               (open_lexbuf (file 0))
               (open_lexbuf (file 1)))
        end in
      {
        run =
          (fun ~chooser ~hooks ->
            run_interaction (module IBuild) init_conf ~chooser ~hooks);
      }
  | Compare ->
      let (module LTS) = Lts_kind.build_concrete_lts kind_lts in
      let module Synch_LTS = Lts.Synch_lts.Make (LTS) in
      let module RunLts = MakeRunLts (Synch_LTS) in
      let module IBuild = Lts.Interactive_build.Make (Output) (RunLts) in
      let init_conf =
        if is_program then
          Synch_LTS.Active
            (Synch_LTS.lexing_init_aconf
               (open_lexbuf (file 0))
               (open_lexbuf (file 1)))
        else
          Synch_LTS.Passive
            (Synch_LTS.lexing_init_pconf
               ~first_implem:(open_lexbuf (file 0))
               ~second_implem:(open_lexbuf (file 1))
               ~first_sig:(open_lexbuf (file 2))
               ~second_sig:(open_lexbuf (file 2))) in
      {
        run =
          (fun ~chooser ~hooks ->
            run_interaction (module IBuild) init_conf ~chooser ~hooks);
      }
  | Compose ->
      let (module Composition) = Lts_kind.build_compose_lts kind_lts in
      let module RunLts = MakeRunLts (Composition) in
      let module IBuild = Lts.Interactive_build.Make (Output) (RunLts) in
      Util.Debug.print_debug "Getting the two module declarations";
      let init_conf =
        Composition.Passive
          (Composition.lexing_init_pconf
             ~module_implem:(open_lexbuf (file 0))
             ~module_sig:(open_lexbuf (file 1))
             ~client_implem:(open_lexbuf (file 2))
             ~client_sig:(open_lexbuf (file 3))
             ~imported_sig:(open_lexbuf (file 1))) in
      {
        run =
          (fun ~chooser ~hooks ->
            run_interaction (module IBuild) init_conf ~chooser ~hooks);
      }