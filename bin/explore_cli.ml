type mode =
  | Explore
  (* id 0 *)
  | Compare
  (* id 1 *)
  | Compose (* id 2 *)

(*
type kind_exe =
  | Prog of string
  | Module of (string*string)
*)

let number_filename = ref 0
let filename1 = ref ""
let filename2 = ref ""
let filename3 = ref ""
let filename4 = ref ""
let is_program = ref false
let enable_wb = ref true
let enable_cps = ref true
let enable_visibility = ref false
let enable_innocence = ref false
let generate_tree = ref false
let is_mode = ref Explore
let is_compare = ref false
let is_compose = ref false
(* None: interactive mode; Some n: automated mode with n random steps *)
let steps : int option ref = ref None

let speclist =
  [
    ("-debug", Arg.Set Util.Debug.debug_mode, "Debug mode");
    ("-generate-tree", Arg.Set generate_tree, "Generate the normal-form tree");
    ( "-steps",
      Arg.Int
        (fun n ->
          if n < 0 then
            Util.Error.fail_error "Error: -steps expects a non-negative integer."
          else steps := Some n),
      "Run automatically for N steps, playing random moves (no user input)." );
    ("-compare", Arg.Set is_compare, "Compare the two modules or programs");
    ( "-compose",
      Arg.Set is_compose,
      "Compose two modules: the first provides the shared interface, the \
       second is its client and the only one whose signature is public." );
    ("-program", Arg.Set is_program, "Provide a program rather than a module.");
    ( "-no-wb",
      Arg.Clear enable_wb,
      "Disable the well-bracketing enforcement of the interaction." );
    ( "-vis",
      Arg.Set enable_visibility,
      "Enable the visibility enforcement of the interaction" );
    ( "-innocence",
      Arg.Set enable_innocence,
      "Enable the innocence enforcement of the Opponent, in cps style only." );
    ( "-no-cps",
      Tuple [ Arg.Clear enable_cps; Arg.Clear enable_wb ],
      "Use a representation of actions as calls and return rather than in cps \
       style. This is incompatible with both visibility restriction and open \
       composition." );
  ]

let usage_msg =
  "Usage: explore filename.ml filename.mli [options]\n\
  \       explore -compare first.ml second.ml shared.mli [options]\n\
  \       explore filename.ml filename.mli -steps N [options]\n\
  \       explore -compose module.ml module.mli client.ml client.mli [options]"

let generate_kind_lts () =
  let open Lts_kind in
  let oplang = RefML in
  let control = if !enable_cps then CPS else DirectStyle in
  let restrictions = if !enable_wb then [ WellBracketing ] else [] in
  let restrictions =
    if !enable_visibility then Visibility :: restrictions else restrictions
  in
  let restrictions =
    if !enable_innocence then Innocence :: restrictions else restrictions in
  { oplang; symbolic= false; control; restrictions }

let fix_mode () =
  match (!is_compare, !is_compose) with
  | (false, false) -> is_mode := Explore
  | (true, false) -> is_mode := Compare
  | (false, true) -> is_mode := Compose
  | (true, true) ->
      failwith
        "Error: the mode Compare and Compose are both set to true. Please \
         report"

let get_filename str =
  match !number_filename with
  | 0 ->
      filename1 := str;
      number_filename := !number_filename + 1
  | 1 ->
      filename2 := str;
      number_filename := !number_filename + 1
  | 2 ->
      filename3 := str;
      number_filename := !number_filename + 1
  | 3 ->
      filename4 := str;
      number_filename := !number_filename + 1
  | _ ->
      Util.Error.fail_error
        ("Error: too many filenames have been provided. \n" ^ usage_msg)

let get_number_filename () =
  match (!is_mode, !is_program) with
  | (Explore, false) -> 2
  | (Explore, true) -> 1 (* no mli *)
  | (Compare, false) -> 3 (* one common mli for both modules *)
  | (Compare, true) -> 2 (* no mli *)
  (* Composition links two modules through a signature, so each needs its
     own: the first's is the shared interface, the second's is public. *)
  | (Compose, false) -> 4
  | (Compose, true) ->
      Util.Error.fail_error
        "Error: composition applies to modules, not programs: it links them \
         through the signature of the first, which a program does not have."

let check_number_filenames () =
  if !number_filename != get_number_filename () then
    Util.Error.fail_error
      ("Error: a filenames containing the programs "
     ^ "should have been provided. " ^ usage_msg)

module Output = Util.Monad.Output (struct
  type t = string

  let show str = str
end)

(* There is a tension between using the trick of
   Lts.Strategy.LTS with type conf = a,
   and the fact that this type Lts.Strategy.LTS.conf is not abstract *)

(** let trace = Graph.UserMonad.get_trace result in let graph_string =
    Graph.string_of_graph graph in print_string graph_string*)
let run_interaction (type a)
    (module IBuild : Lts.Interactive_build.IBUILD with type conf = a)
    (init_conf : a) =
  (* ask a question with a range of possible answers (rangestr).
     f is of type `(unit -> unit) -> string -> unit` and gets passed
     a function that can be used to ask the question again, and the
     line that has just been read *)
  let rec ask rangestr f =
    Printf.printf "(%s/exit) %!" rangestr;
    match String.trim (read_line ()) with
    | (exception End_of_file) | "exit" -> exit 0
    | line ->
        let askagain = fun () -> ask rangestr f in
        f askagain line in
  (* Like [ask], but reports the user leaving instead of terminating the
     process, so that get_move can answer Quit. *)
  let rec ask_or_quit rangestr f =
    Printf.printf "(%s/exit) %!" rangestr;
    match String.trim (read_line ()) with
    | (exception End_of_file) | "exit" -> None
    | line ->
        let askagain = fun () -> ask_or_quit rangestr f in
        f askagain line in
  (* Last list of moves shown, used by the automated mode to display the
     text of the move it picked. *)
    (* Last list of moves shown, used by the automated mode to display the
     text of the move it picked. *)
  let last_moves : string list ref = ref [] in
  (* Moves played so far, most recent first. *)
  let trace : string list ref = ref [] in
  (* Last configuration shown by the LTS. *)
  let last_conf : Yojson.Safe.t option ref = ref None in
  (* Player of the last move shown. *)
  let last_player : Lts.Interactive_build.player option ref = ref None in
  (* Why the interaction loop stopped. *)
  let outcome_ref : Lts.Interactive_build.outcome option ref = ref None in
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
        failwith
          "The yojson encoding of the move is not an Assoc. Please report."
  in
  let show_move player move =
    let tag =
      match player with
      | Lts.Interactive_build.Proponent -> "P: "
      | Lts.Interactive_build.Opponent -> "O: " in
    trace := (tag ^ move) :: !trace;
    last_player := Some player;
    print_endline (tag ^ move) in
  let show_conf conf_json =
    last_conf := Some conf_json;
    match !steps with
    | Some _ -> () (* automated: no question to the user *)
    | None ->
        print_endline "Do you want to print the Proponent configuration?";
        let aux askagain = function
          | "yes" -> print_endline @@ Yojson.Safe.pretty_to_string conf_json
          | "no" -> ()
          | _ -> askagain () in
        ask "yes/no" aux in
  let show_moves_list results_list =
    let moves = List.map string_of_yojson_move results_list in
    last_moves := moves;
    print_endline "The possible moves are:";
    List.iteri
      (fun i m -> print_endline (string_of_int (i + 1) ^ ": " ^ m))
      moves in
  (* Interactive mode: the user chooses the move. *)
  let get_move_interactive n =
    let n = n + 1 in
    print_endline
      ("Choose an integer between 1 and " ^ string_of_int n
     ^ " to decide what to do, or type 'exit' to stop.");
    let aux askagain line =
      match int_of_string_opt line with
      | None ->
          if line <> "" then print_endline "invalid integer";
          askagain ()
      | Some i ->
          if i > 0 && i <= n then Some (i - 1)
          else (
            print_endline "choice out of range";
            askagain ()) in
    IBuild.UserMonad.return
      (match ask_or_quit (Printf.sprintf "1..%d" n) aux with
      | None -> Lts.Interactive_build.Quit
      | Some i -> Lts.Interactive_build.Chose i) in
  (* Automated mode: a random move is played at each step, until [total]
     steps have been done. *)
  let get_move_automated total =
    Random.self_init ();
    let remaining = ref total in
    fun n ->
      let n = n + 1 in
      if !remaining <= 0 || n <= 0 then begin
        print_endline "Done: no more steps.";
        IBuild.UserMonad.return Lts.Interactive_build.Quit
      end
      else begin
        decr remaining;
        let i = Random.int n in
        let text =
          match List.nth_opt !last_moves i with
          | Some m -> ": " ^ m
          | None -> "" in
        Printf.printf "Step %d/%d, random move chosen: %d%s\n%!"
          (total - !remaining) total (i + 1) text;
        IBuild.UserMonad.return (Lts.Interactive_build.Chose i)
      end in
  let get_move =
    match !steps with
    | None -> get_move_interactive
    | Some total -> get_move_automated total in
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
  let print_trace () =
    List.iteri
      (fun i m -> Printf.printf "%3d. %s\n" (i + 1) m)
      (List.rev !trace) in
  let opponent_last = !last_player = Some Lts.Interactive_build.Opponent in
  let bug =
    Option.is_some exn_outcome
    || (!outcome_ref = Some Lts.Interactive_build.Prop_stopped && opponent_last)
  in
  print_endline "\n=== Exploration report ===";
  (match (exn_outcome, !outcome_ref) with
  | (Some e, _) ->
      Printf.printf "BUG DETECTED: uncaught exception %s\n"
        (Printexc.to_string e)
  | (None, Some Lts.Interactive_build.Prop_stopped) when opponent_last ->
      print_endline
        "BUG DETECTED: Proponent stopped right after an Opponent move.";
      (match !trace with
      | last :: _ -> Printf.printf "Triggered by: %s\n" last
      | [] -> ())
  | (None, Some o) ->
      Printf.printf "No bug detected. Stop reason: %s\n"
        (Lts.Interactive_build.string_of_outcome o)
  | (None, None) -> print_endline "No bug detected (no outcome returned).");
  (match !last_conf with
  | Some c when bug ->
      print_endline "Last configuration:";
      print_endline (Yojson.Safe.pretty_to_string c)
  | _ -> ());
  print_endline "Sequence of moves:";
  print_trace ()

let open_lexbuf filename =
  let inBuffer = open_in filename in
  let exprBuffer = Lexing.from_channel inBuffer in
  Lexing.set_filename exprBuffer filename;
  exprBuffer

(* The interaction loop resolves non-determinism by running the evaluation
   monad, whatever LTS it is driving. *)
module MakeRunLts (LTS : Lts.Strategy.LTS with type 'a EvalMonad.r = 'a) =
struct
  include LTS
  module UserMonad = Output

  let choose m =
    UserMonad.return (Lts.Interactive_build.Chose (EvalMonad.run m))
end

(* The modes differ only in the LTS they build and in how its initial
   configuration is parsed; composition builds a composite rather than a
   single LTS, which is why the LTS is built per mode. *)
let build_strategy kind_lts =
  check_number_filenames ();
  match !is_mode with
  | Explore ->
      let (module LTS) = Lts_kind.build_concrete_lts kind_lts in
      let module RunLts = MakeRunLts (LTS) in
      let module IBuild = Lts.Interactive_build.Make (Output) (RunLts) in
      let init_conf =
        if !is_program then begin
          Util.Debug.print_debug "Getting the program";
          LTS.Active (LTS.lexing_init_aconf (open_lexbuf !filename1))
        end
        else begin
          Util.Debug.print_debug "Getting the module declaration";
          LTS.Passive
            (LTS.lexing_init_pconf (open_lexbuf !filename1)
               (open_lexbuf !filename2))
        end in
      run_interaction (module IBuild) init_conf
  | Compare ->
      let (module LTS) = Lts_kind.build_concrete_lts kind_lts in
      let module Synch_LTS = Lts.Synch_lts.Make (LTS) in
      let module RunLts = MakeRunLts (Synch_LTS) in
      let module IBuild = Lts.Interactive_build.Make (Output) (RunLts) in
      let init_conf =
        if !is_program then
          Synch_LTS.Active
            (Synch_LTS.lexing_init_aconf (open_lexbuf !filename1)
               (open_lexbuf !filename2))
        else
          Synch_LTS.Passive
            (Synch_LTS.lexing_init_pconf ~first_implem:(open_lexbuf !filename1)
               ~second_implem:(open_lexbuf !filename2)
               ~first_sig:(open_lexbuf !filename3)
               ~second_sig:(open_lexbuf !filename3)) in
      run_interaction (module IBuild) init_conf
  | Compose ->
      let (module Composition) = Lts_kind.build_compose_lts kind_lts in
      let module RunLts = MakeRunLts (Composition) in
      let module IBuild = Lts.Interactive_build.Make (Output) (RunLts) in
      Util.Debug.print_debug "Getting the two module declarations";
      let init_conf =
        Composition.Passive
          (Composition.lexing_init_pconf ~module_implem:(open_lexbuf !filename1)
             ~module_sig:(open_lexbuf !filename2)
             ~client_implem:(open_lexbuf !filename3)
             ~client_sig:(open_lexbuf !filename4)
               (* A second buffer on the module's signature: see
                  Ogs.Compose_lts. *)
             ~imported_sig:(open_lexbuf !filename2)) in
      run_interaction (module IBuild) init_conf

let () =
  Arg.parse speclist get_filename usage_msg;
  fix_mode ();
  build_strategy (generate_kind_lts ())
