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
let is_mode = ref Engine.Explore
let is_compare = ref false
let is_compose = ref false

(* None: interactive mode; Some n: automated mode with n random steps *)
let steps : int option ref = ref None

(* Seed of the automated mode (default: random) *)
let seed : int option ref = ref None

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
    ( "-seed",
      Arg.Int (fun n -> seed := Some n),
      "Seed of the random choices of the automated mode (default: random)." );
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
  \       explore filename.ml filename.mli -steps N [-seed S] [options]\n\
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
  | (false, false) -> is_mode := Engine.Explore
  | (true, false) -> is_mode := Engine.Compare
  | (false, true) -> is_mode := Engine.Compose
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
  | (Engine.Explore, false) -> 2
  | (Engine.Explore, true) -> 1 (* no mli *)
  | (Engine.Compare, false) -> 3 (* one common mli for both modules *)
  | (Engine.Compare, true) -> 2 (* no mli *)
  (* Composition links two modules through a signature, so each needs its
     own: the first's is the shared interface, the second's is public. *)
  | (Engine.Compose, false) -> 4
  | (Engine.Compose, true) ->
      Util.Error.fail_error
        "Error: composition applies to modules, not programs: it links them \
         through the signature of the first, which a program does not have."

let check_number_filenames () =
  if !number_filename != get_number_filename () then
    Util.Error.fail_error
      ("Error: a filenames containing the programs "
     ^ "should have been provided. " ^ usage_msg)

(* ask a question with a range of possible answers (rangestr).
   f gets passed a function that can be used to ask the question again, and
   the line that has just been read *)
let rec ask rangestr f =
  Printf.printf "(%s/exit) %!" rangestr;
  match String.trim (read_line ()) with
  | (exception End_of_file) | "exit" -> exit 0
  | line ->
      let askagain = fun () -> ask rangestr f in
      f askagain line

(* Like [ask], but reports the user leaving instead of terminating the
   process, so that the chooser can answer Quit. *)
let rec ask_or_quit rangestr f =
  Printf.printf "(%s/exit) %!" rangestr;
  match String.trim (read_line ()) with
  | (exception End_of_file) | "exit" -> None
  | line ->
      let askagain = fun () -> ask_or_quit rangestr f in
      f askagain line

let print_report (r : Engine.result) =
  print_endline "\n=== Exploration report ===";
  (match (r.exn, r.outcome) with
  | (Some e, _) ->
      Printf.printf "BUG DETECTED: uncaught exception %s\n"
        (Printexc.to_string e)
  | (None, Some Lts.Interactive_build.Prop_stopped) when r.bug ->
      print_endline
        "BUG DETECTED: Proponent stopped right after an Opponent move.";
      (match List.rev r.trace with
      | last :: _ -> Printf.printf "Triggered by: %s\n" last
      | [] -> ())
  | (None, Some o) ->
      Printf.printf "No bug detected. Stop reason: %s\n"
        (Lts.Interactive_build.string_of_outcome o)
  | (None, None) -> print_endline "No bug detected (no outcome returned).");
  (match r.last_conf with
  | Some c when r.bug ->
      print_endline "Last configuration:";
      print_endline (Yojson.Safe.pretty_to_string c)
  | _ -> ());
  print_endline "Sequence of moves:";
  List.iteri (fun i m -> Printf.printf "%3d. %s\n" (i + 1) m) r.trace

let run () =
  let files =
    List.filteri
      (fun i _ -> i < !number_filename)
      [ !filename1; !filename2; !filename3; !filename4 ] in
  let runner =
    Engine.prepare ~mode:!is_mode ~is_program:!is_program ~files
      (generate_kind_lts ()) in
  let last_moves = ref [] in
  let show_moves_list moves =
    last_moves := moves;
    print_endline "The possible moves are:";
    List.iteri
      (fun i m -> print_endline (string_of_int (i + 1) ^ ": " ^ m))
      moves in
  let show_move player move =
    let tag =
      match player with
      | Lts.Interactive_build.Proponent -> "P: "
      | Lts.Interactive_build.Opponent -> "O: " in
    print_endline (tag ^ move) in
  let show_conf conf_json =
    match !steps with
    | Some _ -> () (* automated: no question to the user *)
    | None ->
        print_endline "Do you want to print the Proponent configuration?";
        let aux askagain = function
          | "yes" -> print_endline @@ Yojson.Safe.pretty_to_string conf_json
          | "no" -> ()
          | _ -> askagain () in
        ask "yes/no" aux in
  let hooks = { Engine.show_move; show_conf; show_moves_list } in
  let interactive_chooser ~step:_ count =
    print_endline
      ("Choose an integer between 1 and " ^ string_of_int count
     ^ " to decide what to do, or type 'exit' to stop.");
    let aux askagain line =
      match int_of_string_opt line with
      | None ->
          if line <> "" then print_endline "invalid integer";
          askagain ()
      | Some i ->
          if i > 0 && i <= count then Some (i - 1)
          else (
            print_endline "choice out of range";
            askagain ()) in
    ask_or_quit (Printf.sprintf "1..%d" count) aux in
  let automated_chooser total =
    let state =
      match !seed with
      | Some s -> Random.State.make [| s |]
      | None -> Random.State.make_self_init () in
    let base = Engine.random_chooser ~max_steps:total state in
    fun ~step count ->
      match base ~step count with
      | None ->
          print_endline "Done: no more steps.";
          None
      | Some i ->
          let text =
            match List.nth_opt !last_moves i with
            | Some m -> ": " ^ m
            | None -> "" in
          Printf.printf "Step %d/%d, random move chosen: %d%s\n%!" (step + 1)
            total (i + 1) text;
          Some i in
  match !steps with
  | None -> ignore (runner.Engine.run ~chooser:interactive_chooser ~hooks)
  | Some total ->
      print_report (runner.Engine.run ~chooser:(automated_chooser total) ~hooks)

let () =
  Arg.parse speclist get_filename usage_msg;
  fix_mode ();
  check_number_filenames ();
  run ()
  