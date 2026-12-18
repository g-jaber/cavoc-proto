let runs = ref 1000
let max_steps = ref 100
let seed = ref 0
let reparse = ref false
let csv_path : string option ref = ref None
let test_dir = ref "test"
let only : string list ref = ref []

let speclist =
  [
    ("-runs", Arg.Set_int runs, "Random explorations per case (default 1000)");
    ("-max-steps", Arg.Set_int max_steps, "Step bound per run (default 100)");
    ("-seed", Arg.Set_int seed, "Base seed; run i uses seed+i (default 0)");
    ("-reparse", Arg.Set reparse, "Parse the files again for every run");
    ("-csv", Arg.String (fun s -> csv_path := Some s), "Write one line per run");
    ("-test-dir", Arg.Set_string test_dir, "Test directory (default test)");
    ( "-only",
      Arg.String (fun s -> only := s :: !only),
      "Only this case (repeatable)" );
  ]

(* ---- reading test/manifest.json and the scenario.json files ---- *)
module U = Yojson.Safe.Util

type case = { dir : string; files : string list; kind : Lts_kind.kind_lts }

let assoc_opt name = function
  | `Assoc l -> List.assoc_opt name l
  | _ -> None

let read_case dir =
  let base = Filename.concat !test_dir dir in
  let sc = Yojson.Safe.from_file (Filename.concat base "scenario.json") in
  let opts = Option.value (assoc_opt "options" sc) ~default:`Null in
  let flag name default =
    match assoc_opt name opts with Some (`Bool b) -> b | _ -> default in
  let participants =
    match assoc_opt "participants" sc with Some (`List l) -> l | _ -> [] in
  let files =
    List.concat_map
      (fun p ->
        match (assoc_opt "ml" p, assoc_opt "mli" p) with
        | (Some (`String ml), Some (`String mli)) ->
            [ Filename.concat base ml; Filename.concat base mli ]
        | _ -> [])
      participants in
  let open Lts_kind in
  let restrictions =
    (if flag "wellBracketing" true then [ WellBracketing ] else [])
    @ (if flag "visibility" false then [ Visibility ] else []) in
  let kind =
    {
      oplang = RefML;
      symbolic = flag "symbolic" false;
      control = (if flag "directStyle" false then DirectStyle else CPS);
      restrictions;
    } in
  { dir; files; kind }

let cases () =
  let manifest =
    Yojson.Safe.from_file (Filename.concat !test_dir "manifest.json") in
  U.to_list (U.member "examples" manifest)
  |> List.filter_map (fun e ->
         let dir = U.to_string (U.member "dir" e) in
         let mode = U.to_string (U.member "mode" e) in
         if mode <> "single" then None
         else if !only <> [] && not (List.mem dir !only) then None
         else
           match read_case dir with
           | c when c.kind.Lts_kind.symbolic -> None
           | c when c.files = [] ->
               Printf.printf "%-26s skipped (no ml/mli in scenario.json)\n%!"
                 dir;
               None
           | c -> Some c
           | exception e ->
               Printf.printf "%-26s skipped (%s)\n%!" dir (Printexc.to_string e);
               None)

(* ---- statistics ---- *)
let mean a = Array.fold_left ( +. ) 0. a /. float_of_int (Array.length a)

let stddev a =
  let m = mean a in
  sqrt (mean (Array.map (fun x -> (x -. m) ** 2.) a))

let percentile sorted p =
  let n = Array.length sorted in
  sorted.(min (n - 1) (int_of_float (p *. float_of_int n)))

(* ---- one case ---- *)
let bench_case oc c =
  let prepare () =
    Engine.prepare ~mode:Engine.Explore ~is_program:false ~files:c.files c.kind
  in
  let shared = if !reparse then None else Some (prepare ()) in
  let results =
    Array.init !runs (fun i ->
        let runner = match shared with Some r -> r | None -> prepare () in
        let state = Random.State.make [| !seed + i |] in
        let chooser = Engine.random_chooser ~max_steps:!max_steps state in
        runner.Engine.run ~chooser ~hooks:Engine.silent_hooks) in
  Option.iter
    (fun oc ->
      Array.iteri
        (fun i (r : Engine.result) ->
          Printf.fprintf oc "%s,%d,%d,%b,%d\n" c.dir i (!seed + i) r.bug r.steps)
        results)
    oc;
  let found =
    results |> Array.to_list
    |> List.filter (fun (r : Engine.result) -> r.bug)
    |> List.map (fun (r : Engine.result) -> float_of_int r.steps)
    |> Array.of_list in
  Array.sort compare found;
  let n = Array.length found in
  if n = 0 then Printf.printf "%-26s %4d/%-4d  (no bug found)\n%!" c.dir 0 !runs
  else
    Printf.printf
      "%-26s %4d/%-4d  min %.0f  mean %.1f  median %.0f  p95 %.0f  sd %.1f\n%!"
      c.dir n !runs found.(0) (mean found) (percentile found 0.5)
      (percentile found 0.95) (stddev found)

let () =
  Arg.parse speclist (fun _ -> ()) "bench_explore [options]";
  let oc = Option.map open_out !csv_path in
  Option.iter (fun oc -> output_string oc "case,run,seed,bug,steps\n") oc;
  Printf.printf "runs=%d max-steps=%d seed=%d\n%!" !runs !max_steps !seed;
  List.iter
    (fun c ->
      try bench_case oc c
      with e -> Printf.printf "%-26s ERROR %s\n%!" c.dir (Printexc.to_string e))
    (cases ());
  Option.iter close_out oc