(* ==================================================
   MOVES_DISPLAY: Interactive move selection UI
   ==================================================
   Manages the display and selection of available moves:
   - highlight_subject: Marks the variable being modified
   - generate_clickables: Creates interactive UI elements
     for each available move
   - get_chosen_move: Waits for user to click and select a move
     (returns Lwt promise for async handling)
   - render_choice_list: Fills the panel with one clickable row per alternative
   - wait_choice: Waits for the user to click a row, Stop or Back
*)

open Js_of_ocaml
open Js_of_ocaml_lwt
open Lwt.Infix

(* The buttons that abandon the current interaction *)
let interrupt_buttons = [ "stop-btn" ]

let remove_class_everywhere class_name =
  Dom_html.document##querySelectorAll (Js.string ("." ^ class_name))
  |> Dom.list_of_nodeList
  |> List.iter (fun node ->
         Js.Opt.iter (Dom_html.CoerceTo.element node) (fun el ->
             el##.classList##remove (Js.string class_name)))

let highlight_subject (move_json_str : string) : unit =
  remove_class_everywhere "ienv-item-highlighted";
  try
    let json = Yojson.Safe.from_string move_json_str in
    let set_target_highlighted name =
      let selector =
        Printf.sprintf ".ienv-item[data-name=\"%s\"]"
          (Ui_helpers.html_escape name) in
      Dom_html.document##querySelectorAll (Js.string selector)
      |> Dom.list_of_nodeList
      |> List.iter (fun node ->
             Js.Opt.iter (Dom_html.CoerceTo.element node) (fun el ->
                 el##.classList##add (Js.string "ienv-item-highlighted"))) in
    match json with
    | `Assoc fields -> (
        match List.assoc_opt "subjectName" fields with
        | Some (`String name) when name <> "" -> set_target_highlighted name
        (* No subject name: Direct style, this move is a "return" and there is
           at least one context so active-ctx exists *)
        | _ -> set_target_highlighted "active-ctx")
    | _ -> ()
  with _ -> ()

let click_button id =
  match Dom_html.getElementById_opt id with
  | None -> ()
  | Some el -> ignore (Js.Unsafe.meth_call el "click" [||])

let set_caption text =
  match Dom_html.getElementById_opt "choice-caption" with
  | None -> ()
  | Some el -> el##.textContent := Js.some (Js.string text)

let choice_rows moves_list =
  moves_list##querySelectorAll (Js.string ".choice-row")
  |> Dom.list_of_nodeList
  |> List.filter_map (fun node ->
         Js.Opt.to_option (Dom_html.CoerceTo.element node))

let focus_row row = ignore (Js.Unsafe.meth_call row "focus" [||])

(* The row of the panel that last held the keyboard *)
let last_focused_row_id : string option ref = ref None

let focus_remembered_row () =
  let focus_first_row () =
    match Dom_html.getElementById_opt "moves-list" with
    | None -> ()
    | Some moves_list -> (
        match choice_rows moves_list with
        | row :: _ -> focus_row row
        | [] -> ()) in
  match Option.bind !last_focused_row_id Dom_html.getElementById_opt with
  | Some row -> focus_row row
  | None -> focus_first_row ()

(* Moves the focus [delta] rows up or down the panel, for the arrow keys. *)
let move_focus delta =
  match Dom_html.getElementById_opt "moves-list" with
  | None -> ()
  | Some moves_list ->
      let rows = choice_rows moves_list in
      let active_id =
        Js.Opt.case
          Dom_html.document##.activeElement
          (fun () -> None)
          (fun el -> Some (Js.to_string el##.id)) in
      let current =
        match active_id with
        | None -> -1
        | Some id ->
            let rec find i = function
              | [] -> -1
              | row :: rest ->
                  if Js.to_string row##.id = id then i else find (i + 1) rest
            in
            find 0 rows in
      let last = List.length rows - 1 in
      let target = max 0 (min last (current + delta)) in
      match List.nth_opt rows target with
      | None -> ()
      | Some row -> ignore (Js.Unsafe.meth_call row "focus" [||])

(* Fills the choice panel with one clickable row per alternative, focusing a row
   calling on_focus id *)
let render_choice_list ?caption ?(on_focus = fun (_ : int) -> ())
    (rows : (int * string) list) =
  (match caption with Some text -> set_caption text | None -> ());
  let moves_list = Dom_html.getElementById "moves-list" in
  moves_list##.innerHTML := Js.string "";
  last_focused_row_id := None;
  (* Clicking the panel outside of the rows gives the focus back to the rows *)
  (match Dom_html.getElementById_opt "choice-panel" with
  | None -> ()
  | Some panel ->
      panel##.onclick :=
        Dom_html.handler (fun event ->
            let clicked_row =
              Js.Opt.case event##.target
                (fun () -> false)
                (fun target ->
                  Js.to_bool
                    (target##.classList##contains (Js.string "choice-row")))
            in
            if not clicked_row then focus_remembered_row ();
            Js._true));
  (* The arrow keys and Escape, scoped to the list *)
  moves_list##.onkeydown :=
    Dom_html.handler (fun e ->
        match e##.keyCode with
        | 38 ->
            move_focus (-1);
            Js._false
        | 40 ->
            move_focus 1;
            Js._false
        | 27 ->
            click_button "stop-btn";
            Js._false
        | _ -> Js._true);
  let first_row = ref None in
  List.iteri
    (fun index (id, label) ->
      let row = Dom_html.createButton Dom_html.document in
      row##.className := Js.string "choice-row";
      row##.id := Js.string (Printf.sprintf "choice_%d" id);
      row##setAttribute (Js.string "data-choice-id")
        (Js.string (string_of_int id));
      (* A text node, since label may contain '<' and '&' *)
      row##.textContent := Js.some (Js.string label);
      ignore
        (Dom.addEventListener row Dom_html.Event.focus
           (Dom_html.handler (fun _ ->
                last_focused_row_id := Some (Js.to_string row##.id);
                on_focus id;
                Js._true))
           Js._false);
      if index = 0 then first_row := Some row;
      Dom.appendChild moves_list row)
    rows;
  (* Focusing the first row also shows its preview *)
  match !first_row with
  | Some row -> ignore (Js.Unsafe.meth_call row "focus" [||])
  | None -> ()

let render_notice ~caption note =
  set_caption caption;
  let moves_list = Dom_html.getElementById "moves-list" in
  moves_list##.innerHTML := Js.string "";
  last_focused_row_id := None;
  let line = Dom_html.createDiv Dom_html.document in
  line##.className := Js.string "panel-empty";
  line##.textContent := Js.some (Js.string note);
  Dom.appendChild moves_list line

(* The id carried by a row, encoded by render_choice_list. *)
let choice_id_of_row row =
  row##getAttribute (Js.string "data-choice-id")
  |> Js.Opt.to_option
  |> fun o -> Option.bind o (fun s -> int_of_string_opt (Js.to_string s))

(* Waits for the user to click a row, an interrupt button or Back *)
let wait_choice () =
  let open Interaction_signals in
  match Dom_html.getElementById_opt "moves-list" with
  | None -> Lwt.return Missing_buttons
  | Some moves_list ->
      let choices =
        List.filter_map
          (fun row ->
            match choice_id_of_row row with
            | None -> None
            | Some id ->
                Some (Lwt_js_events.click row >>= fun _ -> Lwt.return (Chosen id)))
          (choice_rows moves_list) in
      let interrupts =
        List.filter_map
          (fun id ->
            match Dom_html.getElementById_opt id with
            | None -> None
            | Some btn ->
                Some
                  (Lwt_js_events.click btn >>= fun _ -> Lwt.return Interrupted))
          interrupt_buttons in
      let back =
        match Dom_html.getElementById_opt "back-btn" with
        | None -> []
        | Some btn -> [ Lwt_js_events.click btn >>= fun _ -> Lwt.return Went_back ]
      in
      (* pick cancels the other threads, removing their click listeners *)
      Lwt.pick (choices @ interrupts @ back)

(* The move instance of the choice panel: rows labelled by the move's pretty
   form, previewed by highlighting its subject in the IEnv panel. *)
let generate_clickables moves =
  let label_of move =
    try
      match Yojson.Safe.from_string move with
      | `Assoc fields -> (
          match List.assoc_opt "string" fields with
          | Some (`String s) -> s
          | _ -> move)
      | _ -> move
    with _ -> move in
  let on_focus id =
    match List.assoc_opt id moves with
    | Some move -> highlight_subject move
    | None -> () in
  render_choice_list ~caption:"Your move — click to play" ~on_focus
    (List.map (fun (id, move) -> (id, label_of move)) moves)

let get_chosen_move () = wait_choice ()
