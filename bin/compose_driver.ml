(* =====================================================
   COMPOSE_DRIVER: the par-layer interaction loop
   =====================================================
   Drives the open composition of two modules at its par layer, so that the
   internal chattering is shown move by move. *)

open Js_of_ocaml
open Js_of_ocaml_lwt

(* The setting of the chattering control of the Options menu
   (window.cavocChattering) *)
type chattering_setting =
  | Auto of float
  (* delay in seconds *)
  | Step

let chattering_setting () =
  let control : 'a Js.Optdef.t =
    Js.Unsafe.get Js.Unsafe.global (Js.string "cavocChattering") in
  Js.Optdef.case control
    (fun () -> Auto 0.4)
    (fun control ->
      let mode : Js.js_string Js.t Js.Optdef.t =
        Js.Unsafe.get control (Js.string "mode") in
      let is_step =
        Js.Optdef.case mode (fun () -> false) (fun m -> Js.to_string m = "step")
      in
      if is_step then Step
      else
        let delay_ms : float Js.Optdef.t =
          Js.Unsafe.get control (Js.string "delayMs") in
        Auto (Js.Optdef.case delay_ms (fun () -> 0.4) (fun ms -> ms /. 1000.)))

(* pace_chattering () waits for the chattering control to release the next
   synchronization, rendered being true when the pause is already shown *)
let rec pace_chattering ?(rendered = false) () :
    [ `Play | `Interrupted | `Back ] Lwt.t =
  let button_click button_id result =
    match Dom_html.getElementById_opt button_id with
    | None -> []
    | Some button ->
        [
          (let%lwt _ = Lwt_js_events.click button in
           Lwt.return result);
        ] in
  match chattering_setting () with
  | Auto delay ->
      if not rendered then
        Moves_display.render_notice ~caption:"The components are chattering."
          "Options ▾ switches to step to release them one at a time.";
      let%lwt outcome =
        Lwt.pick
          ((let%lwt () = Lwt_js.sleep delay in
            Lwt.return `Play)
          :: (button_click "stop-btn" `Interrupted
             @ button_click "back-btn" `Back)) in
      Lwt.return outcome
  | Step -> (
      if not rendered then
        Moves_display.render_choice_list ~caption:"Chattering paused"
          [ (0, "next ▸ play one synchronization") ];
      (* Times out to re-read the setting *)
      let%lwt outcome =
        Lwt.pick
          ((let%lwt () = Lwt_js.sleep 0.25 in
            Lwt.return `Recheck)
          :: (let%lwt chosen = Moves_display.wait_choice () in
              Lwt.return
                (match chosen with
                | Interaction_signals.Chosen _ -> `Play
                | Interaction_signals.Went_back -> `Back
                | Interaction_signals.Interrupted
                | Interaction_signals.Missing_buttons ->
                    `Interrupted))
          :: button_click "stop-btn" `Interrupted) in
      match outcome with
      | `Recheck -> (
          match chattering_setting () with
          | Step -> pace_chattering ~rendered:true ()
          | Auto _ -> Lwt.return `Play)
      | (`Play | `Interrupted | `Back) as decided -> Lwt.return decided)

module Drive (Composition : Lts_kind.SINGLE_RESULT_COMPOSITION_WITH_INIT) =
struct
  let show_name_at namectx =
    Composition.TypingLTS.Moves.Renaming.Namectx.show_name_in namectx

  (* The interaction loop, mirroring Lts.Interactive_build. previous_pas_confs
     holds the passive configurations where the user chose before, each with the
     number of moves shown then *)
  let rec drive ~show_moves_list ~get_move ~show_outcome previous_pas_confs
      moves_shown (conf : Composition.conf) : Lts.Interactive_build.outcome Lwt.t
      =
    let open Lts.Interactive_build in
    let continue = drive ~show_moves_list ~get_move ~show_outcome in
    let go_back () =
      match previous_pas_confs with
      | [] -> continue previous_pas_confs moves_shown conf
      | (pconf, moves_shown_then) :: previous_pas_confs ->
          Moves_manager.remove_last_moves (moves_shown - moves_shown_then);
          continue previous_pas_confs moves_shown_then
            (Composition.Passive pconf) in
    (* Once Proponent has stopped, the user can only go back or quit *)
    let stopped outcome =
      show_outcome outcome;
      match previous_pas_confs with
      | [] -> Lwt.return outcome
      | _ :: _ -> (
          show_moves_list [];
          let%lwt chosen = get_move (-1) in
          match chosen with
          | Back -> go_back ()
          | Quit | Chose _ -> Lwt.return outcome) in
    match conf with
    | Composition.Active aconf -> begin
        match Composition.EvalMonad.run (Composition.par_p_trans aconf) with
        | Composition.EvalMonad.PropStop -> stopped Prop_stopped
        | Composition.EvalMonad.PropDiverges -> stopped Prop_diverges
        | Composition.EvalMonad.Continue (comp_move, next) ->
            let move_string =
              Composition.string_of_comp_move_from aconf comp_move in
            if Composition.comp_move_is_sync comp_move then begin
              let%lwt pace = pace_chattering () in
              match pace with
              | `Interrupted ->
                  Moves_manager.clear_list ();
                  Lwt.return User_quit
              | `Back -> go_back ()
              | `Play ->
                  Moves_manager.add_sync_move move_string;
                  continue previous_pas_confs (moves_shown + 1) next
            end
            else begin
              Moves_manager.add_move Proponent move_string;
              continue previous_pas_confs (moves_shown + 1) next
            end
      end
    | Composition.Passive pconf -> (
        Display_config.display_composite_conf
          (Composition.passive_conf_to_yojson pconf);
        let show_name =
          show_name_at
            (Composition.TypingLTS.get_namectxP
               (Composition.get_passive_pos pconf)) in
        let results_list =
          Composition.TypingLTS.BranchMonad.run (Composition.o_trans_gen pconf)
        in
        let weakening_of input_move =
          fst
            (Composition.TypingLTS.trigger_move
               (Composition.get_passive_pos pconf)
               input_move) in
        let json_list =
          List.map
            (fun (input_move, _) ->
              Composition.TypingLTS.Moves.pol_move_to_yojson_in ~show_name
                (weakening_of input_move) input_move)
            results_list in
        show_moves_list json_list;
        let%lwt chosen = get_move (List.length json_list - 1) in
        match chosen with
        | Quit -> Lwt.return User_quit
        | Back -> go_back ()
        | Chose chosen_index ->
            let (input_move, aconf) = List.nth results_list chosen_index in
            let move_string =
              Composition.TypingLTS.Moves.string_of_pol_move_in ~show_name
                (weakening_of input_move) input_move in
            Moves_manager.add_move Opponent move_string;
            continue
              ((pconf, moves_shown) :: previous_pas_confs)
              (moves_shown + 1) (Composition.Active aconf))
end
