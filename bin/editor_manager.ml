(* ============================================
   EDITOR_MANAGER: ACE editor instance management
   ============================================
   Manages references to code and signature editor instances:
   - fetch_participant_sources: Retrieves the code and the signature of each
     card, through window.cavocCards (front/common.js)
*)

open Js_of_ocaml

type participant_source = {
  participant_name: string;
      (** the file name stem the lexer reports in error messages *)
  module_code: string;
  signature_code: string;
}

let editor_value editor : string =
  Js.to_string (Js.Unsafe.meth_call editor "getValue" [||])

(* The cards left to right, i.e. in the order of the scenario's participants
   list; empty when the page has no cards. *)
let fetch_participant_sources () : participant_source list =
  let cards : 'a Js.Optdef.t =
    Js.Unsafe.get Js.Unsafe.global (Js.string "cavocCards") in
  Js.Optdef.case cards
    (fun () -> [])
    (fun cards ->
      let count : int = Js.Unsafe.get cards (Js.string "length") in
      List.init count (fun index ->
          let card = Js.Unsafe.get cards index in
          {
            participant_name= Js.to_string (Js.Unsafe.get card "name");
            module_code= editor_value (Js.Unsafe.get card "editor");
            signature_code=
              editor_value (Js.Unsafe.get card "signatureEditor");
          }))
