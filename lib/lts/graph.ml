module Make (IntLTS : Strategy.LTS) = struct
  module IntMap = Map.Make (Int)
  module Moves = IntLTS.TypingLTS.Moves

  type node = int

  type node_record = {
    passive_conf: IntLTS.passive_conf;
    (* Forced once, so that the fresh type names of the moves never change. *)
    opponent_moves: (Moves.pol_move * IntLTS.active_conf) list Lazy.t;
    (* The parent node, with the Opponent move played there; None at a root. *)
    parent: (node * Moves.pol_move) option;
    (* The move of Proponent leading to this node; None at the root given to
       start_at_passive_conf. *)
    proponent_move: Moves.pol_move option;
    (* Indexed by the position of the Opponent move in opponent_moves. *)
    replies_to_explored_moves:
      (Moves.pol_move * node) IntLTS.EvalMonad.result list IntMap.t;
  }

  type graph = {
    nodes: node_record IntMap.t;
    next_node: node;
    (* The configuration given to start_at_active_conf, with the replies of
       Proponent from it. *)
    initial_replies:
      (IntLTS.active_conf
      * (Moves.pol_move * node) IntLTS.EvalMonad.result list)
      option;
  }

  let add_node graph passive_conf parent proponent_move =
    let node = graph.next_node in
    let record =
      {
        passive_conf;
        opponent_moves=
          lazy
            (IntLTS.TypingLTS.BranchMonad.run (IntLTS.o_trans_gen passive_conf));
        parent;
        proponent_move;
        replies_to_explored_moves= IntMap.empty;
      } in
    ( { graph with nodes= IntMap.add node record graph.nodes; next_node= node + 1 },
      node )

  (* Adds a node below [parent] for each reply of Proponent from [act_conf]. *)
  let add_replies graph parent act_conf =
    let add_reply (graph, replies) = function
      | IntLTS.EvalMonad.Continue (proponent_move, passive_conf) ->
          let (graph, child) =
            add_node graph passive_conf parent (Some proponent_move) in
          (graph, IntLTS.EvalMonad.Continue (proponent_move, child) :: replies)
      | IntLTS.EvalMonad.PropStop -> (graph, IntLTS.EvalMonad.PropStop :: replies)
      | IntLTS.EvalMonad.PropDiverges ->
          (graph, IntLTS.EvalMonad.PropDiverges :: replies) in
    let (graph, replies) =
      List.fold_left add_reply (graph, [])
        (IntLTS.EvalMonad.to_list
           (IntLTS.EvalMonad.run (IntLTS.p_trans act_conf))) in
    (graph, List.rev replies)

  let empty_graph = { nodes= IntMap.empty; next_node= 0; initial_replies= None }

  let start_at_passive_conf passive_conf =
    add_node empty_graph passive_conf None None

  let start_at_active_conf act_conf =
    let (graph, replies) = add_replies empty_graph None act_conf in
    ({ graph with initial_replies= Some (act_conf, replies) }, replies)

  let node_record graph node = IntMap.find node graph.nodes
  let passive_conf graph node = (node_record graph node).passive_conf

  let opponent_moves graph node =
    List.map fst (Lazy.force (node_record graph node).opponent_moves)

  let explore graph node index =
    let record = node_record graph node in
    match IntMap.find_opt index record.replies_to_explored_moves with
    | Some replies -> (graph, replies)
    | None ->
        let (opponent_move, act_conf) =
          match List.nth_opt (Lazy.force record.opponent_moves) index with
          | Some explored -> explored
          | None -> invalid_arg "Graph.explore: no such Opponent move" in
        let (graph, replies) =
          add_replies graph (Some (node, opponent_move)) act_conf in
        let record =
          {
            record with
            replies_to_explored_moves=
              IntMap.add index replies record.replies_to_explored_moves;
          } in
        ({ graph with nodes= IntMap.add node record graph.nodes }, replies)

  let play_leading_to_node graph node =
    let rec moves_above node play =
      let record = node_record graph node in
      let play =
        match record.proponent_move with
        | Some proponent_move -> proponent_move :: play
        | None -> play in
      match record.parent with
      | None -> play
      | Some (parent, opponent_move) -> moves_above parent (opponent_move :: play)
    in
    moves_above node []

  (* The subject of an Opponent move is a Proponent name, and conversely. *)
  let opponent_move_text passive_conf opponent_move =
    let position = IntLTS.get_passive_pos passive_conf in
    let show_name =
      Moves.Renaming.Namectx.show_name_in
        (IntLTS.TypingLTS.get_namectxP position) in
    let (weakening, _) = IntLTS.TypingLTS.trigger_move position opponent_move in
    Moves.string_of_pol_move_in ~show_name weakening opponent_move

  let proponent_move_text act_conf proponent_move =
    let position = IntLTS.get_active_pos act_conf in
    let show_name =
      Moves.Renaming.Namectx.show_name_in
        (IntLTS.TypingLTS.get_namectxO position) in
    let (weakening, _) = IntLTS.TypingLTS.trigger_move position proponent_move in
    Moves.string_of_pol_move_in ~show_name weakening proponent_move

  (* A stop of Proponent is drawn as a diamond, a divergence as a box. *)
  let string_of_graph graph =
    let node_name node = "n" ^ string_of_int node in
    let edge source target label =
      Printf.sprintf "%s -> %s [label=\"%s\"];" source target label in
    (* [opponent_text] is the Opponent move the replies follow, None at the
       start of a program. *)
    let lines_of_replies source leaf_prefix opponent_text act_conf replies =
      let leaf reply_index shape text =
        let name = Printf.sprintf "%s_%d" leaf_prefix reply_index in
        [
          Printf.sprintf "%s [shape=%s, label=\"%s\"];" name shape text;
          edge source name (Option.value opponent_text ~default:"");
        ] in
      let label proponent_move =
        let proponent_text = proponent_move_text act_conf proponent_move in
        match opponent_text with
        | Some text -> text ^ " / " ^ proponent_text
        | None -> proponent_text in
      List.concat
        (List.mapi
           (fun reply_index -> function
             | IntLTS.EvalMonad.Continue (proponent_move, child) ->
                 [ edge source (node_name child) (label proponent_move) ]
             | IntLTS.EvalMonad.PropStop -> leaf reply_index "diamond" "stop"
             | IntLTS.EvalMonad.PropDiverges -> leaf reply_index "box" "diverges")
           replies) in
    let initial_lines =
      match graph.initial_replies with
      | None -> []
      | Some (act_conf, replies) ->
          "start [shape=point];"
          :: lines_of_replies "start" "start" None act_conf replies in
    let lines_of_node (node, record) =
      let lines_of_explored_move (index, replies) =
        let (opponent_move, act_conf) =
          List.nth (Lazy.force record.opponent_moves) index in
        lines_of_replies (node_name node)
          (Printf.sprintf "%s_%d" (node_name node) index)
          (Some (opponent_move_text record.passive_conf opponent_move))
          act_conf replies in
      Printf.sprintf "%s [shape=circle, label=\"%d\"];" (node_name node) node
      :: List.concat_map lines_of_explored_move
           (IntMap.bindings record.replies_to_explored_moves) in
    "digraph strategy {\n"
    ^ String.concat "\n"
        (initial_lines
        @ List.concat_map lines_of_node (IntMap.bindings graph.nodes))
    ^ "\n}\n"
end
