open StdLabels

type t =
  { facts : Core.Facts.t
  ; kinds : (Core.Kind.t, unit) Hashtbl.t
  }

let file_root (facts : Core.Facts.t) : Core.Rule.id option =
  match Core.Facts.(facts.roots) with
  | first :: _ -> Some first
  | [] -> None
;;

let frame_kinds (frame : Core.Rule.frame) : Core.Kind.t list =
  match frame with
  | Core.Rule.Plain | Core.Rule.Committed _ -> []
  | Core.Rule.Delimited { open_; close; sep; _ } ->
    open_
    :: close
    ::
    (match sep with
     | Some sep -> [ sep.sep_tok ]
     | None -> [])
  | Core.Rule.Separated { sep_tok; _ } -> [ sep_tok ]
;;

let body_kinds (body : Core.Block.body) : Core.Kind.t list =
  match body with
  | Core.Block.Nothing -> []
  | Core.Block.Then kinds -> Array.to_list kinds
  | Core.Block.Enclosed { close; content = Core.Block.One kinds } ->
    close :: Array.to_list kinds
  | Core.Block.Enclosed { close; content = Core.Block.Many { elem; sep } } ->
    (close :: Array.to_list elem)
    @
      (match sep with
      | Some sep -> [ sep.sep_tok ]
      | None -> [])
;;

(* What a rule holds. A block's rule holds its atoms, its operators, its
   postfix bodies, and the rules of each role and each postfix operator. *)
let held (facts : Core.Facts.t) (rule : Core.Rule.def) : Core.Kind.t list =
  let own =
    List.concat_map (Array.to_list rule.children) ~f:(fun (child : Core.Rule.child) ->
      Core.Kind.Set.elements child.kinds)
    @ frame_kinds rule.frame
  in
  let of_block =
    Array.to_list Core.Facts.(facts.blocks)
    |> List.concat_map ~f:(fun (block : Core.Block.def) ->
      if block.rule_id <> rule.id
      then []
      else
        Array.to_list block.atoms
        @ List.map (Array.to_list block.prefix) ~f:(fun (op : Core.Block.op) ->
          op.op_kind)
        @ List.map (Array.to_list block.infix) ~f:(fun (op : Core.Block.op) -> op.op_kind)
        @ List.concat_map
            (Array.to_list block.postfix)
            ~f:(fun (postfix : Core.Block.postfix) ->
              postfix.p_lead
              :: (Core.Facts.rule facts postfix.p_rule).kind
              :: body_kinds postfix.p_body)
        @ (Array.to_list Core.Facts.(facts.rules)
           |> List.filter_map ~f:(fun (role : Core.Rule.def) ->
             match role.origin with
             | Core.Rule.Pratt_role { block = owner; _ } when owner = rule.id ->
               Some role.kind
             | Core.Rule.Pratt_role _ | Core.Rule.Pratt_block | Core.Rule.User -> None)))
  in
  own @ of_block
;;

let of_facts (facts : Core.Facts.t) : t =
  let kinds = Hashtbl.create 64 in
  let rec visit (kind : Core.Kind.t) : unit =
    if not (Hashtbl.mem kinds kind)
    then (
      Hashtbl.replace kinds kind ();
      match Core.Facts.rule_of_kind facts kind with
      | Some rule -> List.iter (held facts rule) ~f:visit
      | None -> ())
  in
  Option.iter
    (fun (root : Core.Rule.id) -> visit (Core.Facts.rule facts root).kind)
    (file_root facts);
  { facts; kinds }
;;

let kind (t : t) (kind : Core.Kind.t) : bool =
  Hashtbl.mem t.kinds kind || Core.Facts.is_trivia_kind t.facts kind
;;

let rule (t : t) (id : Core.Rule.id) : bool = kind t (Core.Facts.rule t.facts id).kind
