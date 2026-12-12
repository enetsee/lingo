(* -- two optional children of one kind ---------------------------------------

   [Decl] holds two optional argument lists of one kind, with required tokens
   between them: [priority p(x) > q(y).], where either list may be absent.
   The accessors tell the two apart by where the walk is when it reaches a
   list, and test/views_emit/law_views.ml part (f) asks whether that is the
   slot the parser filled.

   [marked] is the same grammar with the two lists as two rules of one body.
   The parser takes the same steps over both, since the rules start and end
   alike, and its tree then says which slot it filled.
   -------------------------------------------------------------------------- *)

open Grammar

let tokens : token_def list =
  [ kw "priority"
  ; pat "lident" (Redfa.Regex.plus (Redfa.Regex.range_char ~lo:'a' ~hi:'z'))
  ; punct ~space_after:Hug ~name:"lparen" "("
  ; punct ~space_before:Hug ~name:"rparen" ")"
  ; punct ~space_before:Hug ~name:"comma" ","
  ; punct ~name:"rangle" ">"
  ; punct_tight ~name:"dot" "."
  ; pat ~trivia:Reformat "ws" Redfa.Regex.(plus (chars_of_char_list [ ' '; '\n' ]))
  ]
;;

let make (higher : string) (lower : string) : t =
  let args (name : string) : production =
    prod name [ child_rep "arg" (Token "lident") ]
    |> with_delimited_sep ~open_tok:"lparen" ~close_tok:"rparen" ~sep:"comma"
  in
  let rules =
    [ prod "File" [ child_rep "decl" (Rule "Decl") ]
    ; prod
        "Decl"
        [ child_req "keyword" (Token "priority")
        ; child_req "higher" (Token "lident")
        ; child_opt ~space:false "higher_arguments" (Rule higher)
        ; child_req "over" (Token "rangle")
        ; child_req "lower" (Token "lident")
        ; child_opt ~space:false "lower_arguments" (Rule lower)
        ; child_req ~space:false "dot" (Token "dot")
        ]
    ; args higher
    ]
  in
  let rules = if higher = lower then rules else rules @ [ args lower ] in
  create ~tokens ~roots:[ "File" ] rules
;;

let grammar : t = make "Args" "Args"
let marked : t = make "Higher" "Lower"

let seeds : string list =
  [ "priority p > q."
  ; "priority p(x) > q."
  ; "priority p > q(y)."
  ; "priority p(x, y) > q(z)."
  ; "priority p > (x)."
  ; "priority > (x)."
  ; "priority p (x) q."
  ; "priority p > q (x"
  ; "priority (x) > q."
  ; "priority > q(y). priority p(x) >."
  ]
;;

(* The words [draw] puts together, with a character the lexer cannot read. *)
let words : string array = [| "priority"; "p"; "q"; "("; ")"; "x"; ","; ">"; "."; "#" |]

let draw (rng : Random.State.t) : string =
  let n = 1 + Random.State.int rng 10 in
  let ws = List.init n (fun _ -> words.(Random.State.int rng (Array.length words))) in
  String.concat " " (if Random.State.bool rng then "priority" :: ws else ws)
;;
