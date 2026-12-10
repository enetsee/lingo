(* -- a rule that starts its own line -----------------------------------------

      A production whose first child breaks hard starts a line wherever it
      stands. Nothing of the production precedes that child, so the boundary
      in front of it is its parent's, and the break there is the stronger of
      the parent's and the child's.

      [Containing] is an element of a list separated by semicolons, and its
      first child, the keyword, breaks hard. The list's own boundaries may
      stay on one line. Before the child's break was read, [containing] stayed
      on the line of the [;] in front of it.

      No law states it: both layouts hold the same tokens inside the same
      ruler. So these are literal expected strings, and each is formatted a
      second time to see that it stands.
   -------------------------------------------------------------------------- *)

let grammar : Grammar.t =
  let open Grammar in
  create
    ~tokens:
      [ kw "is"
      ; kw "known"
      ; kw "containing"
      ; punct ~space_before:Hug ~name:"semi" ";"
      ; punct_tight ~name:"dot" "."
      ; pat "word" Redfa.Regex.(plus (range_char ~lo:'a' ~hi:'z'))
      ; pat ~trivia:Reformat "ws" Redfa.Regex.(plus (chars_of_char_list [ ' '; '\n' ]))
      ]
    ~roots:[ "File" ]
    [ prod "File" [ child_rep ~between:(always 1) "item" (Rule "Item") ]
    ; prod
        "Item"
        [ child_req "name" (Token "word")
        ; child_req "is" (Token "is")
        ; child_req "annotations" (Rule "Annotations")
        ; child_req ~space:false "dot" (Token "dot")
        ]
    ; prod "Annotations" [ child_rep1 "annotation" (Rule "Annotation") ]
      |> with_separator ~sep:"semi"
    ; prod
        "Annotation"
        [ child_alt ~modifier:Exactly_one "annotation" [ Rule "Known"; Rule "Containing" ]
        ]
    ; prod "Known" [ child_req "known" (Token "known"); child_req "what" (Token "word") ]
    ; prod
        "Containing"
        [ child_req ~break:(always 1) "containing" (Token "containing")
        ; child_req "what" (Token "word")
        ]
    ]
;;

let () =
  let f =
    match Core.Facts.of_grammar grammar with
    | Ok f -> f
    | Error errors ->
      List.iter (fun e -> Format.eprintf "%a@." Core.Error.pp e) errors;
      failwith "the grammar of test/units/leads.ml does not check"
  in
  let plan, _ = Plan.Lower.of_facts f in
  let layout = Layout.Lower.of_facts f in
  let boundary = Lex.boundary f in
  let format (width : int) (src : string) : string =
    let tree, _ = Interp.run plan plan.Ir.Plan.roots.(0) (Lex.run f src) in
    Lingo_runtime.Layout.format layout ~boundary ~width tree
  in
  let check (what : string) ~(width : int) ~(expected : string) (src : string) : unit =
    let got = format width src in
    if not (String.equal expected got)
    then Law.fail "%s\n  expected %S\n  got      %S" what expected got
    else if not (String.equal expected (format width got))
    then Law.fail "%s\n  %S does not stand: it formats to %S" what got (format width got)
    else Law.pass "%s" what
  in
  check
    "a list with no rule that starts a line lies on one"
    ~width:80
    ~expected:"a is known x; known y."
    "a is known x; known y.";
  check
    "a rule whose first child breaks hard starts a line behind a separator"
    ~width:80
    ~expected:"a is known x;\n  containing y."
    "a is known x; containing y.";
  check
    "and as the first element of the list, behind the word in front of it"
    ~width:80
    ~expected:"a is\n  containing y; known x."
    "a is containing y; known x."
;;

let () = Law.summarise "leads"
