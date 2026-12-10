(* -- boundaries that fill -------------------------------------------------------

      A [Fill] boundary ends the line where what follows it, up to the next
      boundary that may break, does not fit. Each one decides alone, so a list
      fills each line before it starts the next. Where its boundaries say
      [Fit], every one of them breaks together and the list goes one element
      to a line.

      Three shapes, because the fold reaches a boundary three ways: a list
      separated by commas with nothing around it, the repeated child of a
      plain production, and a list in brackets. The last also writes a
      trailing comma where its brackets open.

      A production that may end the line at a [Fill] boundary counts, to
      whatever stands before it, as far as that boundary and no further.
      [Rule]'s words fill, and the [Tail] behind them may break after its
      semicolon, so the last word counts the semicolon and not the note.

      [Tail] is glued to the words, with no boundary that may break between
      them. Where the words broke, the line [Tail] starts on is theirs, so
      its own break steps in from [Rule]'s level and not from that line.

      No law states which layout is right, for the reason test/units/yields.ml
      gives: both hold the same tokens inside the same ruler. So these are
      literal expected strings, each formatted a second time to see that it
      stands.
   -------------------------------------------------------------------------- *)

let grammar : Grammar.t =
  let open Grammar in
  create
    ~tokens:
      [ kw "names"
      ; kw "pattern"
      ; kw "list"
      ; kw "end"
      ; kw "rule"
      ; kw "of"
      ; punct ~space_before:Hug ~name:"semi" ";"
      ; punct ~space_before:Hug ~name:"comma" ","
      ; punct ~space_before:Hug ~name:"dot" "."
      ; punct ~space_after:Hug ~name:"lbrack" "["
      ; punct ~space_before:Hug ~name:"rbrack" "]"
      ; pat "word" Redfa.Regex.(plus (range_char ~lo:'a' ~hi:'z'))
      ; pat ~trivia:Reformat "ws" Redfa.Regex.(plus (chars_of_char_list [ ' '; '\n' ]))
      ]
    ~roots:[ "File" ]
    [ prod
        ~indent_width:0
        "File"
        [ child_rep ~break:(always 1) ~between:(always 1) "stmt" (Rule "Stmt") ]
    ; prod
        "Stmt"
        [ child_alt
            ~modifier:Exactly_one
            "stmt"
            [ Rule "Names"; Rule "Pattern"; Rule "List"; Rule "Rule"; Rule "Of" ]
        ]
    ; prod
        "Names"
        [ child_req "kw" (Token "names")
        ; child_req ~break:Never "names" (Rule "NameList")
        ; child_req ~break:Never ~space:false "dot" (Token "dot")
        ]
    ; prod
        "Of"
        [ child_req "kw" (Token "of")
        ; child_req "head" (Token "word")
        ; child_req ~break:Never "names" (Rule "NameList")
        ; child_req ~break:Never ~space:false "dot" (Token "dot")
        ]
    ; prod "NameList" [ child_rep1 ~between:Fill "name" (Token "word") ]
      |> with_separator ~sep:"comma"
    ; prod
        "Pattern"
        [ child_req "kw" (Token "pattern")
        ; child_rep1 ~break:Never ~between:Fill ~indent:true "words" (Token "word")
        ; child_req ~break:Fill "end" (Token "end")
        ]
    ; prod
        "List"
        [ child_req "kw" (Token "list"); child_req ~break:Never "items" (Rule "Items") ]
    ; prod
        "Rule"
        [ child_req "kw" (Token "rule")
        ; child_rep1 ~break:Never ~between:Fill ~indent:true "words" (Token "word")
        ; child_req ~break:Never ~space:false "tail" (Rule "Tail")
        ]
    ; prod
        "Tail"
        [ child_req "semi" (Token "semi")
        ; child_req ~break:Fill ~indent:true "note" (Rule "Note")
        ]
    ; prod "Note" [ child_rep1 ~between:Never "words" (Token "word") ]
    ; prod "Items" [ child_rep ~between:Fill "item" (Token "word") ]
      |> with_delimited_sep
           ~open_tok:"lbrack"
           ~close_tok:"rbrack"
           ~sep:"comma"
           ~trailing_sep:On_break
    ]
;;

let () =
  let f =
    match Core.Facts.of_grammar grammar with
    | Ok f -> f
    | Error errors ->
      List.iter (fun e -> Format.eprintf "%a@." Core.Error.pp e) errors;
      failwith "the grammar does not check"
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
  let names = "names alpha, beta, gamma, delta, epsilon, zeta, eta, theta." in
  check "a separated list that fits lies on one line" ~width:80 ~expected:names names;
  check
    "one that does not fills each line, and its last element counts the full stop"
    ~width:30
    ~expected:"names alpha, beta, gamma,\n  delta, epsilon, zeta, eta,\n  theta."
    names;
  check
    "narrower, each line still takes as many as fit"
    ~width:20
    ~expected:"names alpha, beta,\n  gamma, delta,\n  epsilon, zeta,\n  eta, theta."
    names;
  let pattern = "pattern alpha beta gamma delta epsilon zeta eta theta end" in
  check "a repeated child that fits lies on one line" ~width:80 ~expected:pattern pattern;
  check
    "one that does not fills each line, up to the last column"
    ~width:30
    ~expected:"pattern alpha beta gamma delta\n  epsilon zeta eta theta end"
    pattern;
  check
    "and the keyword behind it fills as well"
    ~width:20
    ~expected:"pattern alpha beta\n  gamma delta\n  epsilon zeta eta\n  theta end"
    pattern;
  let list = "list [alpha, beta, gamma, delta, epsilon, zeta, eta, theta]" in
  check
    "a list in brackets that fits lies on one line, with no trailing comma"
    ~width:80
    ~expected:list
    list;
  check
    "one that does not opens its brackets and fills between them"
    ~width:30
    ~expected:"list [\n  alpha, beta, gamma, delta,\n  epsilon, zeta, eta, theta,\n]"
    list;
  check
    "narrower, the lines between the brackets fill to the ruler"
    ~width:20
    ~expected:
      "list [\n  alpha, beta,\n  gamma, delta,\n  epsilon, zeta,\n  eta, theta,\n]"
    list;
  (* [Tail] starts with a [Fill] gap, so what stands before it counts it no
     further than its semicolon. Counted whole, it would take [delta] off the
     line it fits on. *)
  check
    "a list in front of a rule that may break behind its first token keeps its line"
    ~width:30
    ~expected:"rule alpha beta gamma delta;\n  one two three four five six"
    "rule alpha beta gamma delta; one two three four five six";
  (* [Tail] is glued behind the words, which broke. Its own break counts
     from [Rule]'s level, so the note lines up with the words it follows.
     Counted from the line [Tail] starts on, it would stand a step further
     in. *)
  check
    "a rule glued behind one that broke continues at its parent's level"
    ~width:20
    ~expected:"rule alpha beta\n  gamma delta;\n  one two three four five six"
    "rule alpha beta gamma delta; one two three four five six";
  (* The gap in front of [thing] counts the list behind it as far as the
     list's first comma, where the list can end the line. Counted whole, the
     list would take [thing] off the keyword's line. *)
  check
    "a word in front of a list that fills keeps its line"
    ~width:20
    ~expected:"of thing alpha,\n  beta, gamma,\n  delta, epsilon."
    "of thing alpha, beta, gamma, delta, epsilon."
;;

let () = Law.summarise "fills"
