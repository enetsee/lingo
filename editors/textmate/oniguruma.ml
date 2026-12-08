open StdLabels

(* [-] is a metacharacter inside a character class and literal outside one,
   and nothing here emits a class, so it is left alone. [/] is not a
   metacharacter at all; escaping it would be noise in a file a person
   reads. *)
let metacharacters = "\\.[]{}()*+?|^$"

let escape (s : string) : string =
  let buf = Buffer.create (String.length s + 4) in
  String.iter s ~f:(fun c ->
    if String.contains metacharacters c then Buffer.add_char buf '\\';
    Buffer.add_char buf c);
  Buffer.contents buf
;;

(* A word character, as the [\b] test below reads one.

   Oniguruma reads UTF-8 and keys [\w] off the Unicode general category, so
   a letter such as [é] or [λ] is one and an arrow such as [→] is not.
   Carrying a category table here to separate those would be a dependency
   for one predicate, so everything above ASCII counts as a word character.
   The error runs one way: a keyword spelled in a non-ASCII symbol takes a
   boundary anchor it did not need, and it matches anyway, because the
   anchor is zero-width beside a non-word neighbour. ASCII is exact, and a
   grammar writes its symbols in ASCII. *)
let is_word_byte (c : char) : bool =
  match c with
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true
  | c -> Char.code c >= 0x80
;;

let is_word_shaped (text : string) : bool =
  String.length text > 0
  && is_word_byte text.[0]
  && is_word_byte text.[String.length text - 1]
;;

(* A literal, anchored where an anchor fires.

   A keyword takes [\bfoo\b], so that the [in] inside [int] stays plain.
   A keyword spelled [->] takes neither anchor, because [\b->\b] matches
   nothing at all. The predecessor rejected such a grammar. Emitting the
   punctuation form instead reaches the same place without turning a legal
   grammar into an error. *)
let literal (text : string) : string =
  if is_word_shaped text then "\\b" ^ escape text ^ "\\b" else escape text
;;

let of_token (token : Core.Token.def) : (string, string) result =
  match token.klass with
  | Core.Grammar.Keyword text -> Ok (literal text)
  | Core.Grammar.Punctuation text -> Ok (escape text)
  | Core.Grammar.Pattern { textmate = Some source; _ } -> Ok source
  | Core.Grammar.Pattern { textmate = None; lexer; _ } -> Redfa.Regex.to_oniguruma lexer
;;

(* The bytes that would carry a literal on into a longer one.

   Keywords and punctuation are both searched. A grammar may declare [->] as
   a keyword, and a keyword spelled in punctuation takes no boundary anchor,
   so it is exposed to the same race. *)
let longer_literals (facts : Core.Facts.t) (text : string) : string list =
  let width = String.length text in
  let extensions =
    Array.fold_left
      Core.Facts.(facts.tokens)
      ~init:[]
      ~f:(fun acc (other : Core.Token.def) ->
        match Core.Token.text other with
        | Some other_text
          when String.length other_text > width
               && String.equal (String.sub other_text ~pos:0 ~len:width) text ->
          (* One byte is not one codepoint, so take the whole tail. An
             alternation of tails is as tight as an alternation of first
             characters and needs no decoding. *)
          String.sub other_text ~pos:width ~len:(String.length other_text - width) :: acc
        | _ -> acc)
  in
  List.sort_uniq ~cmp:String.compare extensions
;;

(* The keywords a pattern token would also match.

   lingo's lexer gives a keyword priority over a pattern of the same length,
   so [pub] is never an identifier. A TextMate pattern list has no such rule.
   A per-child identifier pattern comes before the grammar-wide token entry,
   so it takes [pub] first and the keyword scope never fires. Only a keyword
   with a word shape can be fenced off. The [\b] after it is what stops the
   fence taking the [pub] at the front of [public]. *)
let shadowed_keywords (facts : Core.Facts.t) (token : Core.Token.def) : string list =
  let ast = lazy (Redfa.Regex.to_ast token.regex) in
  Array.fold_left
    Core.Facts.(facts.tokens)
    ~init:[]
    ~f:(fun acc (other : Core.Token.def) ->
      match other.klass with
      | Core.Grammar.Keyword text
        when is_word_shaped text && Redfa.Ast.eval (Lazy.force ast) text -> text :: acc
      | Core.Grammar.Keyword _ | Core.Grammar.Punctuation _ | Core.Grammar.Pattern _ ->
        acc)
  |> List.sort_uniq ~cmp:String.compare
;;

let neutralise (s : string) : string =
  let width = String.length s in
  let buf = Buffer.create (width + 8) in
  let in_class = ref false in
  let i = ref 0 in
  while !i < width do
    let c = s.[!i] in
    if c = '\\' && !i + 1 < width
    then (
      Buffer.add_char buf c;
      Buffer.add_char buf s.[!i + 1];
      i := !i + 2)
    else (
      if c = '[' && not !in_class
      then in_class := true
      else if c = ']' && !in_class
      then in_class := false;
      if c = '(' && (not !in_class) && not (!i + 1 < width && s.[!i + 1] = '?')
      then Buffer.add_string buf "(?:"
      else Buffer.add_char buf c;
      incr i)
  done;
  Buffer.contents buf
;;

(* -- what the lexer takes instead -------------------------------------------

   The lexer takes the longest match over every token, and the first token
   declared where two are as long. A token's regex alone matches wherever
   the token could, so it also matches the front of a longer token: a
   number matches the [2026] of [2026-01-01], and [.] the front of
   [.equal]. Each guard below keeps a regex to the text the lexer gives its
   token, and to all of it.

   Two literals and a keyword against a name have guards of their own,
   above. These are for the rest. *)

let anything : Redfa.Regex.t = Redfa.Regex.star Redfa.Regex.any
let matches_nothing (regex : Redfa.Regex.t) : bool = Redfa.Regex.is_empty_language regex

(* Whether the lexer can give [other] text that [token] matches the front
   of, or all of where [other] is declared first. *)
let can_beat (token : Core.Token.def) (other : Core.Token.def) : bool =
  (not
     (matches_nothing
        (Redfa.Regex.inter
           other.regex
           (Redfa.Regex.seq token.regex (Redfa.Regex.plus Redfa.Regex.any)))))
  || (other.id < token.id
      && not (matches_nothing (Redfa.Regex.inter other.regex token.regex)))
;;

(* Whether no match of [token] holds a whole match of [other] at its front.
   Then wherever [other] matches, the lexer takes something longer than
   [token] could, and a lookahead for [other] in front of [token] is
   exact. *)
let front_of (token : Core.Token.def) (other : Core.Token.def) : bool =
  matches_nothing (Redfa.Regex.inter token.regex (Redfa.Regex.seq other.regex anything))
;;

(* The tokens that can take text [token] matches, leaving out the two kinds
   the older guards cover. *)
let rivals (facts : Core.Facts.t) (token : Core.Token.def) : Core.Token.def list =
  let is_keyword (other : Core.Token.def) : bool =
    match other.klass with
    | Core.Grammar.Keyword text -> is_word_shaped text
    | Core.Grammar.Punctuation _ | Core.Grammar.Pattern _ -> false
  in
  let literal (other : Core.Token.def) : bool = Core.Token.text other <> None in
  Array.to_list Core.Facts.(facts.tokens)
  |> List.filter ~f:(fun (other : Core.Token.def) ->
    other.id <> token.id
    && (not (literal token && literal other))
    && (not (is_keyword other && not (literal token)))
    && can_beat token other)
;;

(* The strings that lead into a state [ends] holds, as a regex. [starts]
   are the first steps, each a regex and the state it leads to. Where
   [first] is set, a path stops at the first state [ends] holds. *)
let paths
      (dfa : Redfa.Dfa.t)
      ~(starts : (Redfa.Regex.t * int) list)
      ~(ends : int -> bool)
      ~(first : bool)
  : Redfa.Regex.t option
  =
  let start = -1 in
  let finish = -2 in
  let edges : (int * int, Redfa.Regex.t) Hashtbl.t = Hashtbl.create 32 in
  let add (from : int) (into : int) (regex : Redfa.Regex.t) : unit =
    match Hashtbl.find_opt edges (from, into) with
    | Some held -> Hashtbl.replace edges (from, into) (Redfa.Regex.alt held regex)
    | None -> Hashtbl.replace edges (from, into) regex
  in
  let seen = Hashtbl.create 32 in
  let rec visit (state : int) : unit =
    if not (Hashtbl.mem seen state)
    then (
      Hashtbl.replace seen state ();
      if ends state then add state finish Redfa.Regex.eps;
      if not (first && ends state)
      then
        List.iter (Redfa.Dfa.transitions dfa state) ~f:(fun (chars, into) ->
          if not (Redfa.Dfa.is_dead dfa into)
          then (
            add state into (Redfa.Regex.chars chars);
            visit into)))
  in
  List.iter starts ~f:(fun (regex, into) ->
    add start into regex;
    visit into);
  (* Eliminate every state, one at a time, until one edge runs from the
     start to the finish. *)
  Hashtbl.iter
    (fun (state : int) () ->
       let into = ref [] in
       let out = ref [] in
       let loop = ref None in
       Hashtbl.iter
         (fun (from, towards) regex ->
            if from = state && towards = state
            then loop := Some regex
            else if towards = state
            then into := (from, regex) :: !into
            else if from = state
            then out := (towards, regex) :: !out)
         edges;
       let around =
         match !loop with
         | Some regex -> Redfa.Regex.star regex
         | None -> Redfa.Regex.eps
       in
       List.iter !into ~f:(fun (from, _) -> Hashtbl.remove edges (from, state));
       List.iter !out ~f:(fun (towards, _) -> Hashtbl.remove edges (state, towards));
       Hashtbl.remove edges (state, state);
       List.iter !into ~f:(fun (from, before) ->
         List.iter !out ~f:(fun (towards, after) ->
           add from towards (Redfa.Regex.seqs [ before; around; after ]))))
    seen;
  Hashtbl.find_opt edges (start, finish)
;;

(* The strings that carry the lexer from [state] on to a longer token, as a
   lookahead that keeps a match from ending in [state] where one follows.
   [allowed] is where such a string may start. *)
let longer_from (dfa : Redfa.Dfa.t) (state : int) ~(allowed : Ucharset.t)
  : (string, string) result
  =
  let starts =
    List.filter_map (Redfa.Dfa.transitions dfa state) ~f:(fun (chars, into) ->
      let chars = Ucharset.inter chars allowed in
      if Ucharset.is_empty chars || Redfa.Dfa.is_dead dfa into
      then None
      else Some (Redfa.Regex.chars chars, into))
  in
  match
    paths dfa ~starts ~ends:(fun state -> Redfa.Dfa.accepts dfa state <> []) ~first:true
  with
  | None -> Ok ""
  | Some regex ->
    Result.map
      (fun (text : string) -> "(?!" ^ neutralise text ^ ")")
      (Redfa.Regex.to_oniguruma regex)
;;

let automaton (token : Core.Token.def) (rivals : Core.Token.def list) : Redfa.Dfa.t =
  Redfa.Dfa.of_tokens
    (List.map (token :: rivals) ~f:(fun (other : Core.Token.def) -> other.id, other.regex))
;;

(* What follows a literal: a lookahead for the text that would carry it on
   into a rival. A keyword's own [\b] already stands for a word character
   after it, so only the rest is looked for. *)
let after_literal (facts : Core.Facts.t) (token : Core.Token.def) (text : string)
  : (string, string) result
  =
  match rivals facts token with
  | [] -> Ok ""
  | rivals ->
    let dfa = automaton token rivals in
    let rec walk (state : int option) (at : int) : int option =
      match state with
      | None -> None
      | Some state when at >= String.length text -> Some state
      | Some state ->
        let decoded = String.get_utf_8_uchar text at in
        let codepoint = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
        walk
          (List.find_map (Redfa.Dfa.transitions dfa state) ~f:(fun (chars, into) ->
             if Ucharset.mem chars codepoint then Some into else None))
          (at + Uchar.utf_decode_length decoded)
    in
    let allowed =
      if is_word_shaped text
      then
        Ucharset.comp
          (Ucharset.union
             (Ucharset.of_intervals [ 0x30, 0x39; 0x41, 0x5A; 0x5F, 0x5F; 0x61, 0x7A ])
             (Ucharset.range ~lo:0x80 ~hi:Ucharset.max_codepoint))
      else Ucharset.all
    in
    (match walk (Some (Redfa.Dfa.initial dfa)) 0 with
     | Some state -> longer_from dfa state ~allowed
     | None -> Ok "")
;;

let lookaheads (regexes : (string, string) result list) : (string, string) result =
  List.fold_left regexes ~init:(Ok []) ~f:(fun acc regex ->
    match acc, regex with
    | Ok held, Ok regex -> Ok (held @ [ neutralise regex ])
    | (Error _ as error), _ | _, (Error _ as error) -> error)
  |> Result.map (function
    | [] -> ""
    | alternatives -> "(?!" ^ String.concat ~sep:"|" alternatives ^ ")")
;;

(* A pattern with its rivals kept off. A rival whose every match is longer
   than any match of the pattern it starts with is looked for in front.
   Where one is not, the pattern is written out from the automaton instead:
   for each way a match can end, the matches that end that way, and a
   lookahead for what would carry them on into a longer token. *)
let pattern_against (facts : Core.Facts.t) (token : Core.Token.def)
  : (string, string) result
  =
  let fronts, mixed = List.partition (rivals facts token) ~f:(front_of token) in
  (* A rival whose matches all start with a match of another is covered by
     that one: [date] covers [datetime]. *)
  let covers (wide : Core.Token.def) (narrow : Core.Token.def) : bool =
    matches_nothing
      (Redfa.Regex.inter
         narrow.regex
         (Redfa.Regex.complement (Redfa.Regex.seq wide.regex anything)))
  in
  let fronts =
    List.fold_left fronts ~init:[] ~f:(fun kept (other : Core.Token.def) ->
      if List.exists kept ~f:(fun wide -> covers wide other)
      then kept
      else List.filter kept ~f:(fun narrow -> not (covers other narrow)) @ [ other ])
  in
  let front = lookaheads (List.map fronts ~f:of_token) in
  let body =
    match mixed with
    | [] -> of_token token
    | mixed ->
      let dfa = Redfa.Dfa.minimise (automaton token mixed) in
      let won = ref [] in
      Redfa.Dfa.iter_states dfa (fun state ->
        match Redfa.Dfa.accepts dfa state with
        | head :: _ when head = token.id -> won := state :: !won
        | _ -> ());
      let ahead =
        List.map (List.rev !won) ~f:(fun state ->
          state, longer_from dfa state ~allowed:Ucharset.all)
      in
      (match
         List.find_map ahead ~f:(fun (_, ahead) ->
           match ahead with
           | Error reason -> Some reason
           | Ok _ -> None)
       with
       | Some reason -> Error reason
       | None ->
         let ahead =
           List.map ahead ~f:(fun (state, ahead) -> state, Result.value ahead ~default:"")
         in
         let groups =
           List.fold_left ahead ~init:[] ~f:(fun groups (state, lookahead) ->
             match List.assoc_opt lookahead groups with
             | Some states ->
               (lookahead, state :: states) :: List.remove_assoc lookahead groups
             | None -> groups @ [ lookahead, [ state ] ])
         in
         let alternatives =
           List.map groups ~f:(fun (lookahead, states) ->
             match
               paths
                 dfa
                 ~starts:[ Redfa.Regex.eps, Redfa.Dfa.initial dfa ]
                 ~ends:(fun state -> List.mem state ~set:states)
                 ~first:false
             with
             | None -> Ok None
             | Some regex ->
               Result.map
                 (fun text -> Some ("(?:" ^ neutralise text ^ ")" ^ lookahead))
                 (Redfa.Regex.to_oniguruma regex))
         in
         (match
            List.find_map alternatives ~f:(function
              | Error reason -> Some reason
              | Ok _ -> None)
          with
          | Some reason -> Error reason
          | None ->
            Ok
              ("(?:"
               ^ String.concat
                   ~sep:"|"
                   (List.filter_map alternatives ~f:(function
                      | Ok text -> text
                      | Error _ -> None))
               ^ ")")))
  in
  match front, body with
  | Ok front, Ok body -> Ok (front ^ body)
  | (Error _ as error), _ | _, (Error _ as error) -> error
;;

let of_token_in_list (facts : Core.Facts.t) (token : Core.Token.def)
  : (string, string) result
  =
  match of_token token, Core.Token.text token with
  | (Error _ as error), _ -> error
  | Ok regex, Some text ->
    Result.map (fun after -> regex ^ after) (after_literal facts token text)
  | Ok _, None -> pattern_against facts token
;;

let of_token_at_child (facts : Core.Facts.t) (token : Core.Token.def)
  : (string, string) result
  =
  match of_token_in_list facts token, Core.Token.text token with
  | Ok regex, None ->
    (match shadowed_keywords facts token with
     | [] -> Ok regex
     | keywords ->
       let alternatives = String.concat ~sep:"|" (List.map keywords ~f:escape) in
       Ok ("(?!(?:" ^ alternatives ^ ")\\b)" ^ regex))
  | Ok regex, Some text when not (is_word_shaped text) ->
    (match longer_literals facts text with
     | [] -> Ok regex
     | tails ->
       let alternatives = String.concat ~sep:"|" (List.map tails ~f:escape) in
       Ok (regex ^ "(?!" ^ alternatives ^ ")"))
  | result, _ -> result
;;

let trivia_separator (facts : Core.Facts.t) : string =
  let parts =
    Array.fold_left
      Core.Facts.(facts.tokens)
      ~init:[]
      ~f:(fun acc (token : Core.Token.def) ->
        if not (Core.Token.is_trivia token)
        then acc
        else (
          match of_token token with
          | Ok regex -> ("(?:" ^ regex ^ ")") :: acc
          | Error _ -> acc))
  in
  match List.rev parts with
  | [] -> "\\s*+"
  | parts -> "(?>" ^ String.concat ~sep:"|" parts ^ ")*"
;;
