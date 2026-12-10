open StdLabels

let ( ^^ ) = Handsome.Utf8.( ^^ )
let empty = Handsome.Utf8.empty

type break = Ir.Layout.break =
  | Flat
  | Fit
  | Fill
  | Hard of int

type optional_sep = Ir.Layout.optional_sep =
  | Never
  | On_break
  | Always

type position = Ir.Layout.position =
  | Ends_line
  | Starts_line

type sep = Ir.Layout.sep =
  { sep_kind : Ir.Kind.t
  ; text : string
  ; leading : optional_sep
  ; trailing : optional_sep
  ; position : position
  }

type frame = Ir.Layout.frame =
  | Plain
  | Delimited of
      { open_ : Ir.Kind.t
      ; close : Ir.Kind.t
      ; sep : sep option
      ; open_space : bool
      ; pad : bool
      }
  | Separated of sep

type slot = Ir.Layout.slot =
  { kinds : Ir.Kind.t array
  ; repeats : bool
  ; before : break
  ; between : break
  ; after : break
  ; nests : bool
  ; together : bool
  ; handed : bool
  ; space : bool
  }

type rule = Ir.Layout.rule =
  { name : string
  ; kind : Ir.Kind.t
  ; frame : frame
  ; slots : slot array
  ; body : break
  ; inner : break
  ; indent : int
  }

type trivia = Ir.Layout.trivia =
  | Reformat
  | Preserve

type side = Ir.Layout.side =
  | Hug
  | Free
  | Space

type token = Ir.Layout.token =
  { space_before : side
  ; space_after : side
  ; trivia : trivia option
  }

type t = Ir.Layout.t =
  { rules : rule array
  ; of_kind : int array
  ; tokens : token option array
  }

(* Indentation is a count of spaces clamped at zero. handsome has no primitive
   for a line at column zero, so one comes from nesting down by more than any
   document nests up. *)
let column_zero = Handsome.Utf8.nest (-1_000_000) Handsome.Utf8.hardline

(* The bytes the fold may write, and where they come from.

   Law B rests on this: a formatter prints what the tree holds. The predecessor
   left it in a comment, and its [format] wrote a delimiter the tree recorded as
   missing, then wrote one more on every pass.

   So it is a signature instead. A [t] is a token the tree carries or the
   separator a body's policy adds, and there is no third constructor. The one
   exception has a name of its own, so it is easy to find. *)
module Written : sig
  type t

  val of_token : Siesta.Green.token -> t

  (* The separator a body's policy adds in front of its first element or after
     its last. These are the only bytes in the output that the tree does not
     hold.

     A trailing one goes only into a frame the parse closed. Written anywhere
     else it changes the token run, and that changes which frame the next parse
     gives the closer to. A leading one sits between the opener and the first
     element, where no frame boundary moves. *)
  val separator : Ir.Kind.t -> string -> t
  val kind : t -> Ir.Kind.t
  val text : t -> string

  (* The token, with its own newlines in the document rather than inside a text
     node. An unterminated block comment holds them, and so does any comment
     spanning lines.

     A newline inside a text node leaves every enclosing group measuring the
     token as though it could be flat, and the column wrong after it. That is
     D6, and [Handsome.check] rejects it.

     The later lines go back at column zero. Their indentation is already in the
     token's own text, and adding more would change the bytes it matched. *)
  val doc : t -> Ir.Kind.t Handsome.Utf8.t
end = struct
  type t =
    { kind : Ir.Kind.t
    ; text : string
    }

  let of_token t = { kind = Siesta.Green.Token.kind t; text = Siesta.Green.Token.text t }
  let separator kind text = { kind; text }
  let kind t = t.kind
  let text t = t.text

  let doc t =
    let d =
      match String.split_on_char ~sep:'\n' t.text with
      | [] -> empty
      | first :: rest ->
        List.fold_left rest ~init:(Handsome.Utf8.text first) ~f:(fun acc line ->
          acc ^^ column_zero ^^ Handsome.Utf8.text line)
    in
    Handsome.Utf8.annotate t.kind d
  ;;
end

(* Whether a space may follow the last token written. *)
type edge = { space_after : side }

(* [run] is every byte written since the last blank. That is the left-hand side
   of the max-munch test.

   [brk] holds the strongest break any boundary crossed since the last token,
   and [gap] whether a space goes at the boundary in front of the next one. The
   rule holding that boundary sets [gap], and a node's first child leaves it
   alone, because nothing of that node precedes it. Both are requests, and a
   token discharges them. A child that writes nothing discharges nothing, so
   {!node} puts them back rather than letting them reach a token in the frame
   above. *)
type state =
  { last : edge option
  ; run : string
  ; brk : Ir.Layout.break
  ; gap : bool option
  ; held : bool (* The last token written keeps the line the source gave it. *)
  ; written : int (* How many tokens have gone into the document. *)
  ; hard : int
    (* How many line breaks the document holds whatever the ruler: one at a
       boundary that broke hard, and each newline inside a token. *)
  ; first : Written.t option
    (* The first token written since this was [None]. {!walk} reads it to glue
       the first element of a body a second way, behind a leading separator,
       without folding the element twice. *)
  ; yields : bool
    (* Whether the child just folded is a node whose group yields. {!split}
       clears it in front of each child and reads it straight after. *)
  }

let start =
  { last = None
  ; run = ""
  ; brk = Ir.Layout.Flat
  ; gap = None
  ; held = false
  ; written = 0
  ; hard = 0
  ; first = None
  ; yields = false
  }
;;

(* A [Fit] boundary ends the line wherever its rule's group does, and a
   [Fill] one only where what follows it does not fit, so [Fit] is the
   stronger of the two. *)
let stronger (a : Ir.Layout.break) (b : Ir.Layout.break) : Ir.Layout.break =
  match a, b with
  | Hard m, Hard n -> Hard (Int.max m n)
  | (Hard _ as h), _ | _, (Hard _ as h) -> h
  | Fit, _ | _, Fit -> Fit
  | Fill, _ | _, Fill -> Fill
  | Flat, Flat -> Flat
;;

let rec breaks (n : int) : Ir.Kind.t Handsome.Utf8.t =
  if n <= 1 then Handsome.Utf8.hardline else Handsome.Utf8.hardline ^^ breaks (n - 1)
;;

(* The fold has three things to put between the bytes already written and the
   ones about to be: nothing, a space and a line break. {!touch} and {!apart}
   say which of them leave the two reading back as the tokens they are.

   D9's two degenerate cases fall out rather than being named. A lexeme running
   to the end of its line takes a line break and nothing less, and one running
   to the end of the input takes none of the three. Both come from the
   grammar's own automaton, and no class of characters here could stand in for
   it. *)
let settled ~(boundary : string -> int -> Token.boundary) (text : string) (at : int)
  : bool
  =
  match boundary text at with
  | Settled -> true
  | Open | Absent -> false
;;

(* Whether the two may touch.

   A boundary has to hold against the bytes not yet written, as well as the
   ones in hand.

   Where it is open, some token of the run was still being read at the end of
   [next]. The fold ends a run with a blank, so the two tokens may still touch
   where a blank of either kind settles it. [1] and [.] in front of a name are
   that: [1.] could have gone on to be [1.5], and a blank ends that. Where a
   blank does not, the two have opened a lexeme that bytes written later can
   close, and every token in between is gone from the output. [(] and [*] are
   that in a language whose comments are [(* ... *)]. *)
let touch ~(boundary : string -> int -> Token.boundary) ~(run : string) ~(next : string)
  : bool
  =
  run = ""
  || next = ""
  ||
  let at = String.length run in
  match boundary (run ^ next) at with
  | Settled -> true
  | Open ->
    settled ~boundary (run ^ next ^ " ") at && settled ~boundary (run ^ next ^ "\n") at
  | Absent -> false
;;

(* Whether [blank] may stand between the two.

   A blank has to settle things outright. The run starts again behind it, so
   nothing asked later looks back across it.

   And a blank has two boundaries, one on each side of it. The one in front is
   asked about with the run, and the one behind with the blank and [next]
   alone, since a settled boundary is where the lexer starts afresh. Asking
   only about the one behind lets the blank join the token in front of it:
   where [\] and a line break together are one token, a boundary does stand
   behind the line break, and the [\] is gone. *)
let apart
      ~(boundary : string -> int -> Token.boundary)
      ~(run : string)
      ~(next : string)
      (blank : string)
  : bool
  =
  run = ""
  || next = ""
  || (settled ~boundary (run ^ blank ^ next) (String.length run)
      && settled ~boundary (blank ^ next) (String.length blank))
;;

(* [boundary] is the grammar's own lexer. [trace] is how a law counts which of
   the fold's steps a corpus reaches, because a step no input reaches is one no
   law covers. *)
type env =
  { lay : Ir.Layout.t
  ; boundary : string -> int -> Token.boundary
  ; trace : step:string -> kind:Ir.Kind.t -> unit
  ; kind : Ir.Kind.t (* The rule the fold is inside. *)
  ; alt :
      Ir.Kind.t Handsome.Utf8.t -> Ir.Kind.t Handsome.Utf8.t -> Ir.Kind.t Handsome.Utf8.t
    (* The conditional of the frame the fold is inside: its first argument
       where the frame lies flat and its second where it breaks. Outside a
       frame that has one, it is the first. *)
  }

let say (e : env) (step : string) : unit = e.trace ~step ~kind:e.kind

(* Only a token's spacing flags are read at a boundary, so a kind that is not a
   token gives the neutral entry. [trivia] is read of any child. *)
let token (lay : Ir.Layout.t) (k : Ir.Kind.t) =
  match lay.tokens.(k) with
  | Some t -> t
  | None -> Ir.Layout.not_a_token
;;

(* Every space, every line break and every byte of a token goes through here.

   Three things meet at a boundary, and they rank. What the lexer will read
   back outranks the production's break style and the tokens' spacing, because
   neither is a solution where the bytes fuse. So the fold asks about each
   thing the gap may turn into, and writes only what the lexer allows.

   The tokens' spacing says whether a space or nothing is wanted where the
   line does not end, and the lexer may refuse that and allow the other. A
   gap that may end the line is a line break as well when the group it is in
   opens, so the line break is asked about too. Where the lexer refuses it,
   the gap stays on its line. [\] in front of a line break is that, in a
   language where the two together are one token. A break the grammar asks
   for outright is refused the same way. Where the lexer refuses both the
   space and nothing, a line break is all that is left. *)
let glue (e : env) (st : state) (w : Written.t) : Ir.Kind.t Handsome.Utf8.t * state =
  let kind = Written.kind w
  and text = Written.text w in
  let lay = e.lay in
  let leaving ~clears ~(broke : bool) =
    { last =
        Some { space_after = (token lay kind).space_after }
        (* A newline inside a token is not a blank this printed, and the lexer
           does not stop at one. It is a byte of a lexeme still open, which is
           what an unterminated block comment is, so the run carries on. *)
    ; run = (if clears then "" else st.run) ^ text
    ; brk = Flat
    ; gap = None
    ; held = st.held
    ; written =
        (st.written + 1)
        [@assay.skip
          "only compared with the count at a node's entry, so any step that is not zero \
           reads the same"]
    ; hard =
        (st.hard + (if broke then 1 else 0) + if String.contains text '\n' then 1 else 0)
    ; first =
        (match st.first with
         | None -> Some w
         | Some _ as f -> f)
    ; yields = st.yields
    }
  in
  match st.last with
  | None -> empty, leaving ~clears:false ~broke:false
  | Some prev ->
    let spaced =
      match prev.space_after, (token lay kind).space_before with
      | Hug, _ | _, Hug -> false
      | Space, _ | _, Space -> true
      | Free, Free -> Option.value st.gap ~default:true
    in
    let touch () : bool = touch ~boundary:e.boundary ~run:st.run ~next:text in
    let apart (blank : string) : bool =
      apart ~boundary:e.boundary ~run:st.run ~next:text blank
    in
    (* What stands in the gap where the line does not end there: a space,
       which is [true], or nothing. [None] where the lexer takes neither. *)
    let flat () : bool option =
      let found =
        if spaced
        then if apart " " then Some true else if touch () then Some false else None
        else if touch ()
        then Some false
        else if apart " "
        then Some true
        else None
      in
      (match found with
       | Some true -> say e "join-blank"
       | Some false -> say e "join-touching"
       | None -> ());
      found
    in
    let brk, blank =
      match st.brk with
      | Hard _ when apart "\n" ->
        say e "join-newline";
        st.brk, false
      | Hard _ ->
        (match flat () with
         | Some blank -> Flat, blank
         | None ->
           say e "join-none";
           st.brk, false)
      | Flat | Fit | Fill ->
        (match flat () with
         | Some blank ->
           (match st.brk with
            | Fit when apart "\n" -> Fit, blank
            | Fill when apart "\n" -> Fill, blank
            | Flat | Fit | Fill | Hard _ -> Flat, blank)
         | None ->
           say e (if apart "\n" then "join-newline" else "join-none");
           Hard 1, false)
    in
    let d, clears, broke =
      match brk with
      | Hard n ->
        say e "break-hard";
        breaks n, true, true
      | Fit ->
        say e "break-fit";
        (if blank then Handsome.Utf8.line else Handsome.Utf8.softline), blank, false
      | Fill ->
        say e "break-fill";
        (if blank then Handsome.Utf8.line else Handsome.Utf8.softline), blank, false
      | Flat ->
        say e "break-flat";
        (if blank then Handsome.Utf8.text " " else empty), blank, false
    in
    d, leaving ~clears ~broke
;;

(* -- what each child is -------------------------------------------------- *)

type role =
  | Opener
  | Closer
  | Separator
  | Filled
  | Stray

(* What goes in front of a body's first element where the grammar's policy
   owns the leading separator. *)
type head =
  { sep : Ir.Layout.sep
  ; always : bool
    (* [Always] writes it whatever the frame does, [On_break] where it breaks. *)
  ; after : Ir.Layout.break (* The break between the separator and the element. *)
  }

type entry =
  { child : Siesta.Green.child
  ; role : role
  ; held : bool
  ; before : Ir.Layout.break
  ; gap : bool option (* [None] on the first child, which has no gap in this rule. *)
  ; starts_line : bool
    (* The grammar breaks hard in front of this child and its slot does not
       nest, so its line is a new one at the rule's own column. *)
  ; joins : bool
    (* The child sits in a slot whose bodies open together, so the body it
       holds takes no group of its own and opens with the rule the fold is
       inside. *)
  ; inside : bool
    (* The child is a list in a slot that hands the rule's decision on. It
       takes no group of its own either, so its separators break where the
       pair around it opens. *)
  ; head :
      head
        option (* Set on the first element of a body that owns its leading separator. *)
  }

(* The rule for a kind that has none: a sequence, on the lines the source had.
   Recovery builds those nodes, and such a node's extent is whatever it
   swallowed, so a layout taken from its width would move under a reparse and
   the fixed point would go. *)
let unruled : Ir.Layout.rule =
  { name = ""
  ; kind = 0
  ; frame = Plain
  ; slots = [||]
  ; body = Flat
  ; inner = Flat
  ; indent = 0
  }
;;

let kind_of (c : Siesta.Green.child) =
  match c with
  | Siesta.Green.Node n -> Siesta.Green.kind n
  | Siesta.Green.Token t -> Siesta.Green.Token.kind t
;;

let all_space (s : string) : bool =
  String.for_all s ~f:(fun c -> c = ' ' || c = '\t' || c = '\n' || c = '\r')
;;

let sep_of (r : Ir.Layout.rule) =
  match r.frame with
  | Delimited { sep; _ } -> sep
  | Separated s -> Some s
  | Plain -> None
;;

(* The slot a child fills, and whether that slot already held one. The scan runs
   forward from the slot last filled, so two slots admitting the same kind stay
   apart: an infix role's [lhs] and [rhs] are both the block's own kinds, and
   only their order separates them. *)
let slot_of (r : Ir.Layout.rule) ~(prev : int) (k : Ir.Kind.t) : (int * bool) option =
  let n = Array.length r.slots in
  let holds i = Array.exists r.slots.(i).kinds ~f:(fun x -> x = k) in
  if prev >= 0 && r.slots.(prev).repeats && holds prev
  then Some (prev, true)
  else (
    let rec go i =
      if i >= n then None else if holds i then Some (i, false) else go (i + 1)
    in
    go (prev + 1))
;;

(* Where the frame's own delimiters sit among the children. One the parse
   never read is a childless node of the delimiter's kind, so this finds it
   either way. *)
let delimiters (r : Ir.Layout.rule) (cs : Siesta.Green.child array) =
  match r.frame with
  | Delimited { open_; close; _ } ->
    let n = Array.length cs in
    let rec first i =
      if i >= n then -1 else if kind_of cs.(i) = open_ then i else first (i + 1)
    in
    let rec last i =
      if i < 0 then -1 else if kind_of cs.(i) = close then i else last (i - 1)
    in
    let o = first 0 in
    let c = last (n - 1) in
    o, if c > o then c else -1
  | Plain | Separated _ -> -1, -1
;;

(* Every child the document gets, in the order the tree holds them, with what
   the boundary in front of each one does to the line.

   One thing comes out: whitespace whose trivia is [Reformat], because the
   boundaries write the spacing back. Nothing else leaves. *)
(* A child with no bytes: a hole, a delimiter the parse looked for and did not
   find, a token recovery inserted. {!node} writes nothing for one and puts its
   boundary back, so it is the same test spelled in both places. *)
let silent (it : entry) : bool =
  match it.child with
  | Siesta.Green.Node n -> Array.length (Siesta.Green.children_array n) = 0
  | Siesta.Green.Token t -> Siesta.Green.Token.text t = ""
;;

(* The break between two elements of a body. A rule with a separator holds its
   elements in its last slot: the only one of a production, and the one after
   the operand of an enclosed postfix. *)
let between_elements (r : Ir.Layout.rule) : Ir.Layout.break =
  r.slots.(Array.length r.slots - 1).between
;;

let entries
      (e : env)
      (r : Ir.Layout.rule)
      ~hold_all
      ~prev_held
      ~(given : bool)
      (cs : Siesta.Green.child array)
  =
  let lay = e.lay in
  (* A pair hands on its own decision. A plain rule has none, and passes on
     one it was given. A separated rule has no slot marked. *)
  let hands =
    match r.frame with
    | Plain -> given
    | Delimited _ | Separated _ -> true
  in
  let o, c = delimiters r cs in
  let sep_kind =
    match sep_of r with
    | Some s -> Some s.sep_kind
    | None -> None
  in
  (* Which side of a separator a line may end on. Under [Starts_line] the break
     between two elements sits in front of the separator, and the element after
     it keeps the separator's line. *)
  let sep_starts_line =
    match sep_of r with
    | Some { position = Starts_line; _ } -> true
    | Some { position = Ends_line; _ } | None -> false
  in
  (* Whitespace whose trivia is [Reformat]. The boundaries write that spacing
     back, so it is the one thing that leaves. *)
  let dropped (ch : Siesta.Green.child) : bool =
    match ch with
    | Siesta.Green.Token t ->
      (token lay (Siesta.Green.Token.kind t)).trivia = Some Reformat
      && all_space (Siesta.Green.Token.text t)
    | Siesta.Green.Node _ -> false
  in
  let kept = ref [] in
  (* How many line breaks the whitespace dropped in front of a child held. *)
  let nls = ref 0 in
  let prev_slot = ref (-1) in
  (* The [after] of the slot the last filled child sat in. *)
  let after = ref Ir.Layout.Flat in
  let body_started = ref false in
  let seen_open = ref false in
  let elements = ref 0 in
  Array.iteri cs ~f:(fun i ch ->
    let k = kind_of ch in
    let tok = token lay k in
    if dropped ch
    then (
      let s =
        match ch with
        | Siesta.Green.Token t -> Siesta.Green.Token.text t
        | Siesta.Green.Node _ -> ""
      in
      nls
      := !nls + String.fold_left s ~init:0 ~f:(fun n c -> if c = '\n' then n + 1 else n))
    else (
      let recovered =
        match ch with
        | Siesta.Green.Node n -> lay.of_kind.(k) < 0 && Siesta.Green.num_children n > 0
        | Siesta.Green.Token _ -> false
      in
      let held = hold_all || tok.trivia <> None || recovered in
      let again = ref false in
      let role =
        if i = o
        then (
          seen_open := true;
          (* The body starts behind the opener. An operator that encloses its
             operand has the operand in front of its opener, and that is a
             filled child too. Counted as the body's first, it left the first
             argument of [f(a, b)] with no break in front of it: a call that
             did not fit kept [a] on the line of its bracket, and only the
             closer went to a line of its own. *)
          body_started := false;
          Opener)
        else if i = c
        then Closer
        else if Some k = sep_kind && i > o && (c < 0 || i < c)
        then Separator
        else (
          match slot_of r ~prev:!prev_slot k with
          | Some (s, ag) ->
            prev_slot := s;
            again := ag;
            incr elements;
            if ag then say e "repeat";
            Filled
          | None ->
            say e "stray";
            Stray)
      in
      (* What the last child to write anything was. One that writes nothing
         stands between no two tokens, so it is read through. Taken as the
         last child, a missing operand behind a comment let the token after it
         break where the rule said it may. The break then stood in the output
         as a line break behind a comment, which the next pass keeps as the
         source's own, and the two passes laid the rest out differently. *)
      let was_held =
        let rec last (written : entry list) : bool =
          match written with
          | it :: before -> if silent it then last before else it.held
          | [] -> prev_held
        in
        last !kept
      in
      (* A blank line the source has is kept, one at most, where the boundary
         breaks hard anyway: between two statements, two members, or in front
         of a comment on a line of its own. A blank line straight inside a
         delimiter goes. The output then has a blank line where the source did,
         so the next format keeps it too. *)
      let keep_blank (b : Ir.Layout.break) : Ir.Layout.break =
        let inside =
          match !kept with
          | [] -> false
          | { role = Opener; _ } :: _ -> false
          | _ :: _ -> role <> Closer
        in
        match b with
        | Hard n when !nls >= 2 && inside ->
          say e "blank-kept";
          Hard (Int.max n 2)
        | Flat | Fit | Fill | Hard _ -> b
      in
      (* The break the rule declares here, whatever the source had. *)
      let declared : Ir.Layout.break =
        match role with
        | Opener -> Flat
        | Separator ->
          if not sep_starts_line
          then Flat
          else if not !body_started
          then if !seen_open then r.inner else Flat
          else between_elements r
        | Closer ->
          (match !kept, ch with
           (* A frame with nothing in it has nothing to break around. *)
           | { role = Opener; _ } :: _, _ -> Flat
           (* A closer the parse never found writes nothing, so there is
                nothing to break in front of. Leaving the rule's break there
                cuts the run, and the group that settles the line then stops
                short of the tokens the caller writes on it. *)
           | _, Siesta.Green.Node n when Siesta.Green.num_children n = 0 -> Flat
           | _, _ -> r.inner)
        | Stray -> r.body
        | Filled ->
          let after_sep =
            match !kept with
            | { role = Separator; _ } :: _ -> true
            | _ -> false
          in
          if sep_starts_line && after_sep
          then Flat
          else if !seen_open && not !body_started
          then r.inner
          else if !again
          then r.slots.(!prev_slot).between
          else (
            (match !after with
             | Flat -> ()
             | Fit | Fill | Hard _ -> say e "break-after");
            stronger r.slots.(!prev_slot).before !after)
      in
      let before : Ir.Layout.break =
        keep_blank
        @@
        if held || was_held
        then (
          say e (if !nls > 0 then "held-line" else "held-same");
          if !nls > 0 then Hard 1 else Flat)
        else declared
      in
      (* The rule's slots set the gap between two of its children, and its
         frame sets the gaps just inside the delimiters, whatever sits there:
         none, or a space where it pads a body with something in it.
         A separator takes a space on both sides, and [,] removes the one in
         front of it with its own flag. [→] keeps both. *)
      let gap =
        match !kept with
        | [] -> None
        | prev :: _ ->
          Some
            (match prev.role, role with
             | _, Opener ->
               (match r.frame with
                | Delimited { open_space; _ } -> open_space
                | Plain | Separated _ -> true)
             | Opener, Closer -> false
             | Opener, _ | _, Closer ->
               (match r.frame with
                | Delimited { pad; _ } -> pad
                | Plain | Separated _ -> false)
             | _, (Separator | Stray) | Separator, Filled -> true
             | (Closer | Filled | Stray), Filled -> r.slots.(!prev_slot).space)
      in
      (match role with
       | Filled ->
         body_started := true;
         after := r.slots.(!prev_slot).after
       | Opener | Closer | Separator | Stray -> ());
      nls := 0;
      let starts_line =
        (not held)
        && role = Filled
        &&
        match declared with
        | Hard _ when r.slots.(!prev_slot).nests ->
          say e "hard-nested";
          false
        | Hard _ -> true
        | Flat | Fit | Fill -> false
      in
      let joins = role = Filled && r.slots.(!prev_slot).together in
      let inside =
        hands
        && role = Filled
        && r.slots.(!prev_slot).handed
        &&
        match ch with
        | Siesta.Green.Node _ -> true
        | Siesta.Green.Token _ -> false
      in
      kept
      := { child = ch; role; held; before; gap; starts_line; joins; inside; head = None }
         :: !kept));
  let es = Array.of_list (List.rev !kept) in
  let n = Array.length es in
  (* A comment on a line of its own belongs with the line after it: a new line
     where the next child starts one, a continuation where it continues the
     rule. With nothing after it in the rule, it starts a line at the rule's
     own indentation rather than continuing the one before it. *)
  let follows = ref true in
  for i = n - 1 downto 0 do
    let it = es.(i) in
    if not it.held
    then follows := it.starts_line
    else (
      match it.before with
      | Hard _ -> es.(i) <- { it with starts_line = !follows }
      | Flat | Fit | Fill -> ())
  done;
  let index (es : entry array) role =
    let n = Array.length es in
    let rec go i = if i >= n then -1 else if es.(i).role = role then i else go (i + 1) in
    go 0
  in
  (* The leading separator the policy owns, under [On_break] and [Always]. The
     policy writes it itself, so a lone one the source has leaves here, as
     dropped whitespace does, and the first element carries the policy instead.

     Only a lone one, with nothing but the opener in front of it and an element
     with bytes straight after it. Two of them, or a comment or a stray beside
     one, are bytes the policy does not cover, and they are written as they
     stand. The element takes the separator's place at the opener: the break
     there, and the gap. *)
  let es =
    let policy =
      match sep_of r with
      | Some s when s.text <> "" ->
        (match s.leading with
         | Never -> None
         | On_break -> Some (s, false)
         | Always -> Some (s, true))
      | Some _ | None -> None
    in
    let o = index es Opener in
    let rec first i = if i >= n || es.(i).role = Filled then i else first (i + 1) in
    let f = first (o + 1) in
    match policy with
    | Some (s, always) when f < n && not (silent es.(f)) ->
      let after =
        match s.position with
        | Starts_line -> Ir.Layout.Flat
        | Ends_line -> between_elements r
      in
      let head = Some { sep = s; always; after } in
      if f = o + 1
      then (
        es.(f) <- { (es.(f)) with head };
        es)
      else if f = o + 2 && es.(o + 1).role = Separator
      then (
        say e "lead-sep-owned";
        let sep = es.(o + 1) in
        es.(f)
        <- { (es.(f)) with
             before = stronger sep.before es.(f).before
           ; gap = sep.gap
           ; head
           };
        Array.append (Array.sub es ~pos:0 ~len:(o + 1)) (Array.sub es ~pos:f ~len:(n - f)))
      else es
    | Some _ | None -> es
  in
  es, index es Opener, index es Closer
;;

(* -- the walk ------------------------------------------------------------ *)

(* Where the run of children sharing one line ends. A boundary that cannot end
   the line reads [Flat], and the layout settles that on its own, so a run's
   extent is known before anything is rendered. What a boundary prints is
   settled later, from the bytes.

   A child that writes nothing does not end the run, whatever its boundary
   says. The boundary goes back where the child writes nothing, so what follows
   lands on the line before it. *)
let rec flat_end (es : entry array) (i : int) (stop : int) : int =
  if i >= stop
  then i
  else if silent es.(i)
  then flat_end es (i + 1) stop
  else if es.(i).before <> Ir.Layout.Flat
  then i
  else flat_end es (i + 1) stop
;;

(* [indent] is what a boundary of this rule does to the lines after it. A rule
   with one child has none, and nesting it changes nothing: its child starts
   where it does, at its level. *)
let nest_of (r : Ir.Layout.rule) = Handsome.Utf8.nest r.indent

(* [walk env es i stop] is the children in [i, stop), one after another.

   Each child hands back the glue in front of it apart from its own document,
   so the caller can put that glue outside the group it wraps the child in. The
   first child's goes back to this walk's caller for the same reason; the rest
   are written where they fall. *)
let rec walk (e : env) (es : entry array) (i : int) (stop : int) (st : state) =
  if i >= stop
  then empty, empty, st
  else (
    let lead, d, st = step e es.(i) st in
    let rest, st = walk_on e es (i + 1) stop st in
    lead, d ^^ rest, st)

(* The children after the first, each behind its glue. A child behind a [Fill]
   boundary takes a group of its own with that glue, so the boundary ends the
   line where the child does not fit and nowhere else. The group yields, and
   since it starts with its break, a group before it counts none of it. *)
and walk_on (e : env) (es : entry array) (i : int) (stop : int) (st : state) =
  if i >= stop
  then empty, st
  else (
    let it = es.(i) in
    let lead, d, st = step e it st in
    let rest, st = walk_on e es (i + 1) stop st in
    filling e it (lead ^^ d) ^^ rest, st)

and filling (e : env) (it : entry) (d : Ir.Kind.t Handsome.Utf8.t)
  : Ir.Kind.t Handsome.Utf8.t
  =
  match it.before with
  | Fill ->
    say e "filled";
    Handsome.Utf8.group ~yields:true d
  | Flat | Fit | Hard _ -> d

(* One child and the glue in front of it. *)
and step (e : env) (it : entry) (st : state) =
  (* The break this boundary carries, and what stood before it. A child that
     writes nothing had no boundary in front of it, so the request goes back:
     carried on, it would reach a token in some other frame and break a
     boundary outside that frame. *)
  let stood = st.brk
  and stood_gap = st.gap in
  let st = { st with brk = stronger st.brk it.before } in
  let st =
    match it.gap with
    | Some _ as g -> { st with gap = g }
    | None -> st
  in
  match it.head with
  | None -> child e it ~stood ~stood_gap st
  | Some h -> headed e it h ~stood ~stood_gap st

(* [split env es i stop ~nest] is {!walk} over a plain rule's children.

   A plain sequence breaks from its last gap backwards. A group decides each
   gap, and it holds everything to the gap's left and nothing to its right, so
   the outermost decides the last gap and an earlier one breaks only where its
   own group still does not fit. [def f() = match (x) {] at a narrow ruler
   breaks in front of [match] and keeps [def f() =] together.

   [nest] goes on the gaps alone, so a line a gap breaks onto is a
   continuation and steps in. A child behind a gap is indented from the line
   it starts on. Where the gap broke, that line is the rule's continuation.
   A block that opens on the header's last line is then indented from that
   line, whether the header broke or not.

   A child glued to the one before it, with no gap that may break between
   them, starts on that one's line, which may be a line it broke onto. A
   rule glued there continues this one, so its lines step in from this
   rule's level, and an annotation behind a pattern that broke lines up with
   the pattern's second line. Counted from the line it starts on, every
   rule glued behind one that broke stepped in once more. A matched pair
   still opens from its opener's line, and a node with no rule, which only
   recovery makes, keeps the line it starts on. A first child is glued
   too: it starts where its rule does, at its rule's level.

   A child that breaks across lines on its own stays out of every group deciding
   a gap. A group holding a hard line break lays out broken, and the child's own
   lines would otherwise break the gaps on both sides of it. json's
   [{"a": {"b": 1}}] put ["a"], [:] and [{] on three lines when they did. So
   the gap in front of the child closes the groups so far, and the gaps after it
   are decided from the child's last line on.

   Where the grammar breaks hard in front of a child, the line is a new one,
   so that gap takes no [nest]: effekt's definition after its doc comment
   starts where the comment does. A slot that nests keeps the gap a
   continuation, and rust's bounds step in from their [where].

   A group counts a later one on its line at its flat width, so a parameter
   list in front of a long body would open before the body does. A delimited
   rule's group yields: what stands before it counts it as far as its first
   break, which is its opener's line. That reaches only as far as the next
   plain group around it, and every rule here is wrapped in two. So the groups
   of a plain rule yield as well, from its first child that yields with no gap
   in front of it that may break. Up to that child they stay plain. A gap that
   may break has to count flat: with it counted as a break, effekt's
   [def f() = if (x)] kept its line and the brace opened the next one.

   A child whose body opens together with others stays out of the gap groups
   the same way. The body has no group of its own, so its breaks belong to
   whichever group is next around it, and that has to be the rule that holds
   all of them. A gap group around it would take them. So does a list that
   breaks with the brackets around it.

   A delimited or separated body keeps one group, so a list breaks all its
   separators or none.

   A [Fill] gap closes the groups so far like any gap, and then takes a group
   of its own with the child behind it; see {!filling}. *)
and split
      (e : env)
      (es : entry array)
      (i : int)
      (stop : int)
      ~(nest : Ir.Kind.t Handsome.Utf8.t -> Ir.Kind.t Handsome.Utf8.t)
      (st : state)
  =
  let group = Handsome.Utf8.group in
  let from_line (it : entry) (d : Ir.Kind.t Handsome.Utf8.t) : Ir.Kind.t Handsome.Utf8.t =
    let continues =
      match it.child with
      | Siesta.Green.Node n ->
        let k = Siesta.Green.kind n in
        let ri =
          if k < 0 || k >= Array.length e.lay.of_kind then -1 else e.lay.of_kind.(k)
        in
        ri >= 0
        &&
          (match e.lay.rules.(ri).frame with
          | Delimited _ -> false
          | Plain | Separated _ -> true)
      | Siesta.Green.Token _ -> false
    in
    match it.before with
    | Flat when continues ->
      say e "glued";
      d
    | Flat | Fit | Fill | Hard _ -> Handsome.Utf8.from_line d
  in
  let enter (it : entry) (st : state) =
    let st = { st with brk = stronger st.brk it.before; yields = false } in
    match it.gap with
    | Some _ as g -> { st with gap = g }
    | None -> st
  in
  (* [out] is what is settled: everything up to the last child that broke on
     its own. [acc] is what follows it, for the next gap's group to hold, and
     [yields] is whether a child in [acc] yields with no gap in front of it
     that may break. *)
  let rec go
            (i : int)
            ~(out : Ir.Kind.t Handsome.Utf8.t)
            ~(yields : bool)
            (acc : Ir.Kind.t Handsome.Utf8.t)
            (st : state)
    =
    if i >= stop
    then out ^^ group ~yields acc, { st with yields }
    else (
      let it = es.(i) in
      let stood = st.brk
      and stood_gap = st.gap in
      let st = enter it st in
      let lead, d, after = child e it ~stood ~stood_gap st in
      let gap, d =
        if it.starts_line
        then (
          say e "new-line";
          lead, from_line it d)
        else nest lead, from_line it d
      in
      let broke = after.hard > st.hard in
      if broke then say e "split";
      if broke || it.joins || it.inside
      then
        go
          (i + 1)
          ~out:(out ^^ group ~yields (group ~yields acc ^^ gap) ^^ d)
          ~yields:false
          empty
          after
      else (
        let onward = yields || (after.yields && it.before = Ir.Layout.Flat) in
        match it.before with
        | Fill ->
          (* The rule can end the line here whatever else it does, so what
             stands before it counts it no further. *)
          go
            (i + 1)
            ~out
            ~yields:true
            (group ~yields acc ^^ filling e it (gap ^^ d))
            after
        | Flat | Fit | Hard _ ->
          go (i + 1) ~out ~yields:onward (group ~yields acc ^^ gap ^^ d) after))
  in
  if i >= stop
  then empty, empty, st
  else (
    (* The first child's glue goes back to the caller, as {!walk}'s does. *)
    let it = es.(i) in
    let stood = st.brk
    and stood_gap = st.gap in
    let before = st.hard in
    let lead, d, st = child e it ~stood ~stood_gap (enter it st) in
    let d, st =
      if st.hard > before || it.joins || it.inside
      then go (i + 1) ~out:(from_line it d) ~yields:false empty st
      else go (i + 1) ~out:empty ~yields:st.yields (from_line it d) st
    in
    lead, d, st)

(* The first element of a body whose policy owns the leading separator.

   The element is folded once. Only the glue in front of it differs with the
   separator there and without, so the fold records the first token the element
   writes and glues it a second time, behind the separator. Folding the element
   twice would double the work at every level of a nested body.

   The element's own joins hold either way. A boundary the lexer settled starts
   it afresh, so what lexes after that boundary turns on the bytes after it,
   and the bytes in front of the element are all that differ. *)
and headed
      (e : env)
      (it : entry)
      (h : head)
      ~(stood : Ir.Layout.break)
      ~(stood_gap : bool option)
      (st : state)
  =
  let held = st.first in
  let lead, d, after = child e it ~stood ~stood_gap { st with first = None } in
  let first = after.first in
  let after =
    { after with
      first =
        (match held with
         | None -> first
         | Some _ -> held)
    }
  in
  match first with
  | None -> lead, d, after
  | Some w ->
    say e "lead-sep";
    let sep = Written.separator h.sep.sep_kind h.sep.text in
    let sep_lead, behind = glue e st sep in
    let element_lead, _ =
      glue e { behind with brk = stronger behind.brk h.after; gap = Some true } w
    in
    let with_sep = sep_lead ^^ Written.doc sep ^^ element_lead in
    (if h.always then with_sep else e.alt lead with_sep), d, after

and child
      (e : env)
      (it : entry)
      ~(stood : Ir.Layout.break)
      ~(stood_gap : bool option)
      (st : state)
  =
  match it.child with
  | Siesta.Green.Token t ->
    let w = Written.of_token t in
    let lead, st = glue e st w in
    lead, Written.doc w, { st with held = it.held }
  | Siesta.Green.Node n -> node e n ~join:it.joins ~inside:it.inside ~stood ~stood_gap st

and node
      (e : env)
      (n : Siesta.Green.node)
      ~(join : bool)
      ~(inside : bool)
      ~(stood : Ir.Layout.break)
      ~(stood_gap : bool option)
      (st : state)
  =
  let entry = st.written in
  (* [undo] belongs to the boundary in front of this node, which is the enclosing
     rule's, so it traces against the [e] this was called with. *)
  let undo st =
    if st.written = entry
    then (
      if st.brk <> stood || st.gap <> stood_gap then say e "break-back";
      { st with brk = stood; gap = stood_gap })
    else st
  in
  let k = Siesta.Green.kind n in
  let around = e.alt in
  let e = { e with kind = k; alt = (fun flat _ -> flat) } in
  let cs = Siesta.Green.children_array n in
  (* A node with no children stands in for something the parse never read: a
     hole, or a delimiter it looked for and did not find. It has no bytes, so
     nothing is written for it.

     Writing the delimiter back would be repair. The bytes are not in the tree,
     which is why [Green.to_source] gives the input back, so writing one would
     put bytes in the output the source never had. The predecessor wrote them,
     and its output grew one delimiter per pass. *)
  if Array.length cs = 0
  then (
    say e "absent";
    empty, empty, undo st)
  else (
    let ri = e.lay.of_kind.(k) in
    let ruled = ri >= 0 in
    let r = if ruled then e.lay.rules.(ri) else unruled in
    if not ruled then say e "unruled";
    (* Bodies that open together are one decision, made by the rule that holds
       them. A rule with a slot marked so is that rule, unless its own parent
       handed it the decision of a rule further out, which is how the blocks of
       [if] and of the [if] after its [else] come to be one. A delimited rule
       handed the decision is one of the bodies. Neither has a group of its
       own, so the breaks of every body are breaks of the one frame around
       them all, and a trailing separator follows that frame's conditional. *)
    let holds = Array.exists r.slots ~f:(fun (slot : Ir.Layout.slot) -> slot.together) in
    let is_body =
      join
      &&
      match r.frame with
      | Delimited _ -> true
      | Plain | Separated _ -> false
    in
    (* A list that is all a matched pair holds breaks with the pair: an
       argument list that does not fit goes one to a line, and one that fits
       lies flat. Where the separator is the pair's own that is one group
       already. Where the list is a rule of its own between the brackets, the
       pair hands it the decision, and the list takes no group. A plain rule
       that holds such lists passes the decision on to each. Which slots do
       that is the layout's to say, in {!Ir.Layout.slot.handed}.

       A list in a slot marked to open together is another matter. It has no
       brackets, and it keeps the group it had. *)
    let es, o, c =
      entries e r ~hold_all:(not ruled) ~prev_held:st.held ~given:inside cs
    in
    (* The pair indents what it holds, and a handed list is part of that one
       decision. Its own indent on top would put its second element a step
       further in than its first. *)
    let nest = if inside then Fun.id else nest_of r in
    (* A plain rule with a handed child was handed the decision itself, and is
       laid out before this is read. So this is a pair. *)
    let handing = Array.exists es ~f:(fun (it : entry) -> it.inside) in
    let last = Array.length es in
    (* What the body does about a separator after its last element.

       [closed] is the parse having found the frame's closer. A separator written
       into a frame it did not close lets the next parse take a token from
       outside the frame as an element, so the body grows by one on every pass.

       [tail_sep] is a separator the source already has there. Under [On_break]
       that is a request for a broken body, and it is the only way a grammar's
       user can make one directly. Under [Always] the separator is a terminator
       and carries no request. Either way it stays, and no second one is
       written. *)
    let closed =
      c >= 0
      &&
      match es.(c).child with
      | Siesta.Green.Token _ -> true
      | Siesta.Green.Node _ -> false
    in
    let body_end = if c >= 0 then c else last in
    let elt =
      let rec go i =
        if i <= o then -1 else if es.(i).role = Filled then i else go (i - 1)
      in
      go (body_end - 1)
    in
    (* Whether the source already has a separator after the last element, and
       where a lone one sits. Only a lone one is a byte the policy may take
       back: a body holding two keeps both, because the fold writes every token
       the tree holds and one of the two is not a policy's to give. *)
    let tail_sep, lone_sep =
      let rec go (i : int) (n : int) (at : int) =
        if i >= body_end
        then n, at
        else if es.(i).role = Separator
        then go (i + 1) (n + 1) (if n = 0 then i else at)
        else go (i + 1) n at
      in
      let n, at = if elt < 0 then 0, -1 else go (elt + 1) 0 (-1) in
      n > 0, if n = 1 then at else -1
    in
    (* Whether the last byte the body writes came out of a node the layout does
       not rule. That is an error node, which is where recovery puts the tokens
       it could not place.

       A separator written after one of those is swept into it by the next
       parse. This fold reads its own children for a separator already there,
       an error node's contents are not among them, and so it writes another --
       and the body gains one on every pass without ever settling. rust's
       [match]{e(}] is the case: the arm ends in an error node holding [(], and
       [e(] becomes [e(,] becomes [e(,,].

       An inner frame the parse never closed does the same: it is still taking
       tokens where the body ends, so the separator becomes its trailing one
       rather than this body's. rust's [match]{e\te(!}] is that case, where the
       call [e(] has no [)].

       Reading the body's last token instead of its children does not work. An
       element can end in a token of the separator's own kind -- a [Let] in
       grammars/shapes_grammar.ml ends in the [;] that is also its body's
       separator -- and then there is no telling whose it is. *)
    let swept_from =
      let rec last (inside : bool) (c : Siesta.Green.child) : bool option =
        match c with
        | Siesta.Green.Token t ->
          let k = Siesta.Green.Token.kind t in
          if Siesta.Green.Token.text t = "" || (token e.lay k).trivia <> None
          then None
          else Some inside
        | Siesta.Green.Node n ->
          let k = Siesta.Green.kind n in
          let cs = Siesta.Green.children_array n in
          let ri =
            if k < 0 || k >= Array.length e.lay.of_kind then -1 else e.lay.of_kind.(k)
          in
          (* Unruled is an error node. A delimited rule whose closer the parse
             never found is the same thing under another name: both are still
             taking tokens where the body ends, so both take the separator. *)
          let open_frame =
            ri < 0
            ||
            match e.lay.rules.(ri).frame with
            | Ir.Layout.Delimited { close; _ } ->
              not
                (Array.exists cs ~f:(function
                   | Siesta.Green.Token t ->
                     Siesta.Green.Token.kind t = close && Siesta.Green.Token.text t <> ""
                   | Siesta.Green.Node _ -> false))
            | Ir.Layout.Plain | Ir.Layout.Separated _ -> false
          in
          let inside = inside || open_frame in
          let rec back i =
            if i < 0
            then None
            else (
              match last inside cs.(i) with
              | Some _ as found -> found
              | None -> back (i - 1))
          in
          back (Array.length cs - 1)
      in
      let rec body_back i =
        if i <= o
        then false
        else (
          match last false es.(i).child with
          | Some swept -> swept
          | None -> body_back (i - 1))
      in
      body_back
    in
    (* Asked of the body as it ends today, which is what an added separator
       would follow. *)
    let swept_tail = swept_from (body_end - 1) in
    (* Asked of the body without its trailing separator, which is what taking
       one back leaves behind. The two differ, because a separator already
       there is the last token the first one reaches, so it never sees the
       element in front of it. [\[\[j,,\]] is the case: the outer body's
       separator hides an inner frame the parse never closed, and dropping it
       hands that frame the outer's closer on the next pass. *)
    let swept_elt = swept_from elt in
    let policy =
      match sep_of r with
      | Some s when s.text <> "" && elt >= 0 -> Some s
      | Some _ | None -> None
    in
    (* What the body's tail does. It has to be one shape whether the separator
       came from the source or from here: splitting the last run only when the
       fold adds one makes the document's shape depend on that, and the glue then
       lands elsewhere on the pass after the one that added it. *)
    let tail_policy =
      match policy with
      | None -> `Plain
      | Some s ->
        if (not closed) || swept_tail
        then if tail_sep then `Present s else `Plain
        else (
          match s.trailing, tail_sep with
          (* The separator the source has is the one this would have written,
             so it goes under the same conditional rather than being written
             flat. That is what keeps the two passes building one document:
             the separator stops saying anything about how the body was laid
             out, so reading it back cannot move a decision. *)
          | On_break, true when lone_sep >= 0 && not swept_elt -> `Held lone_sep
          | (Never | Always | On_break), true -> `Present s
          | Never, false -> `Plain
          | Always, false -> `Add s
          | On_break, false -> `Maybe s)
    in
    (* Where the body segment ends, which is not always where the body does.
       The closer normally starts its own line, so it sits outside the nest. A
       recovery node beside it can hold it to the body's last line instead, and
       then it belongs to that line. Nesting it changes nothing there, because
       no break is taken. *)
    let body_stop =
      if c >= 0 && es.(c).before = Ir.Layout.Flat
      then flat_end es (c + 1) last
      else body_end
    in
    (* Where the body's own segment starts. Slot zero's boundary is always
       [Flat], so the body's first run lands on the opener's line. *)
    let body_from = flat_end es (o + 1) body_stop in
    (* The separator a policy adds, straight after the last element.

       After the last element because a comment can sit between it and the
       closer, and a separator written past the comment is on the wrong side of
       it.

       [On_break] turns on whether the body broke, which is this frame's group
       and not the element's. {!Handsome.Utf8.framed} is what separates the
       two: the byte stays where it is printed, inside the group that settles
       its line, and the conditional follows the group that decides however
       many groups lie between them.

       What is folded twice is everything after the last element, and only
       that. The separator changes the run, so a token following it on the same
       line glues differently with it and without -- a held comment does, and
       the spacing of one is the difference between a format that settles and
       one that alternates. The element itself is folded once and stays where
       the head put it.

       One shape either way. A separator the source already has is the flat
       branch and one this adds is the broken branch, so the document does not
       change shape on the pass after the one that added it. *)
    let body
          ~(alt :
             Ir.Kind.t Handsome.Utf8.t
             -> Ir.Kind.t Handsome.Utf8.t
             -> Ir.Kind.t Handsome.Utf8.t)
          (first : int)
          (stop : int)
          (st : state)
      =
      let e = { e with alt } in
      match tail_policy with
      (* No policy, so no split: cutting the walk at the last element would
         truncate every run that crosses it. *)
      | `Plain ->
        (match r.frame with
         | Plain -> split e es first stop ~nest st
         | Delimited _ | Separated _ -> walk e es first stop st)
      (* The separator is a child here, so the broken branch walks it and the
         flat branch steps over it. Nothing is written that the tree does not
         hold, and one token of it goes unwritten. *)
      | `Held at ->
        if elt < first || elt >= stop
        then walk e es first stop st
        else (
          let rest ~(sep : bool) (st : state) =
            if sep
            then (
              let l, d, st = walk e es (elt + 1) stop st in
              l ^^ d, st)
            else (
              say e "sep-dropped";
              let l, d, st = walk e es (elt + 1) at st in
              let l2, d2, st = walk e es (at + 1) stop st in
              l ^^ d ^^ l2 ^^ d2, st)
          in
          let lead, head, st = walk e es first (elt + 1) st in
          let without, after_without = rest ~sep:false st in
          let with_sep, _ = rest ~sep:true st in
          lead, head ^^ alt without with_sep, after_without)
      | (`Present s | `Add s | `Maybe s) as p ->
        if elt < first || elt >= stop
        then walk e es first stop st
        else (
          let written = Written.separator s.sep_kind s.text in
          let rest ~(sep : bool) (st : state) =
            let d1, st =
              if not sep
              then empty, st
              else (
                say
                  e
                  (match s.trailing with
                   | Always -> "sep-always"
                   | On_break -> "sep-on-break"
                   | Never -> "sep-never");
                (* Under [Starts_line] the separator takes the break between
                   two elements in front of it, as one the source has does. *)
                let brk =
                  match s.position with
                  | Ends_line -> st.brk
                  | Starts_line -> stronger st.brk (between_elements r)
                in
                let lead, st = glue e { st with gap = Some true; brk } written in
                lead ^^ Written.doc written, st)
            in
            let l, d, st = walk e es (elt + 1) stop st in
            d1 ^^ l ^^ d, st
          in
          let lead, head, st = walk e es first (elt + 1) st in
          let d, st =
            match p with
            | `Present _ -> rest ~sep:false st
            | `Add _ -> rest ~sep:true st
            | `Maybe _ ->
              (* Both foldings start from the state the element left. Taking
                 the state the first one leaves would put the glue of the
                 second in the wrong place. *)
              let without, after_without = rest ~sep:false st in
              let with_sep, _ = rest ~sep:true st in
              alt without with_sep, after_without
          in
          lead, head ^^ d, st)
    in
    let build ~alt =
      let e = { e with alt } in
      if o < 0
      then (
        let lead, d, st = body ~alt 0 last st in
        (* {!split} nests a plain rule's own pieces. *)
        let d =
          match r.frame with
          | Plain -> d
          | Delimited _ | Separated _ -> nest d
        in
        lead, d, st)
      else (
        let lead, head, st = walk e es 0 (o + 1) st in
        let opened_lead, opened, st = walk e es (o + 1) body_from st in
        let inner_lead, inner, st = body ~alt body_from body_stop st in
        let close_lead, rest, st = walk e es body_stop last st in
        ( lead
        , head
          ^^ Handsome.Utf8.nest r.indent (opened_lead ^^ opened ^^ inner_lead ^^ inner)
          ^^ close_lead
          ^^ rest
        , st ))
    in
    (* [framed] builds its body inside the callback, because the conditional it
       hands out is only in scope there. The fold's state comes back out beside
       the document, which the callback has no room for, so it is put down as
       the body is built. [framed] calls the body once.

       Only [On_break] needs one, at either end, whether the separator comes
       from here or from the tree. The other policies write theirs either way,
       so there is nothing for a conditional to turn on, and a plain group is
       what they take. *)
    let head_turns =
      Array.exists es ~f:(fun (it : entry) ->
        match it.head with
        | Some { always = false; _ } -> true
        | Some { always = true; _ } | None -> false)
    in
    (* A delimited rule breaks after its opener, so it yields whatever it
       holds. A plain rule yields where {!split} marked its groups, and the
       state holds that once the children are folded. A separated list has no
       opener to end the line on, and yields only where its elements fill:
       then its first separator is where it can end the line. *)
    let yields (folded : state) : bool =
      match r.frame with
      | Delimited _ -> true
      | Separated _ -> between_elements r = Fill
      | Plain ->
        if folded.yields then say e "yields";
        folded.yields
    in
    let framed ~(yields : bool) =
      let out = ref None in
      let d =
        Handsome.Utf8.framed ~yields (fun alt ->
          let lead, d, st = build ~alt in
          out := Some (lead, st);
          Handsome.Utf8.annotate k d)
      in
      match !out with
      | Some (lead, st) -> lead, d, { (undo st) with yields }
      | None -> invalid_arg "Layout.node: framed did not build its body"
    in
    if is_body || (join && holds)
    then (
      say e "joined";
      let lead, d, st = build ~alt:around in
      lead, Handsome.Utf8.annotate k d, undo st)
    else if inside
    then (
      say e "handed";
      let lead, d, st = build ~alt:around in
      lead, Handsome.Utf8.annotate k d, undo st)
    else if holds || handing
    then framed ~yields:true
    else (
      match tail_policy, head_turns with
      | (`Plain | `Present _ | `Add _), false ->
        let lead, d, st = build ~alt:(fun flat _ -> flat) in
        let yields = yields st in
        ( lead
        , Handsome.Utf8.group ~yields (Handsome.Utf8.annotate k d)
        , { (undo st) with yields } )
      | (`Plain | `Present _ | `Add _), true | (`Maybe _ | `Held _), _ ->
        (* Only a rule with a separator comes here, and its frame settles
         whether it yields before anything is folded. *)
        framed ~yields:(yields st)))
;;

let fit : Handsome.fit = Handsome.Line

let doc
      ?(trace = fun ~step:(_ : string) ~kind:(_ : Ir.Kind.t) -> ())
      (lay : Ir.Layout.t)
      ~boundary
      n
  =
  let kind = Siesta.Green.kind n in
  let lead, d, _ =
    node
      { lay; boundary; trace; kind; alt = (fun flat _ -> flat) }
      n
      ~join:false
      ~inside:false
      ~stood:Ir.Layout.Flat
      ~stood_gap:None
      start
  in
  lead ^^ d
;;

let format
      ?trace
      (lay : Ir.Layout.t)
      ~(boundary : string -> int -> Token.boundary)
      ~(width : int)
      (n : Siesta.Green.node)
  : string
  =
  Handsome.Utf8.to_string
    (fst (Handsome.Utf8.render ~fit ~width (doc ?trace lay ~boundary n)))
;;
