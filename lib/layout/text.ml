open StdLabels

let ints ppf ks = Array.iter ks ~f:(fun k -> Format.fprintf ppf " %d" k)

let break (ppf : Format.formatter) (b : Ir.Layout.break) : unit =
  match b with
  | Flat -> Format.pp_print_string ppf "flat"
  | Fit -> Format.pp_print_string ppf "fit"
  | Fill -> Format.pp_print_string ppf "fill"
  | Hard n -> Format.fprintf ppf "(hard %d)" n
;;

let optional_sep (ppf : Format.formatter) (t : Ir.Layout.optional_sep) : unit =
  Format.pp_print_string
    ppf
    (match t with
     | Never -> "never"
     | On_break -> "on-break"
     | Always -> "always")
;;

let sep (ppf : Format.formatter) (s : Ir.Layout.sep) : unit =
  Format.fprintf
    ppf
    "(sep %d %a %a%s)"
    s.sep_kind
    optional_sep
    s.leading
    optional_sep
    s.trailing
    (match s.position with
     | Ends_line -> ""
     | Starts_line -> " starts-line")
;;

let frame (ppf : Format.formatter) (f : Ir.Layout.frame) : unit =
  match f with
  | Plain -> Format.pp_print_string ppf "(frame plain)"
  | Delimited { open_; close; sep = s; open_space; pad } ->
    Format.fprintf ppf "(frame delimited %d %d" open_ close;
    if open_space then Format.pp_print_string ppf " open-space";
    if pad then Format.pp_print_string ppf " pad";
    (match s with
     | None -> ()
     | Some s -> Format.fprintf ppf " %a" sep s);
    Format.pp_print_string ppf ")"
  | Separated s -> Format.fprintf ppf "(frame separated %a)" sep s
;;

let token (ppf : Format.formatter) (k : int) (t : Ir.Layout.token) : unit =
  Format.fprintf
    ppf
    "  (token %d%s%s"
    k
    (match t.space_before with
     | Hug -> ""
     | Free -> " before"
     | Space -> " space-before")
    (match t.space_after with
     | Hug -> ""
     | Free -> " after"
     | Space -> " space-after");
  (match t.trivia with
   | None -> ()
   | Some Reformat -> Format.pp_print_string ppf " reformat"
   | Some Preserve -> Format.pp_print_string ppf " preserve");
  Format.pp_print_string ppf ")\n"
;;

let after (ppf : Format.formatter) (b : Ir.Layout.break) : unit =
  match b with
  | Flat -> ()
  | Fit | Fill | Hard _ -> Format.fprintf ppf " (after %a)" break b
;;

let slot (ppf : Format.formatter) (s : Ir.Layout.slot) : unit =
  Format.fprintf
    ppf
    "    (slot (kinds%a)%s (before %a) (between %a)%a%s%s%s%s)\n"
    ints
    s.kinds
    (if s.repeats then " repeats" else "")
    break
    s.before
    break
    s.between
    after
    s.after
    (if s.nests then " nests" else "")
    (if s.together then " together" else "")
    (if s.handed then " handed" else "")
    (if s.space then "" else " tight")
;;

let rule (ppf : Format.formatter) (i : int) (r : Ir.Layout.rule) : unit =
  Format.fprintf ppf "  (rule %d %s %d\n" i r.name r.kind;
  Format.fprintf ppf "    %a\n" frame r.frame;
  Format.fprintf
    ppf
    "    (body %a) (inner %a) (indent %d)"
    break
    r.body
    break
    r.inner
    r.indent;
  Format.pp_print_string ppf "\n";
  Array.iter r.slots ~f:(slot ppf);
  Format.pp_print_string ppf "  )\n"
;;

(* A kind with no token entry is a node's, and a node's layout is its rule. So
   the token section runs one line per token and the rule section one block per
   rule. *)
let pp (ppf : Format.formatter) (l : Ir.Layout.t) : unit =
  Format.pp_print_string ppf "(layout\n";
  Array.iteri l.tokens ~f:(fun k t ->
    match t with
    | None -> ()
    | Some t -> token ppf k t);
  Array.iteri l.rules ~f:(rule ppf);
  Format.pp_print_string ppf ")\n"
;;
