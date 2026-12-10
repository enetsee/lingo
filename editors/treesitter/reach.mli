(** What a file can reach.

    A file starts at the grammar's first root. The other roots are entry
    points for a parser, and a file reaches one only through a rule that
    refers to it. tree-sitter has one rule to start at, and a query that
    names a node the grammar left out does not load. So the grammar and the
    queries both hold only what a file can reach. *)

type t

(** The grammar's first root, where it has one. *)
val file_root : Core.Facts.t -> Core.Rule.id option

val of_facts : Core.Facts.t -> t

(** Whether a file reaches the rule. *)
val rule : t -> Core.Rule.id -> bool

(** Whether a file reaches the kind: a rule's, or a token's. Trivia is
    reached everywhere. *)
val kind : t -> Core.Kind.t -> bool
