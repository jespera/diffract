(** Change-summary pattern layer: convert a tree-sitter node to the internal
    [pat_node] representation ([of_src]), render an [edit_pat] back to
    .pat-style spatch text ([render_*]), and anti-unify pattern pairs
    ([anti_unify_*]). Depends only on {!Cs_types} and {!Tree}. *)

open Cs_types

(* ── Conversion ──────────────────────────────────────────────────── *)

(** Build the inter-child template for a tree-sitter node. Walks the node's byte
    range from [start_byte] to [end_byte], emitting [Lit] parts for source bytes
    outside any kept child and [Slot j] for the [j]-th kept child (0-based among
    kept children). Children for which [keep c = false] have their byte range
    absorbed into the surrounding [Lit] so the rendered output preserves the
    original surface text. Captures source bytes that the grammar consumes
    silently (e.g. string-literal quote delimiters in Kotlin/TS, or
    leading/trailing whitespace inside a parenthesised list). *)
let build_template ~source ~(node : Tree.src Tree.t)
    ?(keep = fun (_ : Tree.src Tree.t) -> true) () : template_part list =
  let parts = ref [] in
  let push p = parts := p :: !parts in
  let cursor = ref node.start_byte in
  let emit_lit_upto upto =
    if upto > !cursor then
      push (Lit (String.sub source !cursor (upto - !cursor)));
    cursor := upto
  in
  let kept_idx = ref 0 in
  List.iter
    (fun (c : _ Tree.child) ->
      if keep c.node then begin
        emit_lit_upto c.node.start_byte;
        push (Slot !kept_idx);
        incr kept_idx;
        cursor := c.node.end_byte
      end
        (* else: dropped child — leave cursor alone so its bytes are
         absorbed into the next Lit emit. *))
    node.children;
  emit_lit_upto node.end_byte;
  List.rev !parts

let is_ws c = c = ' ' || c = '\t' || c = '\n' || c = '\r'

(** True if a byte at the node's EDGES (before its first child or after its
    last) that is not covered by a child is non-whitespace. These are
    "silently-consumed wrapping delimiters" — bytes the grammar embeds in the
    parent node's text but does not expose as children, and that wrap the node's
    content into one surface token (e.g. the surrounding quotes of a string
    literal in Kotlin/TS, the slashes of a regex literal). Treat such nodes as
    leaves during [of_src]: anti-unification then holes the whole node when its
    content varies, rather than holing inside the delimiters and rendering a
    placeholder embedded inside a string literal — which the pattern parser
    would misread as the literal characters of the delimited token rather than
    as a metavariable.

    INTERIOR-only silent bytes do not count: they are separators *between* real
    tokens (the hidden [.] of a Kotlin dotted [identifier], whose only exposed
    children are the [simple_identifier] segments). Recursing into such a node
    is safe — the separators survive in the template's [Lit] segments, and a
    hole at a child renders as its own leaf ([import android.arch.lifecycle._H0]
    lexes [_H0] as one identifier). Flattening them instead makes the whole path
    an opaque leaf, which blocks anti-unification from generalising across sites
    that vary only in one segment (per-class import rules instead of one
    class-name-metavar rule). *)
let has_silent_concrete_delimiters ~source ~(node : Tree.src Tree.t) : bool =
  let non_ws_in a b =
    let found = ref false in
    for i = a to b - 1 do
      if not (is_ws source.[i]) then found := true
    done;
    !found
  in
  match node.children with
  | [] -> false (* childless named nodes are already leaves in [of_src] *)
  | (first : _ Tree.child) :: _ ->
      let last =
        List.fold_left (fun (acc : _ Tree.child) c -> c) first node.children
      in
      non_ws_in node.start_byte first.node.start_byte
      || non_ws_in last.node.end_byte node.end_byte

(** Some grammars (TypeScript, JavaScript) expose string-literal quotes as
    unnamed child nodes rather than consuming them silently. These nodes have
    full byte-coverage by children (so [has_silent_concrete_delimiters] misses
    them) but still wrap their content in tokens that would sandwich any
    rendered hole into a string-literal token. Treat as a leaf when an unnamed
    child has text equal to a string-quote character. Limited to double-quote,
    single-quote, and backtick; the slash is excluded because it is also the
    division operator and would misclassify binary expressions. *)
let has_quote_delim_children ~source ~(node : Tree.src Tree.t) : bool =
  List.exists
    (fun (c : _ Tree.child) ->
      if c.node.is_named then false
      else
        match Tree.text source c.node with
        | "\"" | "'" | "`" -> true
        | _ -> false)
    node.children

let rec of_src source (n : Tree.src Tree.t) : pat_node =
  if n.children = [] && n.is_named then
    Leaf { node_type = n.node_type; value = Tree.text source n }
  else if
    n.is_named
    && (has_silent_concrete_delimiters ~source ~node:n
       || has_quote_delim_children ~source ~node:n)
  then Leaf { node_type = n.node_type; value = Tree.text source n }
  else
    (* Drop tree-sitter "extras" (typically comments) from the AST so
       presence/absence of comments doesn't fragment clusters. The
       filtered child's source bytes are still preserved in the
       template's [Lit] segments, so rendering reproduces the original
       surface text. *)
    let keep (c : Tree.src Tree.t) = not c.is_extra in
    PNode
      {
        node_type = n.node_type;
        is_named = n.is_named;
        children =
          List.filter_map
            (fun (c : Tree.src Tree.child) ->
              if keep c.node then
                Some { field_name = c.field_name; child = of_src source c.node }
              else None)
            n.children;
        template = build_template ~source ~node:n ~keep ();
      }

(* ── Rendering ───────────────────────────────────────────────────── *)

(* Metavar name for hole [h]. Sigil-free: the universal-tokenizer matcher
   treats a leaf as a metavar iff its text equals a declared name (no [$]
   sigil). A [$] prefix only tokenizes as part of an identifier in
   TypeScript/TSX; in Kotlin [$] is string-template syntax and in PHP it is
   the variable delimiter, so a [$]-prefixed name fails to lex as one leaf
   there. The leading [_] keeps the generated name from colliding with an
   ordinary source identifier while staying a valid identifier in every
   supported grammar. Any literal [$] in a rendered pattern (e.g. PHP's
   [$_H0]) comes from the source variable's own delimiter, preserved as a
   concrete leaf, not from this name. *)
let hole_name h = Printf.sprintf "_H%d" h

let rec render_pat_node = function
  | Hole h -> hole_name h
  | Ellipsis -> "..."
  | Leaf { value; _ } -> value
  | PNode { children = []; node_type; _ } -> node_type
  | PNode { children; template; _ } ->
      let arr = Array.of_list children in
      let buf = Buffer.create 32 in
      List.iter
        (function
          | Lit s -> Buffer.add_string buf s
          | Slot i -> Buffer.add_string buf (render_pat_node arr.(i).child))
        template;
      Buffer.contents buf

let rec collect_holes acc = function
  | Hole h -> if List.mem h acc then acc else h :: acc
  | Ellipsis -> acc
  | Leaf _ -> acc
  | PNode { children; _ } ->
      List.fold_left (fun a c -> collect_holes a c.child) acc children

let edit_hole_list ep =
  let hs = collect_holes [] ep.before in
  let hs = collect_holes hs ep.after in
  List.sort compare hs

let rec contains_ellipsis = function
  | Ellipsis -> true
  | Hole _ | Leaf _ -> false
  | PNode { children; _ } ->
      List.exists (fun c -> contains_ellipsis c.child) children

(** Strip the longest common leading whitespace (over non-blank lines) from a
    line block. The matcher splices a [+] line's text verbatim at the deleted
    span's column, and the deletion span is token-tight — so structural
    indentation baked into rendered [-]/[+] lines (site bytes carried by the
    pattern's template [Lit]s) is applied ON TOP of the source's own
    indentation, doubling it (the surgical-indentation wart; the rule format
    expects edit lines to omit the indentation the container supplies, see
    docs/surgical-transforms.md). Dedent [-] and [+] runs jointly so their
    relative alignment survives; match-side leading whitespace is insignificant
    to the tokenizer, so only the splice behaviour changes. *)
let dedent_block (lines : string list) : string list =
  let leading_ws l =
    let n = String.length l in
    let i = ref 0 in
    while !i < n && (l.[!i] = ' ' || l.[!i] = '\t') do
      incr i
    done;
    if !i = n then None (* blank line: no vote, stripped by min below *)
    else Some !i
  in
  let common =
    List.fold_left
      (fun acc l ->
        match leading_ws l with
        | None -> acc
        | Some w -> (
            match acc with None -> Some w | Some a -> Some (min a w)))
      None lines
  in
  match common with
  | None | Some 0 -> lines
  | Some c ->
      List.map
        (fun l ->
          if String.length l >= c then String.sub l c (String.length l - c)
          else l)
        lines

(** Render an edit_pat as a .pat-style spatch block body, every line marked
    [-]/[+]. Internal: {!render_pattern_body} below dispatches away from this
    form when the after side carries an [Ellipsis], which is only legal on a
    context line. *)
let render_pattern_body_plain (ep : edit_pat) : string =
  let holes = edit_hole_list ep in
  let buf = Buffer.create 128 in
  Buffer.add_string buf "@@\n";
  Buffer.add_string buf "match: strict\n";
  List.iter
    (fun h ->
      Buffer.add_string buf
        (Printf.sprintf "metavar %s: single\n" (hole_name h)))
    holes;
  Buffer.add_string buf "@@\n";
  let b_lines = String.split_on_char '\n' (render_pat_node ep.before) in
  let a_lines = String.split_on_char '\n' (render_pat_node ep.after) in
  let nb = List.length b_lines in
  let dedented = dedent_block (b_lines @ a_lines) in
  List.iteri
    (fun i line ->
      Buffer.add_string buf
        (Printf.sprintf "%s %s\n" (if i < nb then "-" else "+") line))
    dedented;
  Buffer.contents buf

(** Field-mode render (Piece B): render a declaration-anchored [edit_pat] whose
    change is confined to one child (e.g. a function body) as a [match: field]
    rule. The unchanged signature children render as a context line, the changed
    child as [-]/[+], and children selected by [omit] (presence-varying or
    edge-positioned optionals — return type, modifiers, annotations) are dropped
    so field mode ignores them. Falls back to {!render_pattern_body_plain} when
    the edit is not a single-child change of a [PNode] pair (so callers can use
    it unconditionally). [omit] receives a child's [field_name]. *)
let render_pattern_body_field ?(omit = fun (_ : string option) -> false)
    (ep : edit_pat) : string =
  match (ep.before, ep.after) with
  | PNode b, PNode a
    when b.node_type = a.node_type
         && List.length b.children = List.length a.children -> (
      let bch = Array.of_list b.children in
      let ach = Array.of_list a.children in
      let n = Array.length bch in
      let changed i =
        render_pat_node bch.(i).child <> render_pat_node ach.(i).child
      in
      let changed_idxs = List.filter changed (List.init n (fun i -> i)) in
      let omit_idx i =
        (not (List.mem i changed_idxs)) && omit bch.(i).field_name
      in
      match changed_idxs with
      | [ ci ] ->
          (* Drop omitted slots and one adjacent separator [Lit] each
             (preceding if present — the [": "] of a return type — else the
             following, for a leading modifier list). *)
          let pruned =
            let rec go acc = function
              | [] -> List.rev acc
              | Slot j :: rest when omit_idx j -> (
                  match acc with
                  | Lit _ :: acc' -> go acc' rest
                  | _ -> (
                      match rest with Lit _ :: r -> go acc r | r -> go acc r))
              | p :: rest -> go (p :: acc) rest
            in
            go [] b.template
          in
          let render_parts parts =
            let buf = Buffer.create 64 in
            List.iter
              (function
                | Lit s -> Buffer.add_string buf s
                | Slot j ->
                    Buffer.add_string buf (render_pat_node bch.(j).child))
              parts;
            Buffer.contents buf
          in
          let rec split acc = function
            | Slot j :: rest when j = ci -> (List.rev acc, rest)
            | p :: rest -> split (p :: acc) rest
            | [] -> (List.rev acc, [])
          in
          let pre_parts, suf_parts = split [] pruned in
          let rstrip s =
            let j = ref (String.length s) in
            while !j > 0 && (s.[!j - 1] = ' ' || s.[!j - 1] = '\t') do
              decr j
            done;
            String.sub s 0 !j
          in
          let prefix = rstrip (render_parts pre_parts) in
          let suffix = render_parts suf_parts in
          let minus = render_pat_node bch.(ci).child in
          let plus = render_pat_node ach.(ci).child in
          let holes = edit_hole_list ep in
          let buf = Buffer.create 128 in
          Buffer.add_string buf "@@\nmatch: field\n";
          List.iter
            (fun h ->
              Buffer.add_string buf
                (Printf.sprintf "metavar %s: single\n" (hole_name h)))
            holes;
          Buffer.add_string buf "@@\n";
          let emit marker text =
            List.iter
              (fun l ->
                Buffer.add_string buf (Printf.sprintf "%s%s\n" marker l))
              (String.split_on_char '\n' text)
          in
          if prefix <> "" then emit "  " prefix;
          emit "- " minus;
          emit "+ " plus;
          if String.trim suffix <> "" then emit "  " suffix;
          Buffer.contents buf
      | _ -> render_pattern_body_plain ep)
  | _ -> render_pattern_body_plain ep

(** Surgical render (§3.2 anchored realisations): lines common to both sides
    become context lines, so the transform's edit spans only the changed lines.
    With the whole-construct [-]/[+] render, the rule's landing zone covers the
    entire matched construct — including holed arguments whose interior carries
    *other* changes at the site, which the content gate then rejects ("remaining
    change overlapping the landing zone"). Context lines shrink the zone to the
    delta's own lines. Alignment is longest-common-prefix/suffix over rendered
    lines plus a shared interior ellipsis. Falls back to the full
    [-]/[+] render when nothing aligns. *)
let render_pattern_body_surgical (ep : edit_pat) : string =
  let b_lines = String.split_on_char '\n' (render_pat_node ep.before) in
  let a_lines = String.split_on_char '\n' (render_pat_node ep.after) in
  let rec common_prefix acc = function
    | b :: bs, a :: as_ when b = a -> common_prefix (b :: acc) (bs, as_)
    | rest -> (List.rev acc, rest)
  in
  let prefix, (b_rest, a_rest) = common_prefix [] (b_lines, a_lines) in
  let suffix, (b_mid_rev, a_mid_rev) =
    common_prefix [] (List.rev b_rest, List.rev a_rest)
  in
  let suffix = List.rev suffix in
  let b_mid = List.rev b_mid_rev and a_mid = List.rev a_mid_rev in
  (* [multiline_ellipsis_lists] puts the ellipsis on its own line,
     but a following edit can still share the closing delimiter's line.
     Align one unambiguous interior list, keeping its close in context. *)
  let split_list lines =
    let rec loop acc = function
      | "..." :: close :: rest
        when close <> "" && String.contains ")]}>" close.[0]
             && not (List.mem "..." rest) ->
          let tail = String.sub close 1 (String.length close - 1) in
          Some (List.rev acc, close.[0], if tail = "" then rest else tail :: rest)
      | "..." :: _ | [] -> None
      | line :: rest -> loop (line :: acc) rest
    in
    loop [] lines
  in
  let holes = edit_hole_list ep in
  let buf = Buffer.create 128 in
  Buffer.add_string buf "@@\nmatch: strict\n";
  List.iter
    (fun h ->
      Buffer.add_string buf
        (Printf.sprintf "metavar %s: single\n" (hole_name h)))
    holes;
  Buffer.add_string buf "@@\n";
  List.iter
    (fun l -> Buffer.add_string buf (Printf.sprintf "  %s\n" l))
    prefix;
  let emit_edit before after =
    let nb = List.length before in
    List.iteri
      (fun i l ->
        Buffer.add_string buf
          (Printf.sprintf "%s %s\n" (if i < nb then "-" else "+") l))
      (dedent_block (before @ after))
  in
  (match (split_list b_mid, split_list a_mid) with
  | Some (b, c, bs), Some (a, d, rest)
    when c = d && contains_ellipsis ep.before && contains_ellipsis ep.after ->
      emit_edit b a;
      Printf.bprintf buf "  ...\n  %c\n" c;
      emit_edit bs rest
  | _ -> emit_edit b_mid a_mid);
  List.iter
    (fun l -> Buffer.add_string buf (Printf.sprintf "  %s\n" l))
    suffix;
  Buffer.contents buf

(** Put a collapsed bracket group ({!ellipsis_list_of}'s [{...}] shape) one part
    per line — [{], [...], [}] — so the surgical render's line alignment can
    land the shared ellipsis in the common prefix/suffix as context lines.
    Narrow by design: only the exact single-[Ellipsis] bracket template is
    rewritten; anything else passes through untouched. *)
let rec multiline_ellipsis_lists = function
  | PNode
      ({
         children = [ { child = Ellipsis; _ } ];
         template = [ Lit o; Slot 0; Lit c ];
         _;
       } as n) ->
      PNode { n with template = [ Lit (o ^ "\n"); Slot 0; Lit ("\n" ^ c) ] }
  | PNode n ->
      PNode
        {
          n with
          children =
            List.map
              (fun c -> { c with child = multiline_ellipsis_lists c.child })
              n.children;
        }
  | (Hole _ | Leaf _ | Ellipsis) as p -> p

(** Render an edit_pat as a .pat-style spatch block body, through the surgical
    line-aligned form: lines shared by both sides render as context, only the
    true delta carries [-]/[+] markers (falling back to the plain
    whole-construct render when nothing aligns). Two reasons. An [Ellipsis] on
    the after side is only expressible on a context line (the matcher rejects
    ['...'] on a ['+'] line — a match-side binder has nothing to bind in a
    replacement), so those edits additionally get their collapsed bracket groups
    broken one part per line first, letting the shared [{], [...], [}] lines
    align into context. And for everything else the aligned form is simply the
    more precise statement of the rule — a keyword rewrite of a multi-line
    construct reads as its one changed line, not as delete-all, reinsert-all. *)
let render_pattern_body (ep : edit_pat) : string =
  let ep =
    if contains_ellipsis ep.after then
      {
        before = multiline_ellipsis_lists ep.before;
        after = multiline_ellipsis_lists ep.after;
      }
    else ep
  in
  render_pattern_body_surgical ep

(** Render a removal-only pattern as a .pat-style block body containing only [-]
    lines. Used for unpaired Before_side one-sided clusters that survive M1.6
    fusion as bare removals. *)
let render_removal_only_body (p : pat_node) : string =
  let holes = collect_holes [] p |> List.sort compare in
  let buf = Buffer.create 128 in
  Buffer.add_string buf "@@\n";
  Buffer.add_string buf "match: strict\n";
  List.iter
    (fun h ->
      Buffer.add_string buf
        (Printf.sprintf "metavar %s: single\n" (hole_name h)))
    holes;
  Buffer.add_string buf "@@\n";
  let text = render_pat_node p in
  List.iter
    (fun line -> Buffer.add_string buf (Printf.sprintf "- %s\n" line))
    (String.split_on_char '\n' text);
  Buffer.contents buf

(* ── Metrics ─────────────────────────────────────────────────────── *)

let rec count_holes = function
  | Hole _ -> 1
  | Ellipsis -> 0
  | Leaf _ -> 0
  | PNode { children; _ } ->
      List.fold_left (fun a c -> a + count_holes c.child) 0 children

let rec pat_size = function
  | Hole _ -> 1
  | Ellipsis -> 1
  | Leaf _ -> 1
  | PNode { children; _ } ->
      1 + List.fold_left (fun a c -> a + pat_size c.child) 0 children

let edit_holes ep = count_holes ep.before + count_holes ep.after
let edit_size ep = pat_size ep.before + pat_size ep.after

(** A match side whose outermost form is a bare BRACE list: a [{] opener
    directly followed by an [...] run — no head names the construct. Braces are
    the delimiter whose bare form is ambiguous across constructs:
    [{ ... - Legacy ... }] matches object literals, blocks, and destructuring as
    readily as the import clause it came from, while its head-anchored sibling
    realisation ([import { ... } from './x']) states the same change over a
    named construct. Selection's generality tie-break prefers the headed form at
    equal coverage. Deliberately scoped to braces: a bare paren list
    ([( ... - x: T ... )]) is often the FAITHFUL generalization (one rule
    covering constructor and method params), and angle levels never render bare
    at all (head-keeping in ellipsize_level). A head-kept level ([<Button ...],
    [<_H0 ...]) is not bare — its second part is the head, not the ellipsis. *)
let bare_bracket_root ep =
  (* Single-child wrappers ([import_clause] around [named_imports]) render
     nothing of their own — look through them to the list node. *)
  let rec unwrap = function
    | PNode { children = [ { child; _ } ]; _ } -> unwrap child
    | p -> p
  in
  match unwrap ep.before with
  | PNode
      {
        children =
          {
            child =
              PNode { children = []; node_type = "{"; is_named = false; _ };
            _;
          }
          :: { child = Ellipsis; _ }
          :: _;
        _;
      } ->
      true
  | _ -> false

(** A pattern is "concrete" iff it contains at least one named [Leaf] or a
    keyword-shaped unnamed token (one whose text contains an alphabetic
    character — [array], [function], [class] etc.). Empty [PNode]s whose
    node_type is pure punctuation ([,], [(], [;]) don't count: the pattern is
    structural scaffolding without a keyword anchor and matches arbitrary
    content of the right shape. The keyword carve-out is what lets a PHP rule
    like [array($H0) -> [$H0]] survive coherence: the [array] keyword is the
    distinguishing concrete signal even though every named-leaf descendant
    becomes a hole. *)
let has_keyword_text s =
  let n = String.length s in
  let rec loop i =
    if i >= n then false
    else
      let c = s.[i] in
      if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') then true
      else loop (i + 1)
  in
  loop 0

let rec has_concrete = function
  | Hole _ -> false
  | Ellipsis -> false
  | Leaf _ -> true
  | PNode { children = []; node_type; _ } -> has_keyword_text node_type
  | PNode { children; _ } ->
      List.exists (fun c -> has_concrete c.child) children

(** [has_adjacent_holes p] is true iff rendering [p] would place two holes
    side-by-side with no token between them — concrete or punctuation. Such a
    fragment ([_H0_H1]) is unmatchable: the tokenizer-based matcher can't bind
    two adjacent metavars with no anchor. Computed over the render [template] so
    it mirrors {!render_pat_node} exactly: a [Lit] is a literal token (a
    separator, including punctuation like [(] / [,]), a [Slot] renders a child.
    A [(_H0)] or [_H0(_H1, _H2)] is fine — the parens/comma sit between holes —
    but a hole directly followed by a hole-only subtree is not. *)
let has_adjacent_holes p =
  let rec toks acc node =
    match node with
    | Hole _ -> true :: acc
    | Ellipsis -> true :: acc
    | Leaf _ -> false :: acc
    | PNode { children = []; _ } -> false :: acc
    | PNode { children; template; _ } ->
        let arr = Array.of_list children in
        List.fold_left
          (fun a -> function
            | Lit _ -> false :: a | Slot i -> toks a arr.(i).child)
          acc template
  in
  let rec adjacent = function
    | true :: (true :: _ as rest) -> true || adjacent rest
    | _ :: rest -> adjacent rest
    | [] -> false
  in
  adjacent (List.rev (toks [] p))

(* ── Sequence (ellipsis) generalisation — Piece C ──────────────────── *)

(* The first / last character a node renders to, computed by walking only the
   left / right spine (no full render). Used to detect a bracket-delimited node
   whether its delimiters are silent template [Lit]s (TS/Kotlin strings) or
   unnamed child tokens (Kotlin's [(]/[)] are children, not Lits) — so detection
   is by surface bracket shape, language-generally, not by node type. *)
let rec first_rendered_char node =
  match node with
  | Hole _ -> Some '_'
  | Ellipsis -> Some '.'
  | Leaf { value; _ } -> if value = "" then None else Some value.[0]
  | PNode { children = []; node_type; _ } ->
      if node_type = "" then None else Some node_type.[0]
  | PNode { children; template; _ } ->
      let arr = Array.of_list children in
      let rec go = function
        | Lit s :: rest ->
            let s' = String.trim s in
            if s' <> "" then Some s'.[0] else go rest
        | Slot i :: rest -> (
            match first_rendered_char arr.(i).child with
            | Some _ as r -> r
            | None -> go rest)
        | [] -> None
      in
      go template

let rec last_rendered_char node =
  match node with
  | Hole _ -> Some '_'
  | Ellipsis -> Some '.'
  | Leaf { value; _ } ->
      if value = "" then None else Some value.[String.length value - 1]
  | PNode { children = []; node_type; _ } ->
      if node_type = "" then None
      else Some node_type.[String.length node_type - 1]
  | PNode { children; template; _ } ->
      let arr = Array.of_list children in
      let rec go = function
        | Lit s :: rest ->
            let s' = String.trim s in
            if s' <> "" then Some s'.[String.length s' - 1] else go rest
        | Slot i :: rest -> (
            match last_rendered_char arr.(i).child with
            | Some _ as r -> r
            | None -> go rest)
        | [] -> None
      in
      go (List.rev template)

(** A node's surrounding bracket pair if it renders as a delimited list —
    [(...)], [[...]], [{...}], [<...>]. Returns the opening/closing chars.
    Identifies parameter / argument / type-argument lists and collection
    literals by bracket shape, not node type (language-general). *)
let seq_brackets p =
  match (first_rendered_char p, last_rendered_char p) with
  | Some o, Some c when String.contains "([{<" o && String.contains ")]}>" c ->
      Some (o, c)
  | _ -> None

let node_has_ellipsis = function
  | PNode { children; _ } ->
      List.exists
        (function { child = Ellipsis; _ } -> true | _ -> false)
        children
  | _ -> false

(** Replace a delimited node's interior with a single [Ellipsis], keeping its
    bracket pair — [(a, b)] / [<S, E>] become [(...)] / [<...>]. *)
let ellipsis_list_of node_type is_named (o, c) =
  PNode
    {
      node_type;
      is_named;
      children = [ { field_name = None; child = Ellipsis } ];
      template = [ Lit (String.make 1 o); Slot 0; Lit (String.make 1 c) ];
    }

(* ── Field-aware alignment — Piece B increment 2 ───────────────────── *)

let node_type_of = function
  | Hole _ -> "_hole"
  | Ellipsis -> "_ellipsis"
  | Leaf { node_type; _ } | PNode { node_type; _ } -> node_type

(** Longest common subsequence of two child lists, matching on field name when
    both sides have one (rare — most grammars, e.g. tree-sitter-kotlin, assign
    almost none) else on node type. Returns the matched [(i, j)] index pairs in
    order; unmatched children (a return type present on one side only) fall out
    and are dropped by the caller. *)
let lcs_align (a : pat_child array) (b : pat_child array) : (int * int) list =
  let na = Array.length a and nb = Array.length b in
  let matches c1 c2 =
    match (c1.field_name, c2.field_name) with
    | Some f1, Some f2 -> f1 = f2
    | _ -> node_type_of c1.child = node_type_of c2.child
  in
  let dp = Array.make_matrix (na + 1) (nb + 1) 0 in
  for i = na - 1 downto 0 do
    for j = nb - 1 downto 0 do
      dp.(i).(j) <-
        (if matches a.(i) b.(j) then 1 + dp.(i + 1).(j + 1)
         else max dp.(i + 1).(j) dp.(i).(j + 1))
    done
  done;
  let rec bt i j acc =
    if i >= na || j >= nb then List.rev acc
    else if matches a.(i) b.(j) then bt (i + 1) (j + 1) ((i, j) :: acc)
    else if dp.(i + 1).(j) >= dp.(i).(j + 1) then bt (i + 1) j acc
    else bt i (j + 1) acc
  in
  bt 0 0 []

(** Rebuild a template after dropping some slots: [newidx_of j] gives the kept
    child's new index, or [None] if dropped. A dropped slot takes one adjacent
    separator [Lit] with it (preceding if present — the [": "] of a return type
    — else following, for a leading modifier list). *)
let remap_template template newidx_of =
  let rec go acc = function
    | [] -> List.rev acc
    | Slot j :: rest -> (
        match newidx_of j with
        | Some nj -> go (Slot nj :: acc) rest
        | None -> (
            match acc with
            | Lit _ :: acc' -> go acc' rest
            | _ -> ( match rest with Lit _ :: r -> go acc r | r -> go acc r)))
    | (Lit _ as l) :: rest -> go (l :: acc) rest
  in
  go [] template

(* ── Anti-unification ────────────────────────────────────────────── *)

(** Build a recursive anti-unifier parameterised on a [hole_for] function. When
    [hole_for] is shared across multiple invocations (as in [anti_unify_edits]
    across the before and after sides), identical concrete-pair differences
    reuse the same hole index. *)
let mk_anti_unify ?(allow_ellipsis = true) hole_for =
  let rec go p1 p2 =
    match (p1, p2) with
    | Hole h1, Hole h2 when h1 = h2 -> Hole h1
    | Ellipsis, Ellipsis -> Ellipsis
    | Leaf l1, Leaf l2 when l1.node_type = l2.node_type && l1.value = l2.value
      ->
        Leaf l1
    | PNode n1, PNode n2
      when n1.node_type = n2.node_type && n1.is_named = n2.is_named -> (
        let same_count = List.length n1.children = List.length n2.children in
        match seq_brackets p1 with
        | Some delims
          when allow_ellipsis
               && ((not same_count) || node_has_ellipsis p1
                 || node_has_ellipsis p2) ->
            (* Piece C: a delimited list whose arity differs across the two
               sides (or that one side already generalised) becomes [(...)] —
               the interior is a sequence wildcard, the brackets are kept as the
               anchor. This is what lets functions/calls of different arity merge
               into one cluster instead of fragmenting per-arity. *)
            ellipsis_list_of n1.node_type n1.is_named delims
        | _ when same_count ->
            let children =
              List.map2
                (fun c1 c2 ->
                  if c1.field_name = c2.field_name then
                    { field_name = c1.field_name; child = go c1.child c2.child }
                  else
                    {
                      field_name = None;
                      child = Hole (hole_for c1.child c2.child);
                    })
                n1.children n2.children
            in
            (* Collapse-to-single-hole: if anti-unifying a node's children leaves it
           rendering as adjacent holes ([_H0_H1]) — two holes with no token
           between them — the fragment is unmatchable and the safety gate rejects
           it (safe=0), forcing the dendrogram cut down to shape-homogeneous
           sub-clusters. Collapse the whole node to one hole: it stays anchored
           by its surrounding context and reproduces the subtree verbatim (the
           shared [hole_for] memo gives the before- and after-side occurrences
           the same index, so it round-trips).

           [has_adjacent_holes] (a render-order check), not "every child is a
           [Hole]": Kotlin buries call args under a [call_suffix] wrapper, so
           divergent args give [call_expression[Hole; call_suffix[Hole]]] —
           rendered [_H0_H1] though the second child is a PNode, not a bare hole.
           And not "no concrete leaf", which would wrongly collapse a
           parens-anchored [(_H0)] (punctuation is non-concrete but a real
           anchoring token). A single hole or a hole flanked by tokens is left
           alone, so single-child wrappers never collapse — preserving the
           before/after hole alignment that a re-keyed wrapper hole would break. *)
            let node = PNode { n1 with children } in
            (* Collapse to a single hole when the recursed node has no surviving
               anchor: adjacent holes ([_H0_H1], unmatchable) or — with Piece C —
               a node that contains an ellipsis yet has no concrete token
               ([_H0(...)], "any call"). The ellipsis is kept only when a concrete
               sibling anchors it ([unwrap(...)], [fun f(...)]); without one the
               whole subtree folds, restoring the pre-ellipsis behaviour where a
               varying nested call became a clean single hole. Restricted to
               ellipsis-bearing nodes so non-ellipsis anti-unification is
               byte-identical to before. *)
            let multi_child =
              match children with _ :: _ :: _ -> true | _ -> false
            in
            if
              has_adjacent_holes node
              || allow_ellipsis && multi_child && contains_ellipsis node
                 && not (has_concrete node)
            then Hole (hole_for p1 p2)
            else node
        | _ ->
            (* Differing child count, not a bracketed list. If one side's
               children FULLY embed in the other by node type (the pure
               "optional child present on one side" case — return type,
               modifiers, annotations), align and drop the extras instead of
               collapsing to a bare hole. A genuine structural divergence (both
               sides carry unique children) still collapses. *)
            let a = Array.of_list n1.children in
            let b = Array.of_list n2.children in
            let pairs = lcs_align a b in
            if
              (* Not a bracketed list — those are ellipsis-or-collapse territory
                 (dropping an argument would diverge from the other side). *)
              seq_brackets p1 = None
              && pairs <> []
              && List.length pairs = min (Array.length a) (Array.length b)
            then
              field_align ~node_type:n1.node_type ~is_named:n1.is_named
                ~template:n1.template a b pairs
            else Hole (hole_for p1 p2))
    | _ -> Hole (hole_for p1 p2)
  and field_align ~node_type ~is_named ~template a b pairs =
    (* Align children by the LCS, recurse the matched ones, drop the unmatched
       (one-sided optional) children, and rebuild the template — so declarations
       of different signature shape merge into one cluster. *)
    let merged_children =
      List.map
        (fun (i, j) ->
          let c1 = a.(i) and c2 = b.(j) in
          if c1.field_name = c2.field_name then
            { field_name = c1.field_name; child = go c1.child c2.child }
          else { field_name = None; child = Hole (hole_for c1.child c2.child) })
        pairs
    in
    let kept = List.map fst pairs in
    let newidx_of j =
      let rec find k = function
        | [] -> None
        | x :: _ when x = j -> Some k
        | _ :: rest -> find (k + 1) rest
      in
      find 0 kept
    in
    PNode
      {
        node_type;
        is_named;
        children = merged_children;
        template = remap_template template newidx_of;
      }
  in
  go

let make_hole_for () =
  let next = ref 0 in
  let memo : (pat_node * pat_node, int) Hashtbl.t = Hashtbl.create 32 in
  fun p1 p2 ->
    match Hashtbl.find_opt memo (p1, p2) with
    | Some h -> h
    | None ->
        let h = !next in
        incr next;
        Hashtbl.add memo (p1, p2) h;
        h

let anti_unify_edits (e1 : edit_pat) (e2 : edit_pat) : edit_pat =
  (* Ellipsis ([...]) is sound only on the match ([-]) side, where it is a
     constraint. On the replace ([+]) side an [...] with no match-side source is
     an orphan the engine cannot bind (an added, arity-varying list — e.g. a
     useCallback dependency array); the empty-skeleton + residual path handles
     that instead. Both calls share one [hole_for] so hole indices still align
     across the two sides. *)
  let hole_for = make_hole_for () in
  let before =
    mk_anti_unify ~allow_ellipsis:true hole_for e1.before e2.before
  in
  (* The replace side may ellipsize only when the match side did — a preserved
     list (e.g. function params, present on both sides) then gets matching
     [(...)] and binds; an added, arity-varying list (e.g. a useCallback
     dependency array, present only on the after side) does not ellipsize and
     falls to the hole → empty-skeleton + residual path instead of becoming an
     orphan [...]. *)
  let after =
    mk_anti_unify ~allow_ellipsis:(contains_ellipsis before) hole_for e1.after
      e2.after
  in
  { before; after }

(** Anti-unify two single [pat_node]s (used for one-sided candidate clustering
    in M1.6a). Uses its own hole counter — no cross-side sharing. *)
(** Like {!anti_unify_edits} with the ellipsis machinery disabled: existing
    [Ellipsis] positions are preserved (they still only match each other),
    but no bracketed list is ever collapsed to an interior wildcard. For
    folding over same-skeleton inputs — re-specializing a deep pool's
    hole-filled ipats — where Piece C's re-collapse would wipe the concrete
    edit framed by the skeleton's own ellipses ([{ ... - Legacy , ... }]
    folding to a bare [{ ... }]). *)
let anti_unify_edits_rigid (e1 : edit_pat) (e2 : edit_pat) : edit_pat =
  let hole_for = make_hole_for () in
  let before =
    mk_anti_unify ~allow_ellipsis:false hole_for e1.before e2.before
  in
  let after = mk_anti_unify ~allow_ellipsis:false hole_for e1.after e2.after in
  { before; after }

let anti_unify_pat (p1 : pat_node) (p2 : pat_node) : pat_node =
  let go = mk_anti_unify (make_hole_for ()) in
  go p1 p2

(* ── AU-intersection component extraction ────────────────────────────
   Recurrence-driven decomposition (the generalization of the delta-keyed
   idea, design §3.2): an anti-unified [edit_pat] is the aligned
   intersection of every instance beneath a dendrogram node. Inside it,
   a position where the before and after sides are *equal* (same leaf,
   or the same hole index — content the edit preserves, whether or not
   the instances vary on it) is context; a position where they *differ
   concretely* is a delta every instance shares. When the whole pattern
   fails coherence — per-file material holed it past the threshold —
   those shared deltas are still recoverable: walk the equal spine and
   emit each differing subtree pair, at every enclosing level down to
   the minimal component, as a standalone candidate. Levels rather than
   just minima because context is a trade the gate should arbitrate: the
   minimal component drops anchors (over-general, geodesic-checked), an
   enclosing level keeps them (specific, but carries more holes). *)

(** Renumber an [edit_pat]'s holes densely from 0 in first-appearance
    order (before side first), preserving before/after sharing. Extracted
    components inherit arbitrary indices from their source pattern; a
    canonical numbering lets structurally-equal components extracted from
    different dendrogram nodes pool by [(=)]. *)
let renumber_edit_holes (ep : edit_pat) : edit_pat =
  let tbl : (int, int) Hashtbl.t = Hashtbl.create 8 in
  let next = ref 0 in
  let rec go = function
    | Hole h ->
        let h' =
          match Hashtbl.find_opt tbl h with
          | Some v -> v
          | None ->
              let v = !next in
              incr next;
              Hashtbl.add tbl h v;
              v
        in
        Hole h'
    | Ellipsis -> Ellipsis
    | Leaf _ as l -> l
    | PNode n ->
        PNode
          {
            n with
            children =
              List.map (fun c -> { c with child = go c.child }) n.children;
          }
  in
  let before = go ep.before in
  let after = go ep.after in
  { before; after }

(** Extract standalone sub-edit candidates from an anti-unified pattern.

    First, {e hole identification}: a position where the before side has
    [Hole i] and the after side [Hole j] is per-instance content that the
    edit {e rewrites} (a preserved position gets the same index on both
    sides from the shared [hole_for] memo). A component cannot express
    that rewrite — the values differ per instance — but it can {e pass it
    through}: identifying [j := i] turns the position into an ordinary
    bound hole, the rule reproduces the before content, and the
    per-instance rewrite falls to a later tier or the residual, which the
    safety gate certifies site by site. This is the delta-keyed move
    (scope-holing a pair's {e preserved} children) generalized to
    {e edited} children. Identified pairs are found positionally through
    structurally parallel nodes, and by {!lcs_align} inside a
    same-node-type pair whose arities diverge (a dotted import path
    losing a segment — the differ-opaque flat-node case). An after-hole
    that also occurs on the before side somewhere else is already a
    binding source and is never identified over.

    Then the descent: walk the common spine of the (identified) pattern —
    recursing only through structurally parallel nodes — and emit every
    differing subtree pair along the way as a standalone candidate. The
    root pair is emitted only when identification changed it (the caller
    already has the raw pattern; the identified whole is new — it is
    exactly the anchored, scope-holed form delta-keyed would have built
    had the varying positions been preserved). Each emission must stand
    alone: [has_concrete] on the before side (a component with no
    concrete match-side content relates nothing), and hole closure —
    every after-side hole bound on the component's own before side;
    content flowing across a split means the split is unsound there, so
    that level is emitted whole or not at all.

    Results are hole-renumbered ({!renumber_edit_holes}) and
    deduplicated. Purely structural — coherence thresholds and support
    are the caller's concern. *)
(** Structural parallelism: same node type, arity, and field names —
    children pair positionally, so a before/after descent can separate
    their differences. *)
let pat_parallel (nb : pat_node) (na : pat_node) =
  match (nb, na) with
  | PNode nb, PNode na ->
      nb.node_type = na.node_type
      && nb.is_named = na.is_named
      && List.length nb.children = List.length na.children
      && List.for_all2
           (fun (cb : pat_child) (ca : pat_child) ->
             cb.field_name = ca.field_name)
           nb.children na.children
  | _ -> false

(** The minimal deltas of an edit pattern: the differing before/after
    subtree pairs that no parallel descent separates further —
    hole-renumbered so the same delta extracted from different contexts
    compares equal. The identity of what a pattern {e changes}, with its
    context stripped. *)
let minimal_deltas (ep : edit_pat) : edit_pat list =
  let out = ref [] in
  let rec go (b : pat_node) (a : pat_node) : bool =
    (* returns: does the subtree pair contain any delta? *)
    if b = a then false
    else begin
      let below =
        if pat_parallel b a then
          match (b, a) with
          | PNode nb, PNode na ->
              List.fold_left2
                (fun acc (cb : pat_child) (ca : pat_child) ->
                  let d = go cb.child ca.child in
                  acc || d)
                false nb.children na.children
          | _ -> false
        else false
      in
      if not below then
        out := renumber_edit_holes { before = b; after = a } :: !out;
      true
    end
  in
  ignore (go ep.before ep.after);
  List.sort_uniq compare !out

let extract_components (ep : edit_pat) : edit_pat list =
  let parallel = pat_parallel in
  (* ── identification pass ── *)
  let before_holes = collect_holes [] ep.before in
  let ident : (int, int) Hashtbl.t = Hashtbl.create 8 in
  let rec identify (b : pat_node) (a : pat_node) =
    if b <> a then
      match (b, a) with
      | Hole i, Hole j ->
          if i <> j && (not (List.mem j before_holes))
             && not (Hashtbl.mem ident j)
          then Hashtbl.add ident j i
      | PNode nb, PNode na when parallel b a ->
          List.iter2
            (fun (cb : pat_child) (ca : pat_child) ->
              identify cb.child ca.child)
            nb.children na.children
      | PNode nb, PNode na
        when nb.node_type = na.node_type && nb.is_named = na.is_named ->
          (* Arity-divergent same-type pair: align what aligns (holes
             match holes, leaves match leaves of the same type) and
             identify through the matches; the unmatched leftovers are
             the delta and stay concrete. *)
          let arr_b = Array.of_list nb.children in
          let arr_a = Array.of_list na.children in
          List.iter
            (fun (i, j) -> identify arr_b.(i).child arr_a.(j).child)
            (lcs_align arr_b arr_a)
      | _ -> ()
  in
  identify ep.before ep.after;
  let ep =
    if Hashtbl.length ident = 0 then ep
    else begin
      let rec subst = function
        | Hole j -> (
            match Hashtbl.find_opt ident j with
            | Some i -> Hole i
            | None -> Hole j)
        | (Ellipsis | Leaf _) as p -> p
        | PNode n ->
            PNode
              {
                n with
                children =
                  List.map (fun c -> { c with child = subst c.child }) n.children;
              }
      in
      { ep with after = subst ep.after }
    end
  in
  (* ── descent ──
     [walk] returns the number of {e minimal deltas} in the subtree pair —
     positions where the two sides differ and no parallel descent below
     them separates the difference further. A level is emitted only when
     it carries at most one: the minimal delta itself, or a context
     extension of a single delta (each level of that chain trades anchors
     against holes; the gate arbitrates). A level whose difference splits
     into two or more independent minimal deltas is a {e fusion of
     co-occurrences}, not a component — emitting it would let two
     unrelated axes that happened to change together at the mined
     instances outrank their own general rules on concrete-token
     specificity (the shape the [tsx_remap_overfire_bait] fixture
     guards). Composite multi-part rules are the dendrogram's to propose,
     with coherence applied; mining only recovers irreducible shared
     deltas and their context chains. *)
  let out = ref [] in
  let seen : (edit_pat, unit) Hashtbl.t = Hashtbl.create 16 in
  let emit b a =
    let holes_closed =
      let hb = collect_holes [] b in
      List.for_all (fun h -> List.mem h hb) (collect_holes [] a)
    in
    if has_concrete b && holes_closed then begin
      let c = renumber_edit_holes { before = b; after = a } in
      if not (Hashtbl.mem seen c) then begin
        Hashtbl.add seen c ();
        out := c :: !out
      end
    end
  in
  let rec walk ~is_root (b : pat_node) (a : pat_node) : int =
    if b = a then 0
    else begin
      let deltas_below =
        if parallel b a then
          match (b, a) with
          | PNode nb, PNode na ->
              (* Templates need not match: a template-only divergence (a
                 separator change) has no differing children and counts
                 as this node's own minimal delta; a template divergence
                 alongside child edits stays at this level while the
                 children are still mined independently. *)
              List.fold_left2
                (fun acc (cb : pat_child) (ca : pat_child) ->
                  acc + walk ~is_root:false cb.child ca.child)
                0 nb.children na.children
          | _ -> 0
        else 0
      in
      let n = max deltas_below 1 in
      if n <= 1 && not is_root then emit b a;
      n
    end
  in
  (* Identification produced a pattern the cut never saw — the whole is a
     candidate then too, not just its parts (subject to the same
     single-delta rule). *)
  ignore (walk ~is_root:(Hashtbl.length ident = 0) ep.before ep.after);
  List.rev !out

let rec max_hole_node = function
  | Hole h -> h
  | Ellipsis -> -1
  | Leaf _ -> -1
  | PNode { children; _ } ->
      List.fold_left (fun m c -> max m (max_hole_node c.child)) (-1) children

let max_hole ep = max (max_hole_node ep.before) (max_hole_node ep.after)

(* ── Anchor generalization over pooled realisations (§3.2) ──────────── *)

(** Structural shape of an [edit_pat] with named-leaf values erased. A leaf
    whose [value] differs from its [node_type] (an identifier, a string — a leaf
    that could generalize to a hole) contributes only its node type; keyword and
    punctuation leaves ([value = node_type]) stay verbatim. So realisations
    sharing a key differ only in named-leaf anchor text, and anti-unifying such
    a group holes nothing but those anchors — brackets, keywords, and the pooled
    delta (identical across the pool by delta-key construction) all stay
    concrete. *)
let anchor_shape_key (ep : edit_pat) : string =
  let buf = Buffer.create 128 in
  let rec go = function
    | Hole _ -> Buffer.add_string buf "H;"
    | Ellipsis -> Buffer.add_string buf "E;"
    | Leaf l ->
        if String.equal l.value l.node_type then (
          Buffer.add_string buf "T:";
          Buffer.add_string buf l.value;
          Buffer.add_char buf ';')
        else (
          Buffer.add_string buf "L:";
          Buffer.add_string buf l.node_type;
          Buffer.add_char buf ';')
    | PNode n ->
        Buffer.add_string buf "N:";
        Buffer.add_string buf n.node_type;
        Buffer.add_char buf '(';
        List.iter
          (fun c ->
            (match c.field_name with
            | Some f ->
                Buffer.add_string buf f;
                Buffer.add_char buf '='
            | None -> ());
            go c.child)
          n.children;
        Buffer.add_char buf ')'
  in
  go ep.before;
  Buffer.add_char buf '\x00';
  go ep.after;
  Buffer.contents buf

(** Anti-unify a pool's same-shape realisations into one more-general candidate.
    Admitted only when the merge introduces at most ONE hole beyond the
    realisations' own — the single generalized anchor (e.g. the JSX element
    head); a group diverging at several anchor positions stays per-site.
    Instances are the union: the merged rule is the pool's general realisation,
    and instance re-specialization collapses the hole back to the literal
    wherever the surviving sites do not vary. *)
let generalize_realisations (cs : cluster list) : cluster option =
  match cs with
  | [] | [ _ ] -> None
  | c0 :: rest -> (
      (* NOT [anti_unify_edits]: its arity-collapsing rule folds a level that
         already carries an Ellipsis into a bare [(...)], destroying the
         anchor and the delta. The shape key guarantees lockstep structure,
         so merge positionally: only a pair of differing named leaves may
         become a hole. New hole indices start past the realisations' own
         (they all share the same hole layout), and a (v1,v2) memo keeps the
         before- and after-side occurrences of one generalized anchor on the
         same index. *)
      let base =
        List.fold_left
          (fun m (c : cluster) ->
            max m
              (max
                 (max_hole_node c.pattern.before)
                 (max_hole_node c.pattern.after)))
          (-1) cs
      in
      let next = ref (base + 1) in
      let memo : (string * string, int) Hashtbl.t = Hashtbl.create 8 in
      let exception Shape_mismatch in
      let rec zip p1 p2 =
        match (p1, p2) with
        | Hole h, Hole _ -> Hole h
        | Hole h, Leaf _ | Leaf _, Hole h ->
            (* a fold-introduced hole absorbing a further site's anchor *)
            Hole h
        | Ellipsis, Ellipsis -> Ellipsis
        | Leaf l1, Leaf l2 when l1.node_type = l2.node_type -> (
            if String.equal l1.value l2.value then Leaf l1
            else
              match Hashtbl.find_opt memo (l1.value, l2.value) with
              | Some h -> Hole h
              | None ->
                  let h = !next in
                  incr next;
                  Hashtbl.add memo (l1.value, l2.value) h;
                  Hole h)
        | PNode n1, PNode n2
          when n1.node_type = n2.node_type
               && List.length n1.children = List.length n2.children ->
            let children =
              List.map2
                (fun c1 c2 ->
                  { field_name = c1.field_name; child = zip c1.child c2.child })
                n1.children n2.children
            in
            PNode { n1 with children }
        | _ -> raise Shape_mismatch
      in
      let merged =
        try
          Some
            (List.fold_left
               (fun (acc : edit_pat) (c : cluster) ->
                 {
                   before = zip acc.before c.pattern.before;
                   after = zip acc.after c.pattern.after;
                 })
               c0.pattern rest)
        with Shape_mismatch -> None
      in
      match merged with
      | None -> None
      | Some _ when Hashtbl.length memo > 1 ->
          (* budget: exactly one generalized anchor (one leaf-value pair; the
             same pair on both sides — or at paired positions like an
             opening/closing tag — shares its hole) *)
          None
      | Some merged ->
          let seen = Hashtbl.create 16 in
          let instances =
            List.concat_map (fun (c : cluster) -> c.instances) cs
            |> List.filter (fun (i : instance) ->
                let k = (i.file, i.site_start, i.site_end) in
                if Hashtbl.mem seen k then false
                else begin
                  Hashtbl.add seen k ();
                  true
                end)
          in
          Some { pattern = merged; instances })

let rec shift_holes_node offset = function
  | Hole h -> Hole (h + offset)
  | Ellipsis -> Ellipsis
  | Leaf l -> Leaf l
  | PNode n ->
      PNode
        {
          n with
          children =
            List.map
              (fun c -> { c with child = shift_holes_node offset c.child })
              n.children;
        }

let shift_holes offset ep =
  {
    before = shift_holes_node offset ep.before;
    after = shift_holes_node offset ep.after;
  }

(* ── Coherence predicates ────────────────────────────────────────── *)
(* Pattern-level predicates shared by the clustering ({!Cs_cluster}) and
   proposal ({!Cs_propose}) phases — a pattern's hole fraction and the
   coherence-gate tests of design §3.1. *)

let hole_frac ep =
  let s = edit_size ep in
  if s = 0 then 0.0 else float_of_int (edit_holes ep) /. float_of_int s

let rec collect_leaf_values acc = function
  | Hole _ -> acc
  | Ellipsis -> acc
  | Leaf { value; _ } -> value :: acc
  | PNode { children; _ } ->
      List.fold_left (fun a c -> collect_leaf_values a c.child) acc children

(** [same_shape_mod_holes p1 p2] holds iff [p1] and [p2] have identical
    structural shape — same node types at every position and the same number of
    children at every [PNode]. Leaf {e values} are not compared: a pure rename
    [foo -> bar] is same-shape, but a call with different argument counts
    ([foo(a, b)] vs [bar(a)]) is not.

    Used to distinguish symmetric patterns (pure renames, one-for-one
    substitutions) from asymmetric ones (structural reshapes like dropped
    arguments). Asymmetric patterns carry structural-edit information that
    leaf-level patterns alone can't express. *)
let rec same_shape_mod_holes p1 p2 =
  match (p1, p2) with
  | Hole _, Hole _ -> true
  | Ellipsis, Ellipsis -> true
  | Leaf l1, Leaf l2 -> l1.node_type = l2.node_type
  | PNode n1, PNode n2 ->
      n1.node_type = n2.node_type
      && n1.is_named = n2.is_named
      && List.length n1.children = List.length n2.children
      && List.for_all2
           (fun c1 c2 -> same_shape_mod_holes c1.child c2.child)
           n1.children n2.children
  | _ -> false

(** True if the edit pattern carries at least one concrete edit signal — either
    (a) the multiset of named-leaf values differs between [-] and [+] sides (a
    concrete rename), or (b) the shape differs modulo holes (a structural edit
    such as a dropped argument). A pattern whose only differences are in which
    hole-variable index appears where is substance-free: it's a generic
    "something in this context changed" matcher that fires at every Modified
    ancestor and drowns more specific rules. Rejected at coherence time. *)
let has_concrete_edit (ep : edit_pat) : bool =
  let b = List.sort compare (collect_leaf_values [] ep.before) in
  let a = List.sort compare (collect_leaf_values [] ep.after) in
  b <> a || not (same_shape_mod_holes ep.before ep.after)

(** No replace-side hole appears that lacks a binding source on the match side.
    A pattern with a [+]-side metavariable not present on the [-] side is
    rejected by the spatch engine at apply time ("Metavars in replacement not
    bound in match"), so emitting it would produce an unapplicable rule. This
    usually means the cluster's anti-unification dropped some context that
    carried the binding source — fall back to the coherent dendrogram parent
    instead. See design doc §4.3.

    The same applies to the sequence wildcard [...] (Piece C): an [...] on the
    [+] side with no [...] on the [-] side is an orphan the engine cannot bind
    (an added, arity-varying list — e.g. a useCallback dependency array — which
    the empty-skeleton + residual path handles instead). A [...] on both sides
    is a preserved list (e.g. [fun f(...)] in match and replace) and is fine. *)
let no_orphan_after_holes (ep : edit_pat) : bool =
  let before_holes = collect_holes [] ep.before in
  let after_holes = collect_holes [] ep.after in
  List.for_all (fun h -> List.mem h before_holes) after_holes
  && ((not (contains_ellipsis ep.after)) || contains_ellipsis ep.before)

(** No pass-through junk line. In a multi-child edit, a child that

    (a) renders as its own line — the root's [template] separates it from its
    siblings by newline [Lit]s (or the pattern boundary), so it is an
    independent statement-level sibling, not a grammatical constituent like a
    call's argument list; (b) appears structurally identical — same hole indices
    — on both sides, so its rewrite is the identity; (c) contains at least one
    hole, none of whose indices occur anywhere else in the pattern (an index
    shared with another child would make this child a binding source); and (d)
    carries no named leaf — only holes and keyword/punctuation tokens

    states nothing about the edit: it is anti-unification residue of unrelated
    adjacent nodes (the [import _H3] neighbours of a changed import, holed
    because each instance file had different neighbours) and constrains only
    adjacency. Umbrella candidates carrying such lines reach the support floor
    by aggregating unrelated stragglers across change families, out-rank the
    per-family rules on concrete-token specificity (so they apply first and
    consume those rules' matches), and re-create the tier-2 echo shape the
    specificity ordering exists to prevent. A passthrough line with a named leaf
    ([import android.content._H2]) is a selective guard and survives; so does
    one whose hole is a binding source, and any line that actually edits. *)
let no_junk_passthrough (ep : edit_pat) : bool =
  match (ep.before, ep.after) with
  | PNode b, PNode a ->
      (* Slot indices that render as their own line(s): a newline (or the
         boundary) on both sides in the template. *)
      let own_line =
        let nl s = String.contains s '\n' in
        let eligible = Hashtbl.create 8 in
        let rec go prev_nl = function
          | [] -> ()
          | Lit s :: rest -> go (prev_nl || nl s) rest
          | Slot j :: rest ->
              let next_nl =
                match rest with
                | [] -> true
                | Lit s :: _ -> nl s
                | Slot _ :: _ -> false
              in
              if prev_nl && next_nl then Hashtbl.replace eligible j ();
              go false rest
        in
        go true b.template;
        Hashtbl.mem eligible
      in
      let rec occs acc = function
        | Hole h -> h :: acc
        | Ellipsis | Leaf _ -> acc
        | PNode { children; _ } ->
            List.fold_left (fun acc c -> occs acc c.child) acc children
      in
      let count xs i = List.length (List.filter (Int.equal i) xs) in
      (* Lazily: only a candidate that has already matched every cheaper
         junk condition pays for the whole-pattern occurrence scan. *)
      let global = lazy (occs (occs [] ep.before) ep.after) in
      let rec has_named_leaf = function
        | Hole _ | Ellipsis -> false
        | Leaf _ -> true
        | PNode { children; _ } ->
            List.exists (fun c -> has_named_leaf c.child) children
      in
      let junk j (c : pat_child) =
        own_line j
        && (match c.child with PNode _ -> true | _ -> false)
        &&
        let local = occs [] c.child in
        local <> []
        && (not (has_named_leaf c.child))
        && List.exists (fun (c' : pat_child) -> c'.child = c.child) a.children
        && List.for_all
             (fun i -> count (Lazy.force global) i = 2 * count local i)
             (List.sort_uniq compare local)
      in
      not
        (List.exists
           (fun (j, c) -> junk j c)
           (List.mapi (fun j c -> (j, c)) b.children))
  | _ -> true

(* ── Declaration anchoring ─────────────────────────────────────────── *)

(** The immediate parent of the node spanning exactly [(s, e)] in [root], or
    [None] if no node has a kept (non-extra) child at that span. Descends into
    the kept child strictly containing the span. Lets a body-level change pair
    ([{ return _H } ⤳ = _H], a [function_body]) be re-anchored under its
    enclosing declaration ([function_declaration]). *)

(** Drop whole-line [//] comments from a node's template [Lit]s, recursively. A
    comment that fell between two children is absorbed into a [Lit] by
    {!build_template}; it then renders into the pattern body, where the matcher
    treats it as skippable trivia anyway — but it is incidental to one instance
    and pollutes the rule text. Stripping it leaves the rule matching the same
    sites (a comment-free body pattern still matches comment-bearing bodies; the
    comment is an [extra]). Line comments only; block comments are left intact.
*)
let strip_line_comments (ep : edit_pat) : edit_pat =
  let strip_lit s =
    String.split_on_char '\n' s
    |> List.filter (fun line ->
        let t = String.trim line in
        not (String.length t >= 2 && t.[0] = '/' && t.[1] = '/'))
    |> String.concat "\n"
  in
  let rec go = function
    | (Hole _ | Ellipsis | Leaf _) as p -> p
    | PNode n ->
        PNode
          {
            n with
            template =
              List.map
                (function Lit s -> Lit (strip_lit s) | Slot _ as sl -> sl)
                n.template;
            children =
              List.map (fun c -> { c with child = go c.child }) n.children;
          }
  in
  { before = go ep.before; after = go ep.after }

let find_enclosing_parent (root : Tree.src Tree.t) (s : int) (e : int) :
    Tree.src Tree.t option =
  let rec go (n : Tree.src Tree.t) =
    let kept =
      List.filter
        (fun (c : Tree.src Tree.child) -> not c.node.is_extra)
        n.children
    in
    if
      List.exists
        (fun (c : Tree.src Tree.child) ->
          c.node.start_byte = s && c.node.end_byte = e)
        kept
    then Some n
    else
      match
        List.find_opt
          (fun (c : Tree.src Tree.child) ->
            c.node.start_byte <= s && e <= c.node.end_byte
            && not (c.node.start_byte = s && c.node.end_byte = e))
          kept
      with
      | Some c -> go c.node
      | None -> None
  in
  go root

(** Re-anchor a body-level change [body_ep] (e.g. [{ return _H } ⤳ = _H], a
    [function_body] edit) under its enclosing declaration [parent], generalising
    the signature so the resulting rule fires only on declarations of that shape
    rather than on every single-return block anywhere in the file (the
    over-firing that forces a context-stripped body rule to fragment into
    signature-anchored pieces). The declaration's kept children are classified
    by surface shape — language-general, no node-type allowlist:

    - the body child ([(body_start, body_end)]) → [body_ep]'s two sides;
    - a named leaf (the name) → a fresh hole;
    - a bracket-delimited list (the parameters, [(...)]/[<...>]) → [Ellipsis];
    - an anonymous keyword/operator leaf → kept concrete;
    - any other child (modifiers, return type, annotations) → dropped — field
      mode tolerates the omission when the rule is applied.

    A dropped child takes one keyword-free adjacent separator [Lit] with it, but
    never a [Lit] carrying an alphabetic keyword: Kotlin's [fun] is silent
    source text in the [Lit] following [modifiers], and that is the anchor. The
    result is rendered as a [match: field] rule by {!render_pattern_body_field}.

    Returns [None] unless the span is a direct child of [parent], the result is
    a coherent edit, and a concrete keyword survives in the signature — the
    latter is what keeps anchoring to genuine declarations ([fun]/[def]/[val])
    rather than to bracket scaffolding like a class body. *)

(** Rename the after side's orphan holes onto the before side's, pairing them in
    first-appearance order. A body change pair anti-unifies its two sides
    independently, so when the after-side value is rendered differently from the
    before-side one — a [{ return f(a,b,c) } ⤳ = f(a, b, c,)] where ktlint added
    a trailing comma — the shared hole counter cannot recognise them as the same
    value and assigns distinct indices ([{ return _H0 } ⤳ = _H1]). The after
    hole is then unbound and the rule unapplicable. Pairing the leftover holes
    positionally restores [{ return _H0 } ⤳ = _H0]; the reflow difference falls
    out as a decomposable residual. Sound because the gate re-validates every
    site: a wrong pairing produces a transform that does not reproduce the after
    and is shed. No-op unless the orphan counts match on both sides. *)
let realign_orphan_holes (ep : edit_pat) : edit_pat =
  let order p = List.rev (collect_holes [] p) in
  let bh = order ep.before and ah = order ep.after in
  let before_only = List.filter (fun h -> not (List.mem h ah)) bh in
  let after_only = List.filter (fun h -> not (List.mem h bh)) ah in
  if after_only <> [] && List.length before_only = List.length after_only then begin
    let remap = List.combine after_only before_only in
    let rec rn = function
      | Hole h -> Hole (Option.value ~default:h (List.assoc_opt h remap))
      | Ellipsis -> Ellipsis
      | Leaf _ as l -> l
      | PNode n ->
          PNode
            {
              n with
              children =
                List.map (fun c -> { c with child = rn c.child }) n.children;
            }
    in
    { ep with after = rn ep.after }
  end
  else ep

let build_anchored_decl source (parent : Tree.src Tree.t) ~body_start ~body_end
    (body_ep : edit_pat) : edit_pat option =
  let kept =
    List.filter
      (fun (c : Tree.src Tree.child) -> not c.node.is_extra)
      parent.children
  in
  let karr = Array.of_list kept in
  let body_idx =
    let r = ref (-1) in
    Array.iteri
      (fun i (c : Tree.src Tree.child) ->
        if
          !r < 0 && c.node.start_byte = body_start && c.node.end_byte = body_end
        then r := i)
      karr;
    !r
  in
  if body_idx < 0 then None
  else begin
    let next = ref (max_hole body_ep + 1) in
    let cls =
      Array.mapi
        (fun i (c : Tree.src Tree.child) ->
          if i = body_idx then `Body
          else
            let cn = c.node in
            if cn.is_named && cn.children = [] then (
              let h = !next in
              incr next;
              `Keep (Hole h))
            else
              let p = of_src source cn in
              match seq_brackets p with
              | Some delims ->
                  `Keep (ellipsis_list_of cn.node_type cn.is_named delims)
              | None ->
                  (* An anonymous keyword leaf — [fun]/[def]/[val], which
                     tree-sitter exposes as a childless anonymous node — is the
                     structural anchor, kept concrete. Anonymous punctuation
                     ([:], [,]) is also childless but carries no keyword text;
                     it is a separator for a dropped optional (a return type's
                     [:]) and is dropped with it. Anything with children
                     (modifiers, return type) is dropped. *)
                  if cn.children = [] && has_concrete p then `Keep p else `Drop)
        karr
    in
    let newidx = Array.make (Array.length karr) None in
    let k = ref 0 in
    Array.iteri
      (fun i c ->
        match c with
        | `Drop -> ()
        | _ ->
            newidx.(i) <- Some !k;
            incr k)
      cls;
    let build_children body_child =
      let acc = ref [] in
      Array.iteri
        (fun i c ->
          match c with
          | `Drop -> ()
          | `Body ->
              acc :=
                { field_name = karr.(i).field_name; child = body_child } :: !acc
          | `Keep p ->
              acc := { field_name = karr.(i).field_name; child = p } :: !acc)
        cls;
      List.rev !acc
    in
    let template =
      let orig =
        build_template ~source ~node:parent
          ~keep:(fun (n : Tree.src Tree.t) -> not n.is_extra)
          ()
      in
      let rec go acc = function
        | [] -> List.rev acc
        | Slot j :: rest -> (
            match newidx.(j) with
            | Some nj -> go (Slot nj :: acc) rest
            | None -> (
                match acc with
                | Lit l :: acc' when not (has_keyword_text l) -> go acc' rest
                | _ -> (
                    match rest with
                    | Lit l :: r when not (has_keyword_text l) -> go acc r
                    | r -> go acc r)))
        | (Lit _ as l) :: rest -> go (l :: acc) rest
      in
      (* Drop leading whitespace of the first Lit so the [modifiers]-dropped and
         no-modifiers shapes (" fun" vs "fun") render — and dedupe — alike. *)
      match go [] orig with
      | Lit l :: rest ->
          let j = ref 0 in
          while !j < String.length l && (l.[!j] = ' ' || l.[!j] = '\t') do
            incr j
          done;
          Lit (String.sub l !j (String.length l - !j)) :: rest
      | t -> t
    in
    (* A surviving concrete signature anchor — the structural keyword
       ([fun]/[def]/[val]), which tree-sitter exposes as an anonymous child
       node (kept concrete above), or a keyword in a [Lit]. Without one the
       "declaration" is just bracket scaffolding (a bare block, a class body)
       and the rule would not be anchored to a real definition. *)
    let signature_anchor =
      Array.exists (function `Keep p -> has_concrete p | _ -> false) cls
      || List.exists
           (function Lit l -> has_keyword_text l | _ -> false)
           template
    in
    if not signature_anchor then None
    else
      let mk body_child =
        PNode
          {
            node_type = parent.node_type;
            is_named = parent.is_named;
            children = build_children body_child;
            template;
          }
      in
      let ep =
        strip_line_comments
          (realign_orphan_holes
             { before = mk body_ep.before; after = mk body_ep.after })
      in
      if
        has_concrete ep.before && has_concrete_edit ep
        && no_orphan_after_holes ep && no_junk_passthrough ep
      then Some ep
      else None
  end
