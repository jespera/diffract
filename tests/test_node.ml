(** Tests for the Tree module *)

open Diffract

let ctx = Context.create ()

let parse_ts source =
  let tree = Diffract.parse_tree ~ctx ~language:"typescript" source in
  (tree.root, tree.source)

(* Test: Root node type *)
let test_root_node_type () =
  let root, _ = parse_ts "const x = 1;" in
  Alcotest.(check string) "root is program" "program" root.Tree.node_type

(* Test: Can find child nodes *)
let test_find_children () =
  let root, _ = parse_ts "function foo() {}" in
  let children = root.Tree.named_children in
  Alcotest.(check bool) "has children" true (List.length children > 0);
  let child_types = List.map (fun n -> n.Tree.node_type) children in
  Alcotest.(check bool)
    "contains function_declaration" true
    (List.mem "function_declaration" child_types)

(* Test: Text extraction *)
let test_text_extraction () =
  let source = "const x = 42;" in
  let tree = Diffract.parse_tree ~ctx ~language:"typescript" source in
  let text = Tree.text tree.source tree.root in
  Alcotest.(check string) "text matches source" source text

(* Test: Text extraction for child *)
let test_child_text_extraction () =
  let source = "const x = 42;" in
  let tree = Diffract.parse_tree ~ctx ~language:"typescript" source in
  let numbers = Tree.find_by_type "number" tree.root in
  Alcotest.(check bool) "found number" true (List.length numbers > 0);
  let num = List.hd numbers in
  Alcotest.(check string) "number text" "42" (Tree.text tree.source num)

(* Test: find_by_type *)
let test_find_by_type () =
  let source = "function foo(a, b) { return a + b; }" in
  let root, _ = parse_ts source in
  let identifiers = Tree.find_by_type "identifier" root in
  (* Should find: foo, a, b, a, b *)
  Alcotest.(check bool)
    "found multiple identifiers" true
    (List.length identifiers >= 4)

(* Test: named_children vs children *)
let test_named_vs_all_children () =
  let source = "(1 + 2)" in
  let root, _ = parse_ts source in
  let exprs = Tree.find_by_type "binary_expression" root in
  Alcotest.(check bool) "found binary_expression" true (List.length exprs > 0);
  let expr = List.hd exprs in
  let named_count = List.length expr.Tree.named_children in
  let all_count = List.length expr.Tree.children in
  (* binary_expression has named children (operands) and anonymous (+) *)
  Alcotest.(check bool)
    "all_count >= named_count" true (all_count >= named_count)

(* Test: child_by_field_name returns option *)
let test_child_by_field_name () =
  let root, _ = parse_ts "const x = 1;" in
  (* Root doesn't have a nonexistent_field *)
  let missing = Tree.child_by_field_name root "nonexistent_field" in
  Alcotest.(check bool) "missing field is None" true (Option.is_none missing)

(* Test: traverse visits all nodes *)
let test_traverse () =
  let source = "const x = 1;" in
  let root, _ = parse_ts source in
  let count = ref 0 in
  Tree.traverse (fun _ -> incr count) root;
  Alcotest.(check bool) "visited multiple nodes" true (!count > 1)

(* Test: Identical sources produce same hash *)
let test_hash_identical_trees () =
  let tree1 = Diffract.parse_tree ~ctx ~language:"typescript" "const x = 1;" in
  let tree2 = Diffract.parse_tree ~ctx ~language:"typescript" "const x = 1;" in
  Alcotest.(check int)
    "same source same hash" tree1.root.Tree.hash tree2.root.Tree.hash

(* Test: Different sources produce different hash *)
let test_hash_different_trees () =
  let tree1 = Diffract.parse_tree ~ctx ~language:"typescript" "const x = 1;" in
  let tree2 = Diffract.parse_tree ~ctx ~language:"typescript" "const y = 2;" in
  Alcotest.(check bool)
    "different source different hash" true
    (tree1.root.Tree.hash <> tree2.root.Tree.hash)

(* Test: equal returns true for same source parsed twice *)
let test_equal_same_source () =
  let source = "function foo(a, b) { return a + b; }" in
  let tree1 = Diffract.parse_tree ~ctx ~language:"typescript" source in
  let tree2 = Diffract.parse_tree ~ctx ~language:"typescript" source in
  Alcotest.(check bool)
    "equal trees" true
    (Tree.equal tree1.source tree1.root tree2.source tree2.root)

(* Test: equal returns false for different sources *)
let test_equal_different_source () =
  let tree1 = Diffract.parse_tree ~ctx ~language:"typescript" "const x = 1;" in
  let tree2 = Diffract.parse_tree ~ctx ~language:"typescript" "const y = 2;" in
  Alcotest.(check bool)
    "not equal trees" false
    (Tree.equal tree1.source tree1.root tree2.source tree2.root)

(* Test: Formatting differences don't affect hash *)
let test_hash_formatting_insensitive () =
  let tree1 = Diffract.parse_tree ~ctx ~language:"typescript" "f(x,  y)" in
  let tree2 = Diffract.parse_tree ~ctx ~language:"typescript" "f(x,y)" in
  let root1 = tree1.root in
  let root2 = tree2.root in
  Alcotest.(check int)
    "formatting insensitive hash" root1.Tree.hash root2.Tree.hash;
  Alcotest.(check bool)
    "formatting insensitive equal" true
    (Tree.equal tree1.source root1 tree2.source root2)

(* Test: equal works on subtrees *)
let test_equal_subtree () =
  let tree1 =
    Diffract.parse_tree ~ctx ~language:"typescript" "const x = f(1, 2);"
  in
  let tree2 =
    Diffract.parse_tree ~ctx ~language:"typescript" "let y = f(1, 2);"
  in
  (* The call expression f(1, 2) should be equal in both *)
  let calls1 = Tree.find_by_type "call_expression" tree1.root in
  let calls2 = Tree.find_by_type "call_expression" tree2.root in
  Alcotest.(check bool)
    "found calls" true
    (List.length calls1 > 0 && List.length calls2 > 0);
  let call1 = List.hd calls1 in
  let call2 = List.hd calls2 in
  Alcotest.(check int) "subtree same hash" call1.Tree.hash call2.Tree.hash;
  Alcotest.(check bool)
    "subtree equal" true
    (Tree.equal tree1.source call1 tree2.source call2)

(* Test: error recovery's fabricated zero-width nodes carry is_missing.
   [a || )] parses without any ERROR node — the damage marker is a missing
   operand — so the flag is the only way to see this breakage. *)
let test_is_missing () =
  let count_missing root =
    let n = ref 0 in
    Tree.traverse (fun node -> if node.Tree.is_missing then incr n) root;
    !n
  in
  let broken =
    Diffract.parse_tree ~ctx ~language:"php"
      "<?php\nif ('a' === substr($u, 0, 8) || ) {\n  echo \"x\";\n}\n"
  in
  Alcotest.(check bool)
    "no ERROR node despite breakage" false (Tree.has_errors broken);
  Alcotest.(check bool)
    "broken parse has a missing node" true
    (count_missing broken.root > 0);
  let clean =
    Diffract.parse_tree ~ctx ~language:"php"
      "<?php\nif ('a' === substr($u, 0, 8) || $b) {\n  echo \"x\";\n}\n"
  in
  Alcotest.(check int) "clean parse has none" 0 (count_missing clean.root)

(* Grammar-pin regression. tree-sitter-kotlin before #278/#280 parsed a
   modifier-led declaration followed by another one as an [infix_expression]
   whose modifiers were plain identifiers — and did so with NO error node, so
   [Tree.unparsed_regions] could not report it and rule derivation would run
   against a wrong tree in silence. A grammar downgrade must fail here rather
   than quietly change what every Kotlin corpus means. *)
let test_kotlin_modifier_led_declarations () =
  let tree =
    Diffract.parse_tree ~ctx ~language:"kotlin"
      "internal open class First {}\nclass Second {}\n"
  in
  let types =
    List.map (fun n -> n.Tree.node_type) tree.Tree.root.Tree.named_children
  in
  Alcotest.(check (list string))
    "both are class declarations, not infix expressions"
    [ "class_declaration"; "class_declaration" ]
    types

(* Grammar-pin regressions of the same silent kind, fixed upstream in #298
   and #285 and picked up by the #326 pin. A statement opening with [(] on the line
   after a call was read as a second argument list for that call, fusing
   [min(a, b)] with the next line into [min(a, b)(0 until n).forEach { }]. *)
let test_kotlin_paren_statement_boundary () =
  let source =
    "fun f() {\n    val n = min(a, b)\n    (0 until n).forEach { }\n}\n"
  in
  let tree = Diffract.parse_tree ~ctx ~language:"kotlin" source in
  match Tree.find_by_type "property_declaration" tree.Tree.root with
  | [ decl ] ->
      Alcotest.(check string)
        "the declaration ends on its own line" "val n = min(a, b)"
        (Tree.text tree.Tree.source decl)
  | decls ->
      Alcotest.failf "expected one property_declaration, got %d"
        (List.length decls)

(* A block comment between the imports and a modifier-led declaration was
   swallowed by the import's automatic semicolon: no node, so its text never
   reached the leaf stream. *)
let test_kotlin_comment_after_imports () =
  let tree =
    Diffract.parse_tree ~ctx ~language:"kotlin"
      "import a.b\n\n/**\n * Doc.\n */\nabstract class C\n"
  in
  let types =
    List.map (fun n -> n.Tree.node_type) tree.Tree.root.Tree.named_children
  in
  Alcotest.(check (list string))
    "the comment is a node of its own"
    [ "import_list"; "multiline_comment"; "class_declaration" ]
    types

(* XML support is why the Scala grammar is pinned beyond the npm release. *)
let test_scala_xml_literal () =
  let xml = {|<item id="1">{name}</item>|} in
  let tree =
    Diffract.parse_tree ~ctx ~language:"scala"
      ("object Example { val doc = " ^ xml ^ " }")
  in
  Alcotest.(check (list (pair int int)))
    "no parse errors" []
    (Tree.unparsed_regions tree);
  Alcotest.(check (list string))
    "XML literal spans the element and embedded Scala expression" [ xml ]
    (List.map (Tree.text tree.source)
       (Tree.find_by_type "xml_expression" tree.root))

let tests =
  [
    Alcotest.test_case "scala XML literal" `Quick test_scala_xml_literal;
    Alcotest.test_case "root node type" `Quick test_root_node_type;
    Alcotest.test_case "kotlin modifier-led declarations" `Quick
      test_kotlin_modifier_led_declarations;
    Alcotest.test_case "kotlin paren statement boundary" `Quick
      test_kotlin_paren_statement_boundary;
    Alcotest.test_case "kotlin comment after imports" `Quick
      test_kotlin_comment_after_imports;
    Alcotest.test_case "is_missing on recovery nodes" `Quick test_is_missing;
    Alcotest.test_case "find children" `Quick test_find_children;
    Alcotest.test_case "text extraction" `Quick test_text_extraction;
    Alcotest.test_case "child text extraction" `Quick test_child_text_extraction;
    Alcotest.test_case "find_by_type" `Quick test_find_by_type;
    Alcotest.test_case "named vs all children" `Quick test_named_vs_all_children;
    Alcotest.test_case "child_by_field_name" `Quick test_child_by_field_name;
    Alcotest.test_case "traverse" `Quick test_traverse;
    Alcotest.test_case "hash identical trees" `Quick test_hash_identical_trees;
    Alcotest.test_case "hash different trees" `Quick test_hash_different_trees;
    Alcotest.test_case "equal same source" `Quick test_equal_same_source;
    Alcotest.test_case "equal different source" `Quick
      test_equal_different_source;
    Alcotest.test_case "hash formatting insensitive" `Quick
      test_hash_formatting_insensitive;
    Alcotest.test_case "equal subtree" `Quick test_equal_subtree;
  ]
