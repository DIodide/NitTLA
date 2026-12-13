open Core
open Test_helpers

let node ?(mode = Tree.File) name hash : Tree.node =
  { mode; name; hash = Hash.of_string hash }

let%test "round_trip empty" =
  Tree.equal (Tree.deserialize (Tree.serialize (Tree.create []))) (Tree.create [])

let%test "round_trip non empty" =
  let tree = Tree.create [ node "name" "1" ] in
  Tree.equal (Tree.deserialize (Tree.serialize tree)) tree

let%test "round trip mode not equal" =
  let tree1 = Tree.create [ node ~mode:File "name" "1" ] in
  let tree2 = Tree.create [ node ~mode:Executable "name" "1" ] in
  not (Tree.equal (Tree.deserialize (Tree.serialize tree1)) tree2)

let%test "round trip name not equal" =
  let tree1 = Tree.create [ node "name" "1" ] in
  let tree2 = Tree.create [ node "name1" "1" ] in
  not (Tree.equal (Tree.deserialize (Tree.serialize tree1)) tree2)

let%test "round trip hash not equal" =
  let tree1 = Tree.create [ node "name" "1" ] in
  let tree2 = Tree.create [ node "name" "12" ] in
  not (Tree.equal (Tree.deserialize (Tree.serialize tree1)) tree2)

(* ---------- behaviour beyond round trips ---------- *)

let sample =
  Tree.create
    [
      node "README.md" "h1";
      node ~mode:Executable "run.sh" "h2";
      node ~mode:Directory "lib" "h3";
    ]

(* Pins the on-disk format: if this changes, every existing tree hash
   changes too. *)
let%expect_test "serialized format" =
  print_endline (Tree.serialize sample);
  [%expect
    {| ((children(((mode File)(name README.md)(hash h1))((mode Executable)(name run.sh)(hash h2))((mode Directory)(name lib)(hash h3))))) |}]

let%test "serialize is deterministic" =
  String.equal (Tree.serialize sample) (Tree.serialize sample)

let%test "round_trip every mode" =
  List.for_all [ Tree.File; Executable; Directory ] ~f:(fun mode ->
      let t = Tree.create [ node ~mode "x" "h" ] in
      Tree.equal (Tree.deserialize (Tree.serialize t)) t)

let%test "child order matters" =
  not (Tree.equal sample (Tree.create (List.rev (Tree.children sample))))

let%test "round_trip awkward names" =
  let t =
    Tree.create
      [
        node "has space" "h";
        node "(parens)" "h";
        node "quote\"d" "h";
        node "ünïcödé" "h";
        node "" "h";
      ]
  in
  Tree.equal (Tree.deserialize (Tree.serialize t)) t

let%test "round_trip many children" =
  let t =
    Tree.create (List.init 1000 ~f:(fun i -> node (Int.to_string i) "h"))
  in
  Tree.equal (Tree.deserialize (Tree.serialize t)) t

let%test "equal is reflexive" = Tree.equal sample sample

let%test "empty tree differs from non empty" =
  not (Tree.equal (Tree.create []) sample)

let%test "deserialize empty string fails" = raises (fun () -> Tree.deserialize "")

let%test "deserialize unknown mode fails" =
  raises (fun () ->
      Tree.deserialize "((children(((mode Symlink)(name a)(hash h)))))")

let%test "deserialize missing hash fails" =
  raises (fun () -> Tree.deserialize "((children(((mode File)(name a)))))")

let%test "deserialize child that is not a record fails" =
  raises (fun () -> Tree.deserialize "((children(a b c)))")

let%test "deserialize trailing garbage fails" =
  raises (fun () -> Tree.deserialize (Tree.serialize sample ^ "()"))

let%test "changing a child hash changes the tree hash" =
  let changed =
    Tree.create (node "README.md" "CHANGED" :: List.tl_exn (Tree.children sample))
  in
  not
    (Hash.equal
       (Hash.of_contents (Tree.serialize sample))
       (Hash.of_contents (Tree.serialize changed)))
