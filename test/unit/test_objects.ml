open Core
open Test_helpers

let sample_tree =
  Tree.deserialize "((children(((mode File)(name a.txt)(hash 1)))))"

let sample_commit = Commit.deserialize "((tree abc)(parents(p1))(message hi))"

let round_trip obj = Or_error.ok_exn (Objects.deserialize (Objects.serialize obj))
let fails contents = Result.is_error (Objects.deserialize contents)

let%test "round_trip blob" =
  let obj = Objects.Blob (Blob.deserialize "file contents\n") in
  Objects.equal (round_trip obj) obj

let%test "round_trip blob containing nul" =
  let obj = Objects.Blob (Blob.deserialize "a\000b") in
  Objects.equal (round_trip obj) obj

let%test "round_trip tree" =
  let obj = Objects.Tree sample_tree in
  Objects.equal (round_trip obj) obj

let%test "round_trip commit" =
  let obj = Objects.Commit sample_commit in
  Objects.equal (round_trip obj) obj

let%test "round trip keeps object kind" =
  (* a blob whose bytes look like a serialized tree must stay a blob *)
  let obj = Objects.Blob (Blob.deserialize (Tree.serialize sample_tree)) in
  match round_trip obj with Blob _ -> true | Tree _ | Commit _ -> false

let%test "round trip kind not equal" =
  not
    (Objects.equal
       (round_trip (Objects.Blob (Blob.deserialize "x")))
       (Objects.Commit sample_commit))

let%test "deserialize missing header fails" = fails "no header here"
let%test "deserialize unknown kind fails" = fails "bogus\000data"

(* ---------- behaviour beyond round trips ---------- *)

let blob s = Objects.Blob (Blob.deserialize s)

let%test "blob header is exact" =
  String.equal (Objects.serialize (blob "body")) "blob\000body"

let%test "tree header prefix" =
  String.is_prefix ~prefix:"tree\000" (Objects.serialize (Objects.Tree sample_tree))

let%test "commit header prefix" =
  String.is_prefix ~prefix:"commit\000"
    (Objects.serialize (Objects.Commit sample_commit))

let%test "round_trip empty blob" =
  String.equal (Objects.serialize (blob "")) "blob\000"
  && Objects.equal (Or_error.ok_exn (Objects.deserialize "blob\000")) (blob "")

let%test "only the first nul ends the header" =
  Objects.equal
    (Or_error.ok_exn (Objects.deserialize "blob\000a\000b\000"))
    (blob "a\000b\000")

let%test "equal is reflexive" =
  Objects.equal (Objects.Tree sample_tree) (Objects.Tree sample_tree)

let%test "different kinds are never equal" =
  not (Objects.equal (Objects.Tree sample_tree) (Objects.Commit sample_commit))

let%test "same body, different kind, different hash" =
  let body = Tree.serialize sample_tree in
  not
    (Hash.equal
       (Hash.of_contents (Objects.serialize (blob body)))
       (Hash.of_contents (Objects.serialize (Objects.Tree sample_tree))))

let%test "same object hashes the same" =
  Hash.equal
    (Hash.of_contents (Objects.serialize (Objects.Commit sample_commit)))
    (Hash.of_contents (Objects.serialize (Objects.Commit sample_commit)))

let%test "deserialize empty string fails" = fails ""
let%test "deserialize empty kind fails" = fails "\000x"
let%test "deserialize kind is case sensitive" = fails "Blob\000x"
let%test "deserialize tree with empty body fails" = fails "tree\000"

let%test "deserialize commit with garbage body fails" =
  fails "commit\000not a commit"
