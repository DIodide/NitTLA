module Nit_hash = Hash
open Core
module Hash = Nit_hash (* Core also defines Hash; use ours *)

type t = Blob of Blob.t | Tree of Tree.t | Commit of Commit.t
[@@deriving equal]

let serialize (obj : t) : string =
  match obj with
  | Blob blob -> "blob\000" ^ Blob.serialize blob
  | Tree tree -> "tree\000" ^ Tree.serialize tree
  | Commit commit -> "commit\000" ^ Commit.serialize commit

let deserialize (contents : string) : t Or_error.t =
  let open Or_error.Let_syntax in
  let%bind contents_type, object_contents =
    match String.lsplit2 contents ~on:'\000' with
    | Some pair -> Ok pair
    | None -> Or_error.error_s [%message "object has no header"]
  in

  match contents_type with
  | "blob" -> Ok (Blob (Blob.deserialize object_contents))
  | "tree" ->
      Or_error.try_with (fun () -> Tree (Tree.deserialize object_contents))
  | "commit" ->
      Or_error.try_with (fun () -> Commit (Commit.deserialize object_contents))
  | _ -> Or_error.error_s [%message "contents was not of valid type"]

(* Blob.t, Tree.t and Commit.t are abstract outside their modules, so the
   fixtures are built by deserializing sexps. *)
let sample_tree =
  Tree.deserialize "((children(((mode File)(name a.txt)(hash 1)))))"

let sample_commit = Commit.deserialize "((tree abc)(parents(p1))(message hi))"

(* deserialize now returns an Or_error.t: [round_trip] unwraps the Ok (raising,
   and so failing the test, on Error) and [fails] checks for an Error. *)
let round_trip obj = Or_error.ok_exn (deserialize (serialize obj))
let fails contents = Result.is_error (deserialize contents)

let%test "round_trip blob" =
  let obj = Blob (Blob.deserialize "file contents\n") in
  equal (round_trip obj) obj

let%test "round_trip blob containing nul" =
  let obj = Blob (Blob.deserialize "a\000b") in
  equal (round_trip obj) obj

let%test "round_trip tree" =
  let obj = Tree sample_tree in
  equal (round_trip obj) obj

let%test "round_trip commit" =
  let obj = Commit sample_commit in
  equal (round_trip obj) obj

let%test "round trip keeps object kind" =
  (* a blob whose bytes look like a serialized tree must stay a blob *)
  let obj = Blob (Blob.deserialize (Tree.serialize sample_tree)) in
  match round_trip obj with Blob _ -> true | Tree _ | Commit _ -> false

let%test "round trip kind not equal" =
  not (equal (round_trip (Blob (Blob.deserialize "x"))) (Commit sample_commit))

let%test "deserialize missing header fails" = fails "no header here"
let%test "deserialize unknown kind fails" = fails "bogus\000data"

(* ---------- behaviour beyond round trips ---------- *)

let blob s = Blob (Blob.deserialize s)

let%test "blob header is exact" =
  String.equal (serialize (blob "body")) "blob\000body"

let%test "tree header prefix" =
  String.is_prefix ~prefix:"tree\000" (serialize (Tree sample_tree))

let%test "commit header prefix" =
  String.is_prefix ~prefix:"commit\000" (serialize (Commit sample_commit))

let%test "round_trip empty blob" =
  String.equal (serialize (blob "")) "blob\000"
  && equal (Or_error.ok_exn (deserialize "blob\000")) (blob "")

let%test "only the first nul ends the header" =
  equal (Or_error.ok_exn (deserialize "blob\000a\000b\000")) (blob "a\000b\000")

let%test "equal is reflexive" = equal (Tree sample_tree) (Tree sample_tree)

let%test "different kinds are never equal" =
  not (equal (Tree sample_tree) (Commit sample_commit))

let%test "same body, different kind, different hash" =
  let body = Tree.serialize sample_tree in
  not
    (Hash.equal
       (Hash.of_contents (serialize (blob body)))
       (Hash.of_contents (serialize (Tree sample_tree))))

let%test "same object hashes the same" =
  Hash.equal
    (Hash.of_contents (serialize (Commit sample_commit)))
    (Hash.of_contents (serialize (Commit sample_commit)))

let%test "deserialize empty string fails" = fails ""
let%test "deserialize empty kind fails" = fails "\000x"
let%test "deserialize kind is case sensitive" = fails "Blob\000x"
let%test "deserialize tree with empty body fails" = fails "tree\000"

let%test "deserialize commit with garbage body fails" =
  fails "commit\000not a commit"
