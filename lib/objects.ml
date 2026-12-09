type t = Blob of Blob.t | Tree of Tree.t | Commit of Commit.t
[@@deriving equal]

let seralize (obj : t) : string =
  match obj with
  | Blob blob -> "blob\000" ^ Blob.seralize blob
  | Tree tree -> "tree\000" ^ Tree.seralize tree
  | Commit commit -> "commit\000" ^ Commit.seralize commit

let deseralize (contents : string) : t =
  let idx =
    match String.index_opt contents '\000' with
    | Some idx -> idx
    | None -> failwith "invalid contents"
  in

  let contents_type = String.sub contents 0 idx in
  let object_contents =
    String.sub contents (idx + 1) (String.length contents - idx - 1)
  in
  match contents_type with
  | "blob" -> Blob (Blob.deseralize object_contents)
  | "tree" -> Tree (Tree.deseralize object_contents)
  | "commit" -> Commit (Commit.deseralize object_contents)
  | _ -> failwith "invalid contents type"

(* Blob.t, Tree.t and Commit.t are abstract outside their modules, so the
   fixtures are built by deserializing sexps. *)
let sample_tree =
  Tree.deseralize "((children(((mode File)(name a.txt)(hash 1)))))"

let sample_commit = Commit.deseralize "((tree abc)(parents(p1))(message hi))"

let%test "round_trip blob" =
  let obj = Blob (Blob.deseralize "file contents\n") in
  equal (deseralize (seralize obj)) obj

let%test "round_trip blob containing nul" =
  let obj = Blob (Blob.deseralize "a\000b") in
  equal (deseralize (seralize obj)) obj

let%test "round_trip tree" =
  let obj = Tree sample_tree in
  equal (deseralize (seralize obj)) obj

let%test "round_trip commit" =
  let obj = Commit sample_commit in
  equal (deseralize (seralize obj)) obj

let%test "round trip keeps object kind" =
  (* a blob whose bytes look like a serialized tree must stay a blob *)
  let obj = Blob (Blob.deseralize (Tree.seralize sample_tree)) in
  match deseralize (seralize obj) with
  | Blob _ -> true
  | Tree _ | Commit _ -> false

let%test "round trip kind not equal" =
  not
    (equal
       (deseralize (seralize (Blob (Blob.deseralize "x"))))
       (Commit sample_commit))

let%test "deseralize missing header fails" =
  match deseralize "no header here" with
  | _ -> false
  | exception Failure _ -> true

let%test "deseralize unknown kind fails" =
  match deseralize "bogus\000data" with
  | _ -> false
  | exception Failure _ -> true
