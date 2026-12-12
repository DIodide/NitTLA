module Nit_hash = Hash
open Core
module Hash = Nit_hash (* Core also defines Hash; use ours *)

type t = { tree : Hash.t; parents : Hash.t list; message : string }
[@@deriving sexp, equal]

let create ~(tree : Hash.t) ~(parents : Hash.t list) ~(message : string) : t =
  { tree; parents; message }

let tree (t : t) : Hash.t = t.tree
let parents (t : t) : Hash.t list = t.parents
let message (t : t) : string = t.message

let serialize (t : t) : string = sexp_of_t t |> Sexp.to_string
let deserialize (contents : string) : t = Sexp.of_string contents |> t_of_sexp

let%test "round_trip root commit" =
  let commit =
    { tree = Hash.of_string "abc"; parents = []; message = "initial" }
  in
  equal (deserialize (serialize commit)) commit

let%test "round_trip multiple parents" =
  let commit =
    {
      tree = Hash.of_string "abc";
      parents = [ Hash.of_string "p1"; Hash.of_string "p2" ];
      message = "merge";
    }
  in
  equal (deserialize (serialize commit)) commit

let%test "round_trip message with special characters" =
  let commit =
    {
      tree = Hash.of_string "abc";
      parents = [];
      message = "line one\nline \"two\" (with parens) \000 end";
    }
  in
  equal (deserialize (serialize commit)) commit

let%test "round trip tree not equal" =
  let c1 = { tree = Hash.of_string "abc"; parents = []; message = "m" } in
  let c2 = { tree = Hash.of_string "abd"; parents = []; message = "m" } in
  not (equal (deserialize (serialize c1)) c2)

let%test "round trip parents not equal" =
  let c1 =
    {
      tree = Hash.of_string "abc";
      parents = [ Hash.of_string "p1" ];
      message = "m";
    }
  in
  let c2 = { tree = Hash.of_string "abc"; parents = []; message = "m" } in
  not (equal (deserialize (serialize c1)) c2)

let%test "round trip message not equal" =
  let c1 = { tree = Hash.of_string "abc"; parents = []; message = "m" } in
  let c2 = { tree = Hash.of_string "abc"; parents = []; message = "n" } in
  not (equal (deserialize (serialize c1)) c2)

(* ---------- behaviour beyond round trips ---------- *)

let raises f = match f () with _ -> false | exception _ -> true

let sample =
  {
    tree = Hash.of_string "t1";
    parents = [ Hash.of_string "p1"; Hash.of_string "p2" ];
    message = "msg";
  }

(* Pins the on-disk format: if this changes, every existing commit hash
   changes too. *)
let%expect_test "serialized format" =
  print_endline (serialize sample);
  [%expect {| ((tree t1)(parents(p1 p2))(message msg)) |}]

let%test "serialize is deterministic" =
  String.equal (serialize sample) (serialize sample)

let%test "parent order matters" =
  not
    (equal sample
       { sample with parents = [ Hash.of_string "p2"; Hash.of_string "p1" ] })

let%test "round_trip empty message" =
  let c = { sample with message = "" } in
  equal (deserialize (serialize c)) c

let%test "round_trip unicode message" =
  let c = { sample with message = "fix: naïve café ✓" } in
  equal (deserialize (serialize c)) c

let%test "round_trip many parents" =
  let parents = List.init 50 ~f:(fun i -> Hash.of_string (Int.to_string i)) in
  let c = { sample with parents } in
  equal (deserialize (serialize c)) c

let%test "equal is reflexive" = equal sample sample

let%test "deserialize accepts fields in any order" =
  equal
    (deserialize "((message msg)(parents(p1 p2))(tree t1))")
    sample

let%test "deserialize empty string fails" = raises (fun () -> deserialize "")
let%test "deserialize truncated sexp fails" =
  raises (fun () -> deserialize "((tree t1)(parents")

let%test "deserialize missing field fails" =
  raises (fun () -> deserialize "((tree t1)(parents()))")

let%test "deserialize extra field fails" =
  raises (fun () ->
      deserialize "((tree t1)(parents())(message m)(author me))")

let%test "deserialize trailing garbage fails" =
  raises (fun () -> deserialize (serialize sample ^ " extra"))

let%test "deserialize parents not a list fails" =
  raises (fun () -> deserialize "((tree t1)(parents p1)(message m))")

let%test "identical commits hash the same" =
  Hash.equal
    (Hash.of_contents (serialize sample))
    (Hash.of_contents (serialize { sample with message = "msg" }))

let%test "changing the message changes the hash" =
  not
    (Hash.equal
       (Hash.of_contents (serialize sample))
       (Hash.of_contents (serialize { sample with message = "msg2" })))
