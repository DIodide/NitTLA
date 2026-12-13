open Core
open Test_helpers

let%test "round_trip root commit" =
  let commit =
    Commit.create ~tree:(Hash.of_string "abc") ~parents:[] ~message:"initial"
  in
  Commit.equal (Commit.deserialize (Commit.serialize commit)) commit

let%test "round_trip multiple parents" =
  let commit =
    Commit.create
      ~tree:(Hash.of_string "abc")
      ~parents:[ Hash.of_string "p1"; Hash.of_string "p2" ]
      ~message:"merge"
  in
  Commit.equal (Commit.deserialize (Commit.serialize commit)) commit

let%test "round_trip message with special characters" =
  let commit =
    Commit.create
      ~tree:(Hash.of_string "abc")
      ~parents:[]
      ~message:"line one\nline \"two\" (with parens) \000 end"
  in
  Commit.equal (Commit.deserialize (Commit.serialize commit)) commit

let%test "round trip tree not equal" =
  let c1 = Commit.create ~tree:(Hash.of_string "abc") ~parents:[] ~message:"m" in
  let c2 = Commit.create ~tree:(Hash.of_string "abd") ~parents:[] ~message:"m" in
  not (Commit.equal (Commit.deserialize (Commit.serialize c1)) c2)

let%test "round trip parents not equal" =
  let c1 =
    Commit.create ~tree:(Hash.of_string "abc") ~parents:[ Hash.of_string "p1" ]
      ~message:"m"
  in
  let c2 = Commit.create ~tree:(Hash.of_string "abc") ~parents:[] ~message:"m" in
  not (Commit.equal (Commit.deserialize (Commit.serialize c1)) c2)

let%test "round trip message not equal" =
  let c1 = Commit.create ~tree:(Hash.of_string "abc") ~parents:[] ~message:"m" in
  let c2 = Commit.create ~tree:(Hash.of_string "abc") ~parents:[] ~message:"n" in
  not (Commit.equal (Commit.deserialize (Commit.serialize c1)) c2)

(* ---------- behaviour beyond round trips ---------- *)

let sample =
  Commit.create
    ~tree:(Hash.of_string "t1")
    ~parents:[ Hash.of_string "p1"; Hash.of_string "p2" ]
    ~message:"msg"

(* Pins the on-disk format: if this changes, every existing commit hash
   changes too. *)
let%expect_test "serialized format" =
  print_endline (Commit.serialize sample);
  [%expect {| ((tree t1)(parents(p1 p2))(message msg)) |}]

let%test "serialize is deterministic" =
  String.equal (Commit.serialize sample) (Commit.serialize sample)

let%test "parent order matters" =
  not
    (Commit.equal sample
       (Commit.create ~tree:(Commit.tree sample)
          ~parents:[ Hash.of_string "p2"; Hash.of_string "p1" ]
          ~message:(Commit.message sample)))

let%test "round_trip empty message" =
  let c =
    Commit.create ~tree:(Commit.tree sample) ~parents:(Commit.parents sample)
      ~message:""
  in
  Commit.equal (Commit.deserialize (Commit.serialize c)) c

let%test "round_trip unicode message" =
  let c =
    Commit.create ~tree:(Commit.tree sample) ~parents:(Commit.parents sample)
      ~message:"fix: naïve café ✓"
  in
  Commit.equal (Commit.deserialize (Commit.serialize c)) c

let%test "round_trip many parents" =
  let parents = List.init 50 ~f:(fun i -> Hash.of_string (Int.to_string i)) in
  let c =
    Commit.create ~tree:(Commit.tree sample) ~parents
      ~message:(Commit.message sample)
  in
  Commit.equal (Commit.deserialize (Commit.serialize c)) c

let%test "equal is reflexive" = Commit.equal sample sample

let%test "deserialize accepts fields in any order" =
  Commit.equal
    (Commit.deserialize "((message msg)(parents(p1 p2))(tree t1))")
    sample

let%test "deserialize empty string fails" =
  raises (fun () -> Commit.deserialize "")

let%test "deserialize truncated sexp fails" =
  raises (fun () -> Commit.deserialize "((tree t1)(parents")

let%test "deserialize missing field fails" =
  raises (fun () -> Commit.deserialize "((tree t1)(parents()))")

let%test "deserialize extra field fails" =
  raises (fun () ->
      Commit.deserialize "((tree t1)(parents())(message m)(author me))")

let%test "deserialize trailing garbage fails" =
  raises (fun () -> Commit.deserialize (Commit.serialize sample ^ " extra"))

let%test "deserialize parents not a list fails" =
  raises (fun () -> Commit.deserialize "((tree t1)(parents p1)(message m))")

let%test "identical commits hash the same" =
  let same =
    Commit.create ~tree:(Commit.tree sample) ~parents:(Commit.parents sample)
      ~message:"msg"
  in
  Hash.equal
    (Hash.of_contents (Commit.serialize sample))
    (Hash.of_contents (Commit.serialize same))

let%test "changing the message changes the hash" =
  let other =
    Commit.create ~tree:(Commit.tree sample) ~parents:(Commit.parents sample)
      ~message:"msg2"
  in
  not
    (Hash.equal
       (Hash.of_contents (Commit.serialize sample))
       (Hash.of_contents (Commit.serialize other)))
