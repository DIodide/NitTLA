module Nithash = Hash
open Core
module Hash = Nithash

type mode = File | Executable | Directory [@@deriving sexp, equal]

type node = { mode : mode; name : string; hash : Hash.t }
[@@deriving sexp, equal]

type t = { children : node list } [@@deriving sexp, equal]

let create (children : node list) : t = { children }
let children (t : t) : node list = t.children

let seralize (tree : t) : string = sexp_of_t tree |> Sexp.to_string
let deseralize (contents : string) : t = Sexp.of_string contents |> t_of_sexp

(* Testing *)
let%test "round_trip empty" =
  equal (deseralize (seralize { children = [] })) { children = [] }

let%test "round_trip non empty" =
  let tree =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  equal (deseralize (seralize tree)) tree

let%test "round trip mode not equal" =
  let tree1 =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  let tree2 =
    {
      children =
        [ { mode = Executable; name = "name"; hash = Hash.of_string "1" } ];
    }
  in
  not (equal (deseralize (seralize tree1)) tree2)

let%test "round trip name not equal" =
  let tree1 =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  let tree2 =
    {
      children = [ { mode = File; name = "name1"; hash = Hash.of_string "1" } ];
    }
  in
  not (equal (deseralize (seralize tree1)) tree2)

let%test "round trip hash not equal" =
  let tree1 =
    { children = [ { mode = File; name = "name"; hash = Hash.of_string "1" } ] }
  in
  let tree2 =
    {
      children = [ { mode = File; name = "name"; hash = Hash.of_string "12" } ];
    }
  in
  not (equal (deseralize (seralize tree1)) tree2)

(* ---------- behaviour beyond round trips ---------- *)

let raises f = match f () with _ -> false | exception _ -> true
let node ?(mode = File) name hash = { mode; name; hash = Hash.of_string hash }

let sample =
  {
    children =
      [
        node "README.md" "h1";
        node ~mode:Executable "run.sh" "h2";
        node ~mode:Directory "lib" "h3";
      ];
  }

(* Pins the on-disk format: if this changes, every existing tree hash
   changes too. *)
let%expect_test "serialized format" =
  print_endline (seralize sample);
  [%expect
    {| ((children(((mode File)(name README.md)(hash h1))((mode Executable)(name run.sh)(hash h2))((mode Directory)(name lib)(hash h3))))) |}]

let%test "seralize is deterministic" =
  String.equal (seralize sample) (seralize sample)

let%test "round_trip every mode" =
  List.for_all [ File; Executable; Directory ] ~f:(fun mode ->
      let t = { children = [ node ~mode "x" "h" ] } in
      equal (deseralize (seralize t)) t)

let%test "child order matters" =
  not (equal sample { children = List.rev sample.children })

let%test "round_trip awkward names" =
  let t =
    {
      children =
        [
          node "has space" "h";
          node "(parens)" "h";
          node "quote\"d" "h";
          node "ünïcödé" "h";
          node "" "h";
        ];
    }
  in
  equal (deseralize (seralize t)) t

let%test "round_trip many children" =
  let t =
    { children = List.init 1000 ~f:(fun i -> node (Int.to_string i) "h") }
  in
  equal (deseralize (seralize t)) t

let%test "equal is reflexive" = equal sample sample

let%test "empty tree differs from non empty" =
  not (equal { children = [] } sample)

let%test "deseralize empty string fails" = raises (fun () -> deseralize "")

let%test "deseralize unknown mode fails" =
  raises (fun () -> deseralize "((children(((mode Symlink)(name a)(hash h)))))")

let%test "deseralize missing hash fails" =
  raises (fun () -> deseralize "((children(((mode File)(name a)))))")

let%test "deseralize child that is not a record fails" =
  raises (fun () -> deseralize "((children(a b c)))")

let%test "deseralize trailing garbage fails" =
  raises (fun () -> deseralize (seralize sample ^ "()"))

let%test "changing a child hash changes the tree hash" =
  let changed =
    { children = node "README.md" "CHANGED" :: List.tl_exn sample.children }
  in
  not
    (Hash.equal
       (Hash.of_contents (seralize sample))
       (Hash.of_contents (seralize changed)))
