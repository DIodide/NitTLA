open Core
open Test_helpers

let with_store (f : string -> Store.t -> bool) : bool =
  with_tmp_dir ~prefix:"nit-store" (fun dir -> f dir (Store.create dir))

let obj (contents : string) : Objects.t =
  Or_error.ok_exn (Objects.deserialize contents)

let blob s = Objects.Blob (Blob.create s)

let sample_tree =
  obj "tree\000((children(((mode File)(name a.txt)(hash 1)))))"

let sample_commit = obj "commit\000((tree abc)(parents(p1))(message hi))"

let round_trips (t : Store.t) (o : Objects.t) : bool =
  match Store.read t (Or_error.ok_exn (Store.write t o)) with
  | Ok o' -> Objects.equal o o'
  | Error _ -> false

let%test "round_trip blob" =
  with_store (fun _ t -> round_trips t (blob "hello\n"))

let%test "round_trip empty blob" =
  with_store (fun _ t -> round_trips t (blob ""))

let%test "round_trip blob with nul and high bytes" =
  with_store (fun _ t -> round_trips t (blob "a\000b\255\n"))

let%test "round_trip tree" = with_store (fun _ t -> round_trips t sample_tree)

let%test "round_trip commit" =
  with_store (fun _ t -> round_trips t sample_commit)

let%test "write returns the hash of the serialized object" =
  with_store (fun _ t ->
      let o = blob "hash me" in
      Hash.equal
        (Or_error.ok_exn (Store.write t o))
        (Hash.of_contents (Objects.serialize o)))

let%test "object file is named by hash and holds the serialized bytes" =
  with_store (fun dir t ->
      let o = sample_commit in
      let h = Or_error.ok_exn (Store.write t o) in
      let path = Filename.concat dir (Hash.to_string h) in
      String.equal (In_channel.read_all path) (Objects.serialize o))

let%test "exists is false before write and true after" =
  with_store (fun _ t ->
      let o = blob "x" in
      let h = Hash.of_contents (Objects.serialize o) in
      let before = Store.exists t h in
      ignore (Or_error.ok_exn (Store.write t o) : Hash.t);
      (not before) && Store.exists t h)

let%test "exists is false in an empty store" =
  with_store (fun _ t -> not (Store.exists t (Hash.of_contents "anything")))

let%test "writing the same object twice gives the same hash and one file" =
  with_store (fun dir t ->
      let h1 = Or_error.ok_exn (Store.write t (blob "dup")) in
      let h2 = Or_error.ok_exn (Store.write t (blob "dup")) in
      Hash.equal h1 h2 && List.length (Sys_unix.ls_dir dir) = 1)

let%test "different objects get different hashes and are both readable" =
  with_store (fun _ t ->
      let h1 = Or_error.ok_exn (Store.write t (blob "one")) in
      let h2 = Or_error.ok_exn (Store.write t (blob "two")) in
      (not (Hash.equal h1 h2))
      && Objects.equal (Or_error.ok_exn (Store.read t h1)) (blob "one")
      && Objects.equal (Or_error.ok_exn (Store.read t h2)) (blob "two"))

let%test "same body as blob and tree are stored separately" =
  with_store (fun dir t ->
      let body = "((children()))" in
      let h_blob = Or_error.ok_exn (Store.write t (blob body)) in
      let h_tree = Or_error.ok_exn (Store.write t (obj ("tree\000" ^ body))) in
      (not (Hash.equal h_blob h_tree))
      && List.length (Sys_unix.ls_dir dir) = 2)

let%test "read of a missing hash is an error" =
  with_store (fun _ t ->
      Result.is_error (Store.read t (Hash.of_contents "missing")))

let%test "read of a corrupted object file is an error" =
  with_store (fun dir t ->
      let h = Hash.of_string "corrupt" in
      Out_channel.write_all (Filename.concat dir (Hash.to_string h))
        ~data:"no header here";
      Result.is_error (Store.read t h))

let%test "write skips an object whose file already exists" =
  with_store (fun dir t ->
      let o = blob "keep" in
      let h = Hash.of_contents (Objects.serialize o) in
      let path = Filename.concat dir (Hash.to_string h) in
      Out_channel.write_all path ~data:"sentinel";
      let h' = Or_error.ok_exn (Store.write t o) in
      Hash.equal h h' && String.equal (In_channel.read_all path) "sentinel")

let%test "write into a missing objects directory is an error" =
  with_store (fun dir _ ->
      let missing = Filename.concat dir "does-not-exist" in
      let t = Store.create missing in
      Result.is_error (Store.write t (blob "x")))
