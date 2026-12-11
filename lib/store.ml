module NitHash = Hash
open Core
module Hash = NitHash

type t = { objects_dir : string }

let create (objects_dir: string): t = 
  {objects_dir}

let object_path (t : t) (obj_hash : Hash.t) : string =
  Filename.concat t.objects_dir (Hash.to_string obj_hash)

let exists (t : t) (obj_hash : Hash.t) : bool =
  Sys_unix.file_exists_exn (object_path t obj_hash)

let write (t : t) (obj : Objects.t) : Hash.t Or_error.t =
  let contents = Objects.serialize obj in
  let obj_hash = Hash.of_contents contents in
  let open Or_error.Let_syntax in
  let%map () =
    if exists t obj_hash then Ok ()
    else
      Or_error.try_with (fun () ->
          Out_channel.write_all (object_path t obj_hash) ~data:contents)
  in
  obj_hash

let read (t : t) (obj_hash : Hash.t) : Objects.t Or_error.t =
  let open Or_error.Let_syntax in
  let%bind contents =
    match exists t obj_hash with
    | false ->
        Or_error.error_s [%message "object not found" (obj_hash : Hash.t)]
    | true ->
        Or_error.try_with (fun () ->
            In_channel.read_all (object_path t obj_hash))
  in
  Objects.deserialize contents

(* Testing *)

(* Each test gets its own fresh objects directory, removed afterwards. *)
let with_store (f : t -> bool) : bool =
  let dir =
    Core_unix.mkdtemp (Filename.concat Filename.temp_dir_name "nit-store")
  in
  Exn.protect
    ~f:(fun () -> f { objects_dir = dir })
    ~finally:(fun () ->
      List.iter (Sys_unix.ls_dir dir) ~f:(fun name ->
          Sys_unix.remove (Filename.concat dir name));
      Core_unix.rmdir dir)

(* Objects.t is abstract here, so fixtures are built by deserializing. *)
let obj (contents : string) : Objects.t =
  Or_error.ok_exn (Objects.deserialize contents)

let blob s = obj ("blob\000" ^ s)
let sample_tree =
  obj "tree\000((children(((mode File)(name a.txt)(hash 1)))))"
let sample_commit = obj "commit\000((tree abc)(parents(p1))(message hi))"

let round_trips (t : t) (o : Objects.t) : bool =
  match read t (Or_error.ok_exn (write t o)) with
  | Ok o' -> Objects.equal o o'
  | Error _ -> false

let%test "round_trip blob" =
  with_store (fun t -> round_trips t (blob "hello\n"))
let%test "round_trip empty blob" = with_store (fun t -> round_trips t (blob ""))

let%test "round_trip blob with nul and high bytes" =
  with_store (fun t -> round_trips t (blob "a\000b\255\n"))

let%test "round_trip tree" = with_store (fun t -> round_trips t sample_tree)
let%test "round_trip commit" = with_store (fun t -> round_trips t sample_commit)

let%test "write returns the hash of the serialized object" =
  with_store (fun t ->
      let o = blob "hash me" in
      Hash.equal
        (Or_error.ok_exn (write t o))
        (Hash.of_contents (Objects.serialize o)))

let%test "object file is named by hash and holds the serialized bytes" =
  with_store (fun t ->
      let o = sample_commit in
      let h = Or_error.ok_exn (write t o) in
      let path = Filename.concat t.objects_dir (Hash.to_string h) in
      String.equal
        (In_channel.read_all path)
        (Objects.serialize o))

let%test "exists is false before write and true after" =
  with_store (fun t ->
      let o = blob "x" in
      let h = Hash.of_contents (Objects.serialize o) in
      let before = exists t h in
      ignore (Or_error.ok_exn (write t o) : Hash.t);
      (not before) && exists t h)

let%test "exists is false in an empty store" =
  with_store (fun t -> not (exists t (Hash.of_contents "anything")))

let%test "writing the same object twice gives the same hash and one file" =
  with_store (fun t ->
      let h1 = Or_error.ok_exn (write t (blob "dup")) in
      let h2 = Or_error.ok_exn (write t (blob "dup")) in
      Hash.equal h1 h2 && List.length (Sys_unix.ls_dir t.objects_dir) = 1)

let%test "different objects get different hashes and are both readable" =
  with_store (fun t ->
      let h1 = Or_error.ok_exn (write t (blob "one")) in
      let h2 = Or_error.ok_exn (write t (blob "two")) in
      (not (Hash.equal h1 h2))
      && Objects.equal (Or_error.ok_exn (read t h1)) (blob "one")
      && Objects.equal (Or_error.ok_exn (read t h2)) (blob "two"))

let%test "same body as blob and tree are stored separately" =
  with_store (fun t ->
      let body = "((children()))" in
      let h_blob = Or_error.ok_exn (write t (blob body)) in
      let h_tree = Or_error.ok_exn (write t (obj ("tree\000" ^ body))) in
      (not (Hash.equal h_blob h_tree))
      && List.length (Sys_unix.ls_dir t.objects_dir) = 2)

let%test "read of a missing hash is an error" =
  with_store (fun t -> Result.is_error (read t (Hash.of_contents "missing")))

let%test "read of a corrupted object file is an error" =
  with_store (fun t ->
      let h = Hash.of_string "corrupt" in
      Out_channel.write_all (object_path t h) ~data:"no header here";
      Result.is_error (read t h))

let%test "write skips an object whose file already exists" =
  with_store (fun t ->
      let o = blob "keep" in
      let h = Hash.of_contents (Objects.serialize o) in
      Out_channel.write_all (object_path t h) ~data:"sentinel";
      let h' = Or_error.ok_exn (write t o) in
      Hash.equal h h'
      && String.equal (In_channel.read_all (object_path t h)) "sentinel")

let%test "write into a missing objects directory is an error" =
  with_store (fun t ->
      let missing = Filename.concat t.objects_dir "does-not-exist" in
      let t = { objects_dir = missing } in
      Result.is_error (write t (blob "x")))
