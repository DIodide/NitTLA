module NitHash = Hash
open Core
module Hash = NitHash

type t = { objects_dir : string }

let create (objects_dir : string) : t = { objects_dir }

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
