module NitHash = Hash
open Core
open Sys_unix
module Hash = NitHash
type t = {
  objects_dir : string;
}

let create (objects_dir : string) : t =
  {objects_dir}


let exists (t : t) (obj_filename: string) : bool =
  Sys_unix.file_exists_exn (Filename.concat t.objects_dir obj_filename)
let write (t : t) (obj : Objects.t) : Hash.t =
  let contents = Objects.seralize obj in
  let hash = Hash.of_contents contents in

  let obj_filename = Hash.to_string hash in

 (match exists t obj_filename with
  | true -> ()
  | false -> Out_channel.write_all (Filename.concat t.objects_dir obj_filename) ~data:contents);

  hash



let read (t : t) (obj_filename : string) : Objects.t =
  if not (exists t (obj_filename)) then
    failwith "filename does not exist"
  else
  let contents = In_channel.read_all (Filename.concat t.objects_dir obj_filename) in
  
  Objects.deseralize contents
  


