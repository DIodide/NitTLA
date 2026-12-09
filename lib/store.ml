module NitHash = Hash
open Core
module Hash = NitHash
type t = {
  objects_dir : string;
}


let object_path (t : t) (obj_hash : Hash.t) : string =
  Filename.concat t.objects_dir (Hash.to_string obj_hash)
let exists (t : t) (obj_hash: Hash.t) : bool =
  Sys_unix.file_exists_exn (object_path t obj_hash)


let write (t : t) (obj : Objects.t) : Hash.t =
  let contents = Objects.seralize obj in
  let obj_hash = Hash.of_contents contents in


 (match exists t obj_hash with
  | true -> ()
  | false -> Out_channel.write_all (object_path t obj_hash) ~data:contents);

  obj_hash



let read (t : t) (obj_hash : Hash.t) : Objects.t =
  if not (exists t (obj_hash)) then
    failwith "filename does not exist"
  else
  let contents = In_channel.read_all (object_path t obj_hash) in
  
  Objects.deseralize contents
  


