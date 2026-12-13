open Core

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
