type t =
  | Blob of Blob.t
  | Tree of Tree.t
  | Commit of Commit.t

let seralize (obj : t) : string =
  match obj with
  | Blob blob -> "blob\000" ^ Blob.seralize blob
  | Tree tree -> "tree\000" ^ Tree.seralize tree
  | Commit commit -> "commit\000" ^ Commit.seralize commit

let deseralize (contents : string) : t =

  let idx = match String.index_opt contents '\000' with
    | Some idx -> idx
    | None -> failwith "invalid contents" in
  
  let contents_type = String.sub contents 0 idx in
  let object_contents = String.sub contents (idx + 1) ((String.length contents) - idx -1) in
  match contents_type with 
    | "blob" -> Blob (Blob.deseralize object_contents)
    | "tree" -> Tree (Tree.deseralize object_contents)
    | "commit" -> Commit (Commit.deseralize object_contents)
    | _ -> failwith "invalid contents type"

  
