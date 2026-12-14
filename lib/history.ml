module H = Hash
open Core

type t = {
  head : string;
  refs : int String.Map.t;
  parents : int list Int.Map.t;
}
[@@deriving equal, sexp_of]

let read ~ids root =
  let dir = Filename.concat root Repo.dir_name in
  let refs = Refs.create dir in
  let objects = Filename.concat dir "objects" in
  if not (Sys_unix.is_directory_exn objects) then
    failwith "missing .nit/objects";
  let head =
    match
      In_channel.read_all (Filename.concat dir "HEAD")
      |> String.chop_prefix ~prefix:"ref: "
    with
    | Some name -> name
    | None -> failwith "invalid HEAD"
  in
  let check_name name =
    if
      (not (Refs.valid_branch_name name))
      || String.exists name ~f:Char.is_whitespace
    then failwithf "invalid branch %S" name ()
  in
  check_name head;
  let parents = ref Int.Map.empty in
  (* Abbreviate hashes in error messages, like git's short hashes. *)
  let short key =
    if String.length key <= 7 then key else String.prefix key 7 ^ "..."
  in
  let rec visit hash =
    let key = H.to_string hash in
    if String.length key <> 40 || not (String.for_all key ~f:Char.is_hex_digit)
    then failwithf "invalid hash %S" (short key) ();
    let id =
      Hashtbl.find_or_add ids key ~default:(fun () -> 1 + Hashtbl.length ids)
    in
    if not (Map.mem !parents id) then (
      let bytes = In_channel.read_all (Filename.concat objects key) in
      if not (H.equal hash (H.of_contents bytes)) then
        failwithf "hash mismatch: %s" (short key) ();
      let commit =
        match Or_error.ok_exn (Objects.deserialize bytes) with
        | Commit c -> c
        | _ -> failwithf "expected commit: %s" (short key) ()
      in
      let ps =
        List.map (Commit.parents commit) ~f:visit
        |> List.sort ~compare:Int.compare
      in
      if List.contains_dup ps ~compare:Int.compare then
        failwith "duplicate parent";
      parents := Map.add_exn !parents ~key:id ~data:ps);
    id
  in
  let refs =
    Refs.list_branches refs
    |> List.sort ~compare:String.compare
    |> List.map ~f:(fun b ->
           check_name b;
           (b, visit (Option.value_exn (Refs.get_branch_tip refs b))))
    |> String.Map.of_alist_exn
  in
  { head; refs; parents = !parents }

let extract root = read ~ids:(String.Table.create ()) root
