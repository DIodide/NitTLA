module H = Hash
open Core

type action =
  | Commit of string
  | Branch of string
  | Switch of string
  | Merge of string

let command = function
  | Commit m -> "commit -m " ^ Filename.quote m
  | Branch b -> "branch " ^ Filename.quote b
  | Switch b -> "switch " ^ Filename.quote b
  | Merge b -> "merge " ^ Filename.quote b

let apply repo = function
  | Commit msg -> Repo.commit repo msg
  | Branch b -> Repo.branch repo b
  | Switch b -> Repo.switch repo b
  | Merge b -> Repo.merge repo b

let action (before : History.t) (after : History.t) =
  let head = after.head in
  let merge tip =
    Map.to_alist before.refs
    |> List.find_exn ~f:(fun (b, id) -> (not (String.equal b head)) && id = tip)
    |> fst
    |> fun b -> Merge b
  in
  if not (String.equal head before.head) then Switch head
  else if
    Map.length after.refs > Map.length before.refs
    && not (Map.is_empty before.refs)
  then
    Branch
      (List.find_exn (Map.keys after.refs) ~f:(fun b ->
           not (Map.mem before.refs b)))
  else
    let tip = Map.find_exn after.refs head in
    if Map.mem before.parents tip then merge tip
    else
      match Map.find_exn after.parents tip with
      | [ a; b ] -> merge (if a = Map.find_exn before.refs head then b else a)
      | _ -> Commit (sprintf "c%d" tip)

let relabel (state : History.t) ids =
  let id i = List.nth_exn ids (i - 1) in
  let parents =
    Map.to_alist state.parents
    |> List.map ~f:(fun (i, ps) ->
           (id i, List.map ps ~f:id |> List.sort ~compare:Int.compare))
    |> Int.Map.of_alist_exn
  in
  { state with parents; refs = Map.map state.refs ~f:id }

let replay root target trace =
  let repo = Repo.init root in
  let refs = Refs.create (Filename.concat root Repo.dir_name) in
  let ids = String.Table.create () in
  let initial, _ = List.hd_exn trace in
  let final, actions =
    List.fold (List.tl_exn trace) ~init:(initial, [])
      ~f:(fun (before, acc) (after, _) ->
        let a = action before after in
        apply repo a;
        if Map.length after.parents > Map.length before.parents then
          Option.iter (Refs.get_head_commit refs) ~f:(fun hash ->
              ignore
                (Hashtbl.find_or_add ids (H.to_string hash)
                   ~default:(fun () -> 1 + Hashtbl.length ids) : int));
        (after, a :: acc))
  in
  let actual = History.read ~ids root in
  if not (History.equal actual final) then
    raise_s
      [%message
        "history mismatch after replay"
          ~expected:(final : History.t)
          (actual : History.t)];
  let _, mapping = List.last_exn trace in
  if not (History.equal (relabel actual mapping) target) then
    failwith "witness misses target";
  List.rev actions

let run root =
  let target = History.extract root in
  let base = Filename.concat (Filename.concat root Repo.dir_name) "verify" in
  Core_unix.mkdir_p base;
  let dir = Core_unix.mkdtemp (Filename.concat base "run") in
  (* left on disk for inspection (tlc.log, trace.json, replay/); clean up manually *)
  eprintf "nit verify: working directory %s\n%!" dir;
  Tlc.search dir target
  |> Option.map ~f:(replay (Filename.concat dir "replay") target)

let%test "a tip moving to an existing descendant decodes as fast-forward" =
  let before : History.t =
    {
      head = "main";
      refs = String.Map.of_alist_exn [ ("main", 1); ("topic", 2) ];
      parents = Int.Map.of_alist_exn [ (1, []); (2, [ 1 ]) ];
    }
  in
  let after = { before with refs = Map.set before.refs ~key:"main" ~data:2 } in
  match action before after with Merge "topic" -> true | _ -> false
