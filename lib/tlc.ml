open Core

let export dir (target : History.t) =
  let write file data =
    Out_channel.write_all (Filename.concat dir file) ~data
  in
  let names =
    List.dedup_and_sort ~compare:String.compare
      ("main" :: target.head :: Map.keys target.refs)
    |> List.mapi ~f:(fun i name -> (name, sprintf "b%d" i))
    |> String.Map.of_alist_exn
  in
  let symbol name = sprintf "%S" (Map.find_exn names name) in
  let join = String.concat ~sep:", " in
  let refs =
    match Map.to_alist target.refs with
    | [] -> "[b \\in {} |-> 0]"
    | xs ->
        List.map xs ~f:(fun (b, id) -> sprintf "(%s :> %d)" (symbol b) id)
        |> String.concat ~sep:" @@ "
  in
  let parents =
    Map.data target.parents
    |> List.map ~f:(fun ps ->
           sprintf "{%s}" (join (List.map ps ~f:Int.to_string)))
    |> join
  in
  write "NitMVP.tla" Specs.nit;
  write "Witness.tla" Specs.witness;
  write "Target.tla"
    (sprintf
       {|---- MODULE Target ----
EXTENDS TLC
TargetHead == %s
TargetRefs == %s
TargetParents == <<%s>>
====
|}
       (symbol target.head) refs parents);
  write "Witness.cfg"
    (sprintf
       {|CONSTANTS
 MaxCommits = %d
 BranchNames = {%s}
 Initial = %s
INIT WitnessInit
NEXT WitnessNext
INVARIANT NotReached
CHECK_DEADLOCK FALSE
|}
       (Map.length target.parents)
       (join (List.map (Map.keys names) ~f:symbol))
       (symbol "main"));
  Map.to_alist names |> List.map ~f:Tuple2.swap |> String.Map.of_alist_exn

let trace names file =
  let open Yojson.Basic.Util in
  let name b = Map.find_exn names b in
  let state row =
    let s = index 1 row in
    let ids = member "ids" s |> to_list |> List.map ~f:to_int in
    let head = member "head" s |> to_string |> name in
    let refs =
      match member "refs" s with
      | `List [] -> String.Map.empty
      | obj ->
          to_assoc obj
          |> List.map ~f:(fun (b, i) -> (name b, to_int i))
          |> String.Map.of_alist_exn
    in
    let parents =
      List.take (member "parents" s |> to_list) (List.length ids)
      |> List.mapi ~f:(fun i ps ->
             ( i + 1,
               List.map (to_list ps) ~f:to_int |> List.sort ~compare:Int.compare
             ))
      |> Int.Map.of_alist_exn
    in
    ({ History.head; refs; parents }, ids)
  in
  Yojson.Basic.from_file file
  |> member "counterexample" |> member "state" |> to_list |> List.map ~f:state

let search dir target =
  let names = export dir target in
  let jar =
    Option.value (Sys.getenv "TLA_JAR") ~default:".tools/tla2tools.jar"
  in
  if not (Sys_unix.file_exists_exn jar) then
    failwith "missing TLC jar (run make setup or set TLA_JAR)";
  let jar =
    if Filename.is_relative jar then Filename.concat (Sys_unix.getcwd ()) jar
    else jar
  in
  let cmd =
    sprintf
      "cd %s && java -Xmx512m -cp %s tlc2.TLC -workers 1 -noGenerateSpecTE \
       -dumpTrace json trace.json Witness > tlc.log 2>&1"
      (Filename.quote dir) (Filename.quote jar)
  in
  let status = Core_unix.system cmd in
  let log = In_channel.read_all (Filename.concat dir "tlc.log") in
  match status with
  | Ok ()
    when String.is_substring log ~substring:"Model checking completed. No error"
    ->
      None
  | Error (`Exit_non_zero 12)
    when String.is_substring log ~substring:"Invariant NotReached is violated"
    ->
      Some (trace names (Filename.concat dir "trace.json"))
  | _ -> failwith ("inconclusive TLC run:\n" ^ log)
