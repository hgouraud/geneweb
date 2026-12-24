open Alcotest
module Driver = Geneweb_db.Driver

(* The patches of a base are kept in memory between two openings: each test
   opens it several times in this process, as a worker of gwd does. *)

let ip i = Driver.Iper.of_string (string_of_int i)
let ifam i = Driver.Ifam.of_string (string_of_int i)
let with_base name k = Base_index_test.with_base name 4096 (fun _ -> k name)

let occupation base i =
  Driver.sou base (Driver.get_occupation (Driver.poi base (ip i)))

let edit base i s =
  let p = Driver.gen_person_of_person (Driver.poi base (ip i)) in
  Driver.patch_person base (ip i)
    { p with occupation = Driver.insert_string base s }

let commit_edit name i s =
  Driver.with_database name (fun base ->
      edit base i s;
      Driver.commit_patches base)

let check_occupation msg name i s =
  Driver.with_database name (fun base ->
      (check string) msg s (occupation base i))

let own_commits () =
  with_base "patches_own" @@ fun name ->
  commit_edit name 0 "baker";
  check_occupation "first commit" name 0 "baker";
  commit_edit name 1 "miller";
  commit_edit name 0 "weaver";
  check_occupation "last commit" name 0 "weaver";
  check_occupation "commit of another person" name 1 "miller"

let read_all f = In_channel.with_open_bin f In_channel.input_all

let other_process () =
  with_base "patches_other" @@ fun name ->
  let file = Filename.concat name "patches" in
  commit_edit name 0 "baker";
  let baker = read_all file in
  commit_edit name 0 "weaver";
  check_occupation "before" name 0 "weaver";
  (* As a commit of another process: a new file takes the place. *)
  let tmp = Filename.concat name "1patches" in
  Out_channel.with_open_bin tmp (fun oc -> output_string oc baker);
  Sys.remove file;
  Sys.rename tmp file;
  check_occupation "patches replaced" name 0 "baker";
  Sys.remove file;
  check_occupation "patches removed" name 0 "laboureur"

let dropped_edit () =
  with_base "patches_dropped" @@ fun name ->
  commit_edit name 0 "baker";
  let found base = Driver.persons_of_name base "Zebulon Dupont" <> [] in
  Driver.with_database name (fun base ->
      let p = Driver.gen_person_of_person (Driver.poi base (ip 0)) in
      Driver.patch_person base (ip 0)
        {
          p with
          first_name = Driver.insert_string base "Zebulon";
          surname = Driver.insert_string base "Dupont";
        };
      (check bool) "found by the request itself" true (found base));
  Driver.with_database name (fun base ->
      (check bool) "name not kept" false (found base);
      (check string) "person not kept" "Jean"
        (Driver.sou base (Driver.get_first_name (Driver.poi base (ip 0))));
      (check bool) "string not kept" true
        (Driver.find_string base "Zebulon" = None);
      (check string) "commit kept" "baker" (occupation base 0))

(* [CheckItem] sorts the arrays of the records it reads. *)
let sorted_in_place () =
  with_base "patches_sorted" @@ fun name ->
  let families base =
    Array.map Driver.Ifam.to_string (Driver.get_family (Driver.poi base (ip 2)))
  in
  let children base =
    Array.map Driver.Iper.to_string
      (Driver.get_children (Driver.foi base (ifam 1)))
  in
  Driver.with_database name (fun base ->
      Driver.patch_union base (ip 2) { family = [| ifam 1; ifam 0 |] };
      Driver.patch_descend base (ifam 1) { children = [| ip 4; ip 6 |] };
      Driver.commit_patches base);
  Driver.with_database name (fun base ->
      let a = Driver.get_family (Driver.poi base (ip 2)) in
      a.(0) <- ifam 0;
      a.(1) <- ifam 1;
      let a = Driver.get_children (Driver.foi base (ifam 1)) in
      a.(0) <- ip 6;
      a.(1) <- ip 4);
  Driver.with_database name (fun base ->
      (check (array string)) "families" [| "1"; "0" |] (families base);
      (check (array string)) "children" [| "4"; "6" |] (children base))

let v =
  [
    ( "patches",
      [
        test_case "Commits of the same process" `Quick own_commits;
        test_case "Commit of another process" `Quick other_process;
        test_case "Edit without commit" `Quick dropped_edit;
        test_case "Arrays sorted by a reader" `Quick sorted_in_place;
      ] );
  ]
