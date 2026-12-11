(* history_rebuild : reconstitue les lignes du fichier [history] d'une base
   GeneWeb, sur un intervalle de temps, à partir des enregistrements
   GnHd0003 de history_d.

   Usage :
     find <base>.gwb/history_d -type f -newermt "<de>" -not -path '*/_deleted/*' \
       | history_rebuild "<de>" "<à>" > reconstitues.txt

   Les dates sont au format de history : "AAAA-MM-JJ HH:MM:SS". Les bornes
   sont exclues. Les fichiers à lire arrivent sur l'entrée standard : un
   fichier contenant un enregistrement de l'intervalle a forcément été
   modifié après <de>, et on le lit en entier pour avoir l'état précédent.

   Sortie standard : les lignes à insérer, triées par date.
   Erreur standard : le détail de chaque action (fichiers concernés), pour
   contrôle, et les avertissements. *)

open Def
module Driver = Geneweb_db.Driver

(* Même structure que dans historyDiff.ml : Marshal ne regarde que la forme
   des valeurs, pas le nom des types. *)
type person_ref = {
  r_fn : string;
  r_sn : string;
  r_oc : int;
  r_ip : Driver.iper;
}
[@@warning "-69"]

type stored_record = {
  s_date : Adef.safe_string;
  s_wizard : Adef.safe_string;
  s_p : (unit, person_ref, string) gen_person;
  s_f : (person_ref, unit, string) gen_family list;
  s_c : person_ref array list;
  s_s : person_ref list;
}
[@@warning "-69"]

let marker = Marshal.to_bytes "GnHd0003" []
let marker_0002 = Marshal.to_bytes "GnHd0002" []

let input_marshaled ic =
  let header = Bytes.create Marshal.header_size in
  really_input ic header 0 Marshal.header_size;
  let size = Marshal.data_size header 0 in
  let b = Bytes.create (Marshal.header_size + size) in
  Bytes.blit header 0 b 0 Marshal.header_size;
  really_input ic b Marshal.header_size size;
  b

(* Les enregistrements d'un fichier, du plus ancien au plus récent ; None
   pour un enregistrement d'un format antérieur (non décodé ici). *)
let read_file path =
  In_channel.with_open_bin path (fun ic ->
      let rec loop acc =
        match input_marshaled ic with
        | exception End_of_file -> List.rev acc
        | b when Bytes.equal b marker ->
            let r : stored_record = Marshal.from_bytes (input_marshaled ic) 0 in
            loop (Some r :: acc)
        | b when Bytes.equal b marker_0002 ->
            ignore (input_marshaled ic);
            loop (None :: acc)
        | _ -> loop (None :: acc)
      in
      loop [])

let date r = (r.s_date :> string)

(* conf.user est enregistré échappé (Util.escape_html) ; history l'a en
   clair. *)
let unescape s =
  List.fold_left
    (fun s (a, b) -> Str.global_replace (Str.regexp_string a) b s)
    s
    [
      ("&lt;", "<"); ("&gt;", ">"); ("&quot;", "\""); ("&#39;", "'");
      ("&apos;", "'"); ("&amp;", "&");
    ]

let wizard r = unescape (r.s_wizard :> string)

(* À la création du fichier, record_diff écrit d'abord l'état « avant »
   (make_gen_record ~first:true), daté de la même minute avec les secondes à
   00, puis l'état « après ». Cet état « avant » ne correspond à aucune
   ligne de history : il sert seulement de point de comparaison. *)
let before_image = function
  | Some a :: Some b :: _ ->
      let da = date a and db = date b in
      String.length da = 19
      && String.length db = 19
      && String.sub da 17 2 = "00"
      && String.sub da 0 16 = String.sub db 0 16
      && a.s_wizard = b.s_wizard
  | _ -> false

(* Clé telle qu'écrite dans history : à vérifier sur une ligne existante. *)
let key r = Printf.sprintf "%s.%d %s" r.s_p.first_name r.s_p.occ r.s_p.surname

let () =
  if Array.length Sys.argv <> 3 then (
    prerr_endline "usage: history_rebuild \"<de>\" \"<à>\" < liste_de_fichiers";
    exit 2);
  let lo = Sys.argv.(1) and hi = Sys.argv.(2) in
  let in_window r = date r > lo && date r < hi in
  (* (date, magicien) -> [(fichier, précédent, courant)] *)
  let groups = Hashtbl.create 97 in
  let old_format = ref 0 in
  let rec scan name prev = function
    | [] -> ()
    | None :: rest ->
        incr old_format;
        scan name None rest
    | Some r :: rest ->
        if in_window r then
          Hashtbl.replace groups (date r, wizard r)
            ((name, prev, r)
            :: Option.value ~default:[]
                 (Hashtbl.find_opt groups (date r, wizard r)));
        scan name (Some r) rest
  in
  (try
     while true do
       let path = input_line stdin in
       let name = Filename.basename path in
       match read_file path with
       | recs -> (
           if before_image recs then
             match recs with
             | Some o :: rest -> scan name (Some o) rest
             | _ -> assert false
           else scan name None recs)
       | exception e ->
           Printf.eprintf "! %s illisible : %s\n" path (Printexc.to_string e)
     done
   with End_of_file -> ());
  if !old_format > 0 then
    Printf.eprintf
      "! %d enregistrement(s) d'un format antérieur à GnHd0003 ignoré(s)\n"
      !old_format;
  let fam_changed (_, prev, cur) =
    match prev with
    | Some p -> p.s_f <> cur.s_f || p.s_c <> cur.s_c
    | None -> false
  in
  let lines =
    Hashtbl.fold
      (fun (d, w) group acc ->
        let action, (_, _, r) =
          match List.filter fam_changed group with
          | _ :: _ as fam ->
              let main =
                match List.find_opt (fun (_, _, c) -> c.s_p.sex = Male) fam with
                | Some x -> x
                | None -> List.hd fam
              in
              let added =
                List.exists
                  (fun (_, p, c) ->
                    match p with
                    | Some p -> List.length p.s_f < List.length c.s_f
                    | None -> false)
                  fam
              in
              ((if added then "af" else "mf"), main)
          | [] -> (
              match group with
              | [ ((_, None, _) as x) ] -> ("ap", x)
              | x :: _ -> ("mp", x)
              | [] -> assert false)
        in
        Printf.eprintf "%s [%s] %s %s  <- %s\n" d w action (key r)
          (String.concat ", " (List.map (fun (n, _, _) -> n) group));
        (d, Printf.sprintf "%s [%s] %s %s" d w action (key r)) :: acc)
      groups []
  in
  List.iter
    (fun (_, l) -> print_endline l)
    (List.stable_sort (fun (a, _) (b, _) -> compare a b) lines)
