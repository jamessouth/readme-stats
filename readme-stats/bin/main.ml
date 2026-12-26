open Lwt.Syntax

let api_base = "https://" ^ "github.com"

(* Helper to perform GitHub GET requests and return (status_code, body_string) *)
let github_get_raw token url =
  let headers =
    Cohttp.Header.of_list
      [
        ("Authorization", "Bearer " ^ token);
        ("User-Agent", "ocaml-lang-stats-action");
        ("Accept", "application/vnd.github+json");
      ]
  in
  let* resp, body = Cohttp_lwt_unix.Client.get ~headers (Uri.of_string url) in
  let status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
  let* body_str = Cohttp_lwt.Body.to_string body in
  Lwt.return (status, body_str)

let github_get_json token url =
  let* status, body_str = github_get_raw token url in
  if status >= 200 && status < 300 then
    Lwt.return (Yojson.Basic.from_string body_str)
  else
    Lwt.fail_with
      (Printf.sprintf "GitHub API error (%d) on %s: %s" status url body_str)

(* Check if token is a PAT (can access /user) vs default GITHUB_TOKEN *)
let is_user_token token =
  let* status, _ = github_get_raw token (api_base ^ "/user") in
  Lwt.return (status >= 200 && status < 300)

(* Generic paginated fetcher for repository full_names (filtering out forks) *)
let fetch_paginated_repos token base_url =
  let sep = if String.contains base_url '?' then "&" else "?" in
  let rec loop page acc =
    let url = Printf.sprintf "%s%sper_page=100&page=%d" base_url sep page in
    let* json = github_get_json token url in
    match json with
    | `List [] -> Lwt.return acc
    | `List items ->
        let open Yojson.Basic.Util in
        let repo_names =
          items
          |> List.filter (fun repo -> not (repo |> member "fork" |> to_bool))
          |> List.map (fun repo -> repo |> member "full_name" |> to_string)
        in
        loop (page + 1) (acc @ repo_names)
    | _ -> Lwt.fail_with ("Unexpected JSON format from " ^ url)
  in
  loop 1 []

(* Fetch public org logins for a user (used when falling back to GITHUB_TOKEN) *)
let fetch_user_orgs token user =
  let url = Printf.sprintf "%s/users/%s/orgs" api_base user in
  let* json = github_get_json token url in
  match json with
  | `List items ->
      let open Yojson.Basic.Util in
      Lwt.return (List.map (fun org -> org |> member "login" |> to_string) items)
  | _ -> Lwt.return []

(* Discover all target repos based on token capabilities and include_orgs flag *)
let discover_repos token user include_orgs =
  let* has_pat = is_user_token token in
  if has_pat then
    let affiliation =
      if include_orgs then "owner,organization_member" else "owner"
    in
    let url =
      Printf.sprintf "%s/user/repos?affiliation=%s" api_base affiliation
    in
    fetch_paginated_repos token url
  else
    let user_url = Printf.sprintf "%s/users/%s/repos" api_base user in
    let* user_repos = fetch_paginated_repos token user_url in
    if not include_orgs then Lwt.return user_repos
    else
      let* orgs = fetch_user_orgs token user in
      let* org_repos_lists =
        Lwt_list.map_p
          (fun org ->
            let org_url = Printf.sprintf "%s/orgs/%s/repos" api_base org in
            fetch_paginated_repos token org_url)
          orgs
      in
      let all = user_repos @ List.flatten org_repos_lists in
      Lwt.return (List.sort_uniq String.compare all)

(* Fetch language byte counts for a single repo, skipping ignored languages *)
let aggregate_repo_langs token ignore_set tbl full_name =
  let url = Printf.sprintf "%s/repos/%s/languages" api_base full_name in
  let* json = github_get_json token url in
  let open Yojson.Basic.Util in
  (match json with
  | `Assoc langs ->
      List.iter
        (fun (lang, bytes_json) ->
          let key = String.lowercase_ascii lang in
          if not (List.mem key ignore_set) then (
            let bytes = to_int bytes_json in
            let current = Option.value (Hashtbl.find_opt tbl lang) ~default:0 in
            Hashtbl.replace tbl lang (current + bytes)))
        langs
  | _ -> ());
  Lwt.return_unit

let calc_pct bytes total =
  if total = 0 then 0.0
  else
    Float.round (float_of_int bytes /. float_of_int total *. 10000.0) /. 100.0

(* Build final JSON with top N, forced-other, and detailed "Other" breakdown *)
let build_summary tbl top_n force_other_set total_repos =
  let all_langs = Hashtbl.to_seq tbl |> List.of_seq in
  let total_bytes = List.fold_left (fun acc (_, b) -> acc + b) 0 all_langs in

  (* Separate languages forced straight to "Other" from candidates for Top N *)
  let forced_other, candidates =
    List.partition
      (fun (lang, _) -> List.mem (String.lowercase_ascii lang) force_other_set)
      all_langs
  in
  let sorted_candidates =
    List.sort (fun (_, a) (_, b) -> compare b a) candidates
  in

  let rec split n lst top_acc overflow_acc =
    match lst with
    | [] -> (List.rev top_acc, overflow_acc)
    | item :: rest when n > 0 -> split (n - 1) rest (item :: top_acc) overflow_acc
    | item :: rest -> split 0 rest top_acc (item :: overflow_acc)
  in
  let top_langs, overflow_langs = split top_n sorted_candidates [] [] in

  (* Combine overflow + forced-other, sorted descending by bytes *)
  let all_other =
    overflow_langs @ forced_other
    |> List.sort (fun (_, a) (_, b) -> compare b a)
  in
  let other_bytes = List.fold_left (fun acc (_, b) -> acc + b) 0 all_other in

  let top_json =
    List.map
      (fun (lang, bytes) ->
        `Assoc
          [
            ("language", `String lang);
            ("bytes", `Int bytes);
            ("percentage", `Float (calc_pct bytes total_bytes));
          ])
      top_langs
  in

  let final_json =
    if other_bytes > 0 then
      let breakdown_json =
        List.map
          (fun (lang, bytes) ->
            `Assoc
              [
                ("language", `String lang);
                ("bytes", `Int bytes);
                ("percentage", `Float (calc_pct bytes total_bytes));
              ])
          all_other
      in
      let other_entry =
        `Assoc
          [
            ("language", `String "Other");
            ("bytes", `Int other_bytes);
            ("percentage", `Float (calc_pct other_bytes total_bytes));
            ("breakdown", `List breakdown_json);
          ]
      in
      top_json @ [ other_entry ]
    else top_json
  in

  `Assoc
    [
      ("total_repos_scanned", `Int total_repos);
      ("total_bytes", `Int total_bytes);
      ("languages", `List final_json);
    ]

(* Parse comma-separated CLI strings into lowercase lists *)
let parse_csv_list str =
  if String.trim str = "" then []
  else
    String.split_on_char ',' str
    |> List.map (fun s -> s |> String.trim |> String.lowercase_ascii)
    |> List.filter (fun s -> s <> "")

let main () =
  if Array.length Sys.argv < 7 then (
    prerr_endline
      "Usage: lang_stats <user> <token> <top_n> <include_orgs:true|false> <straight_to_other_csv> <ignore_csv>";
    exit 1);
  let user = Sys.argv.(1) in
  let token = Sys.argv.(2) in
  let top_n = int_of_string Sys.argv.(3) in
  let include_orgs = bool_of_string (String.lowercase_ascii Sys.argv.(4)) in
  let force_other_set = parse_csv_list Sys.argv.(5) in
  let ignore_set = parse_csv_list Sys.argv.(6) in

  let* repos = discover_repos token user include_orgs in
  let tbl = Hashtbl.create 32 in
  let* () = Lwt_list.iter_p (aggregate_repo_langs token ignore_set tbl) repos in
  let summary = build_summary tbl top_n force_other_set (List.length repos) in
  print_endline (Yojson.Basic.pretty_to_string summary);
  Lwt.return_unit

let () = Lwt_main.run (main ())
