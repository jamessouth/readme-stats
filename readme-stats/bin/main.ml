open Lwt.Syntax

let graphql_endpoint = "https://api.github.com/graphql"

(* Execute a GraphQL POST request and return parsed Yojson *)
let github_graphql token query variables =
  let headers =
    Cohttp.Header.of_list
      [
        ("Authorization", "Bearer " ^ token);
        ("User-Agent", "readme-stats");
        ("Content-Type", "application/json");
      ]
  in
  let payload =
    `Assoc [ ("query", `String query); ("variables", variables) ]
    |> Yojson.Basic.to_string
  in
  let body = Cohttp_lwt.Body.of_string payload in
  let* resp, resp_body =
    Cohttp_lwt_unix.Client.post ~headers ~body (Uri.of_string graphql_endpoint)
  in
  let status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
  let* body_str = Cohttp_lwt.Body.to_string resp_body in
  if status >= 200 && status < 300 then
    Lwt.return (Yojson.Basic.from_string body_str)
  else
    Lwt.fail_with
      (Printf.sprintf "GitHub GraphQL HTTP error (%d): %s" status body_str)

(* Check if token belongs to an authenticated user (PAT) vs GITHUB_TOKEN *)
let is_user_token token =
  let* json = github_graphql token "query { viewer { login } }" (`Assoc []) in
  let open Yojson.Basic.Util in
  match json |> member "data" |> member "viewer" with
  | `Assoc _ -> Lwt.return true
  | _ -> Lwt.return false

type filter_config = {
  include_orgs : bool;
  include_forks : bool;
  include_archived : bool;
  exclude_repos : string list; (* lowercase "owner/name" or "name" *)
  only_repos : string list; (* lowercase "owner/name" or "name"; empty = all *)
  ignore_langs : string list;
}

let repo_allowed cfg full_name =
  let lower_full = String.lowercase_ascii full_name in
  let short_name =
    match String.split_on_char '/' lower_full with
    | [ _; repo ] -> repo
    | _ -> lower_full
  in
  let matches_list lst = List.mem lower_full lst || List.mem short_name lst in
  let pass_only = cfg.only_repos = [] || matches_list cfg.only_repos in
  let pass_exclude = not (matches_list cfg.exclude_repos) in
  pass_only && pass_exclude

(* Shared GraphQL fragment for repository fields and language edges *)
let repo_connection_fields =
  {|
    pageInfo {
      hasNextPage
      endCursor
    }
    nodes {
      nameWithOwner
      isFork
      isArchived
      languages(first: 25, orderBy: { field: SIZE, direction: DESC }) {
        edges {
          size
          node {
            name
          }
        }
      }
    }
  |}

(* Paginate through a GraphQL repository connection and accumulate language bytes *)
let collect_repo_connection token cfg tbl seen_repos build_query base_vars
    extract_conn =
  let open Yojson.Basic.Util in
  let rec loop cursor =
    let cursor_json = match cursor with Some c -> `String c | None -> `Null in
    let vars = `Assoc (("cursor", cursor_json) :: base_vars) in
    let* json = github_graphql token (build_query ()) vars in
    let* () =
      match json |> member "errors" with
      | `List (err :: _) ->
          let msg = err |> member "message" |> to_string in
          Lwt.fail_with ("GraphQL error: " ^ msg)
      | _ -> Lwt.return_unit
    in
    let conn = extract_conn json in
    let nodes = conn |> member "nodes" |> to_list in
    List.iter
      (fun repo ->
        if repo <> `Null then
          let full_name = repo |> member "nameWithOwner" |> to_string in
          let is_fork = repo |> member "isFork" |> to_bool in
          let is_archived = repo |> member "isArchived" |> to_bool in
          let fork_ok = cfg.include_forks || not is_fork in
          let arch_ok = cfg.include_archived || not is_archived in
          if
            fork_ok && arch_ok && repo_allowed cfg full_name
            && not (Hashtbl.mem seen_repos full_name)
          then (
            Hashtbl.add seen_repos full_name ();
            let edges =
              repo |> member "languages" |> member "edges" |> to_list
            in
            List.iter
              (fun edge ->
                let size = edge |> member "size" |> to_int in
                let lang =
                  edge |> member "node" |> member "name" |> to_string
                in
                let key = String.lowercase_ascii lang in
                if not (List.mem key cfg.ignore_langs) then
                  let cur =
                    Option.value (Hashtbl.find_opt tbl lang) ~default:0
                  in
                  Hashtbl.replace tbl lang (cur + size))
              edges))
      nodes;
    let page_info = conn |> member "pageInfo" in
    let has_next = page_info |> member "hasNextPage" |> to_bool in
    if has_next then
      let next_cursor = page_info |> member "endCursor" |> to_string in
      loop (Some next_cursor)
    else Lwt.return_unit
  in
  loop None

(* Fetch public org logins when running under GITHUB_TOKEN *)
let fetch_public_orgs token user =
  let query =
    {|
      query($user: String!) {
        user(login: $user) {
          organizations(first: 100) {
            nodes {
              login
            }
          }
        }
      }
    |}
  in
  let* json = github_graphql token query (`Assoc [ ("user", `String user) ]) in
  let open Yojson.Basic.Util in
  match
    json |> member "data" |> member "user" |> member "organizations"
    |> member "nodes"
  with
  | `List nodes ->
      Lwt.return
        (nodes
        |> List.filter (fun n -> n <> `Null)
        |> List.map (fun n -> n |> member "login" |> to_string))
  | _ -> Lwt.return []

let scan_all_repos token user cfg tbl =
  let seen_repos = Hashtbl.create 64 in
  let* has_pat = is_user_token token in
  let affiliations =
    if cfg.include_orgs then "[OWNER, ORGANIZATION_MEMBER]" else "[OWNER]"
  in
  if has_pat then
    let build_query () =
      Printf.sprintf
        {|
          query($cursor: String) {
            viewer {
              repositories(first: 100, after: $cursor, ownerAffiliations: %s) {
                %s
              }
            }
          }
        |}
        affiliations repo_connection_fields
    in
    let extract json =
      Yojson.Basic.Util.(
        json |> member "data" |> member "viewer" |> member "repositories")
    in
    let* () =
      collect_repo_connection token cfg tbl seen_repos build_query [] extract
    in
    Lwt.return (Hashtbl.length seen_repos)
  else
    let build_user_query () =
      Printf.sprintf
        {|
          query($user: String!, $cursor: String) {
            user(login: $user) {
              repositories(first: 100, after: $cursor, ownerAffiliations: [OWNER]) {
                %s
              }
            }
          }
        |}
        repo_connection_fields
    in
    let extract_user json =
      Yojson.Basic.Util.(
        json |> member "data" |> member "user" |> member "repositories")
    in
    let* () =
      collect_repo_connection token cfg tbl seen_repos build_user_query
        [ ("user", `String user) ]
        extract_user
    in
    let* () =
      if not cfg.include_orgs then Lwt.return_unit
      else
        let* orgs = fetch_public_orgs token user in
        Lwt_list.iter_s
          (fun org ->
            let build_org_query () =
              Printf.sprintf
                {|
                  query($org: String!, $cursor: String) {
                    organization(login: $org) {
                      repositories(first: 100, after: $cursor) {
                        %s
                      }
                    }
                  }
                |}
                repo_connection_fields
            in
            let extract_org json =
              Yojson.Basic.Util.(
                json |> member "data" |> member "organization"
                |> member "repositories")
            in
            collect_repo_connection token cfg tbl seen_repos build_org_query
              [ ("org", `String org) ]
              extract_org)
          orgs
    in
    Lwt.return (Hashtbl.length seen_repos)

let calc_pct_json bytes total =
  if total = 0 then `Intlit "0"
  else
    let hundredths =
      Int.of_float
        (Float.round (float_of_int bytes /. float_of_int total *. 10000.0))
    in
    let whole = hundredths / 100 in
    let frac = hundredths mod 100 in
    let lit =
      if frac = 0 then string_of_int whole
      else if frac mod 10 = 0 then Printf.sprintf "%d.%d" whole (frac / 10)
      else Printf.sprintf "%d.%02d" whole frac
    in
    `Intlit lit

let format_int num =
  String.replace_all ~sub:"_" ~by:"," (Printf.sprintf "%#d" num)

let build_summary tbl top_n force_other_set total_repos =
  let all_langs = Hashtbl.to_seq tbl |> List.of_seq in
  let total_bytes = List.fold_left (fun acc (_, b) -> acc + b) 0 all_langs in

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
    | item :: rest when n > 0 ->
        split (n - 1) rest (item :: top_acc) overflow_acc
    | item :: rest -> split 0 rest top_acc (item :: overflow_acc)
  in
  let top_langs, overflow_langs = split top_n sorted_candidates [] [] in

  let all_other =
    overflow_langs @ forced_other
    |> List.sort (fun (_, a) (_, b) -> compare b a)
  in
  let other_bytes = List.fold_left (fun acc (_, b) -> acc + b) 0 all_other in

  let make_entry (lang, bytes) =
    `Assoc
      [
        ("language", `String lang);
        ("bytes", `String (format_int bytes));
        ("percentage", calc_pct_json bytes total_bytes);
      ]
  in

  let top_json = List.map make_entry top_langs in

  let final_json =
    if other_bytes > 0 then
      let breakdown_json = List.map make_entry all_other in
      let other_entry =
        `Assoc
          [
            ("language", `String "Other");
            ("bytes", `String (format_int other_bytes));
            ("percentage", calc_pct_json other_bytes total_bytes);
            ("breakdown", `List breakdown_json);
          ]
      in
      top_json @ [ other_entry ]
    else top_json
  in

  `Assoc
    [
      ("total_repos_analyzed", `String (format_int total_repos));
      ("total_bytes", `String (format_int total_bytes));
      ("languages", `List final_json);
    ]

let parse_csv_list str =
  if String.trim str = "" then []
  else
    String.split_on_char ',' str
    |> List.map (fun s -> s |> String.trim |> String.lowercase_ascii)
    |> List.filter (fun s -> s <> "")

let main () =
  let user = ref "" in
  let token = ref (Option.value (Sys.getenv_opt "GITHUB_TOKEN") ~default:"") in
  let top_n = ref 5 in
  let include_orgs = ref false in
  let include_forks = ref false in
  let include_archived = ref false in
  let only_repos_raw = ref "" in
  let exclude_repos_raw = ref "" in
  let force_other_raw = ref "" in
  let ignore_langs_raw = ref "" in

  let speclist =
    Arg.align
      [
        ("--user", Arg.Set_string user, " GitHub username (required)");
        ( "--token",
          Arg.Set_string token,
          " GitHub token (defaults to $GITHUB_TOKEN)" );
        ( "--top-n",
          Arg.Set_int top_n,
          " Number of top languages to display (default: 5)" );
        ( "--include-orgs",
          Arg.Bool (fun b -> include_orgs := b),
          " Include organization repositories (true/false)" );
        ( "--include-forks",
          Arg.Bool (fun b -> include_forks := b),
          " Include forked repositories (true/false)" );
        ( "--include-archived",
          Arg.Bool (fun b -> include_archived := b),
          " Include archived repositories (true/false)" );
        ( "--only-repos",
          Arg.Set_string only_repos_raw,
          " Comma-separated whitelist of repos" );
        ( "--exclude-repos",
          Arg.Set_string exclude_repos_raw,
          " Comma-separated blacklist of repos" );
        ( "--straight-to-other",
          Arg.Set_string force_other_raw,
          " Comma-separated languages forced into Other" );
        ( "--ignore",
          Arg.Set_string ignore_langs_raw,
          " Comma-separated languages to exclude completely" );
      ]
  in
  let usage_msg = "Usage: readme-stats --user <username> [options]" in
  Arg.parse speclist
    (fun anon -> raise (Arg.Bad ("Unexpected argument: " ^ anon)))
    usage_msg;

  if !user = "" then (
    prerr_endline "Error: --user is required";
    Arg.usage speclist usage_msg;
    exit 1);
  if !token = "" then (
    prerr_endline
      "Error: --token or GITHUB_TOKEN environment variable is required";
    exit 1);

  let cfg =
    {
      include_orgs = !include_orgs;
      include_forks = !include_forks;
      include_archived = !include_archived;
      only_repos = parse_csv_list !only_repos_raw;
      exclude_repos = parse_csv_list !exclude_repos_raw;
      ignore_langs = parse_csv_list !ignore_langs_raw;
    }
  in
  let force_other_set = parse_csv_list !force_other_raw in

  let tbl = Hashtbl.create 32 in
  let* total_repos = scan_all_repos !token !user cfg tbl in
  let summary = build_summary tbl !top_n force_other_set total_repos in
  print_endline (Yojson.Safe.pretty_to_string summary);
  Lwt.return_unit

let () = Lwt_main.run (main ())
