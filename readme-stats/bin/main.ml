open Readme_stats
open Lwt.Syntax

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
      Langs.include_orgs = !include_orgs;
      include_forks = !include_forks;
      include_archived = !include_archived;
      only_repos = parse_csv_list !only_repos_raw;
      exclude_repos = parse_csv_list !exclude_repos_raw;
      ignore_langs = parse_csv_list !ignore_langs_raw;
    }
  in
  let force_other_set = parse_csv_list !force_other_raw in
  let tbl = Hashtbl.create 32 in
  let* total_repos = Langs.scan_all_repos !token !user cfg tbl in
  let summary = Langs.build_summary tbl !top_n force_other_set total_repos in
  print_endline (Yojson.Safe.pretty_to_string summary);
  Lwt.return_unit

let () = Lwt_main.run (main ())
