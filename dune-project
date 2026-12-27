(lang dune 3.25)

(name readme-stats)

(generate_opam_files true)

(source
 (github jamessouth/readme-stats))

(authors "James D. South")

(maintainers "James D. South")

(license MIT)

(documentation
 https://github.com/jamessouth/readme-stats/blob/master/README.md)

; (map_workspace_root false)

(package
 (name readme-stats)
 (synopsis "Make a top-langs table for READMEs")
 (description "Make a top-langs table for READMEs")
 (depends ocaml dune cohttp-lwt-unix tls-lwt yojson)
 (tags ("readme stats profile languages")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
