(lang dune 3.0)
(name agentd)
(generate_opam_files true)

(package
 (name agentd)
 (synopsis "line-oriented multi-agent coding assistant")
 (description
  "A minimalist line-oriented coding assistant split into a per-directory daemon (agentd) and a command-line client (agentctl).")
 (license AGPL-3.0-or-later)
 (depends
  ocaml
  eio
  eio_main
  yojson
  cmdliner
  cohttp
  cohttp-eio
  http
  uri
  tls-eio
  ca-certs
  domain-name
  mirage-crypto-rng
  uuidm
  cstruct
  (alcotest :with-test)))
