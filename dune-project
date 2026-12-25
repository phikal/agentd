(lang dune 3.0)
(name agentd)
(generate_opam_files true)

(package
 (name agentd)
 (synopsis "line-oriented multi-agent coding assistant")
 (description
  "A minimalist line-oriented coding assistant with a per-directory daemon (agentd), dedicated prompt clients (agentd-do, agentd-shell, agentd-todo), and an administration client (agentctl).")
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
  cstruct
  (alcotest :with-test)))
