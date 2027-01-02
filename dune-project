(lang dune 3.0)
(name agentd)
(generate_opam_files true)

(package
 (name agentd)
 (synopsis "Line-oriented multi-agent coding assistant")
 (description
  "A minimalist line-oriented coding assistant with a per-directory daemon (agentd) and a command-line client (agentctl) for prompts and administration.")
 (maintainers "Philip Kaludercic <philipk@posteo.net>")
 (authors
  "Philip Kaludercic <philipk@posteo.net>"
  "Oleksandr Chekhovskyi <oleksandr.chekhovskyi@gmail.com>")
 (homepage "https://phikal.github.io/agentd/")
 (bug_reports "https://github.com/phikal/agentd/issues")
 (license GPL-3.0-or-later)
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
