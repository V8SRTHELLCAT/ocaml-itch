(lang dune 3.0)

(name itch)

(generate_opam_files true)

(package
 (name itch)
 (synopsis "NASDAQ TotalView-ITCH 5.0 parser and order book rebuilder")
 (depends
  (ocaml (>= 5.1))
  dune
  core
  core_unix
  core_bench
  ppx_jane))
