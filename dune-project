(lang dune 3.5)

(generate_opam_files true)

(formatting
 (enabled_for dune))

(name lwd_eli)

(source
 (github faldor20/lwd))

(license MIT)

(authors "Frédéric Bour" "Eli Dowling")

(maintainers "eli.jambu@gmail.com")

(package
 (name lwd_eli)
 (synopsis "Lightweight reactive documents (jj_tui fork)")
 (description
  "Fork of let-def's Lwd used by jj_tui. Makes Lwd safe to use across threads with a pluggable mutex backend: lwd_eli is a virtual library, and lwd_picos_eli provides the Picos implementation.")
 (depends
  (ocaml
   (>= "5.2"))
  seq
  logs))

(package
 (name lwd_picos_eli)
 (synopsis "Picos backend for lwd_eli")
 (description
  "Implementation of the lwd_eli virtual library using Picos synchronisation primitives.")
 (depends
  (lwd_eli
   (= :version))
  logs
  (picos
   (>= "0.6.0"))
  (picos_std
   (>= "0.6.0"))
  (picos_mux
   (and
    :with-test
    (>= "0.6.0")))))
