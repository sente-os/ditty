(lang dune 3.19)
(name ditty)

(implicit_transitive_deps false)

(generate_opam_files true)

(maintainers "Sente")

(authors "Sente")

(license MIT)

(source
 (github sente-os/ditty))

; A view is written in mlx, OCaml with tags (opam's mlx), which ppx_guitype
; turns into calls on guitype's components.

(dialect
 (name mlx)
 (implementation
  (extension mlx)
  (merlin_reader mlx)
  (format
   (run ocamlformat-mlx --impl %{input-file}))
  (preprocess
   (run mlx-pp %{input-file}))))

(package
 (name ditty)
 (allow_empty)
 (synopsis "A music player in Winamp 2's skins, for Haiku and air/OS")
 (depends
  (ocaml
   (>= 5.5))
  (guitype
   (and
    (>= 0.6.0)
    (< 0.7.0)))
  (guitype-web
   (and
    (>= 0.6.0)
    (< 0.7.0)))
  (ppx_guitype
   (and
    (>= 0.6.0)
    (< 0.7.0)))
  (eio
   (>= 1.5))
  (eio_main
   (>= 1.5))
  (logs
   (>= 0.7.0))
  (mtime
   (>= 2.1.0))
  (zipc
   (>= 0.2.0))
  (spindle-client
   (and
    (>= 0.18.1)
    (< 0.19.0)))
  (spindle-http
   (>= 0.18.1))
  (uri
   (>= 4.4.0))
  (mlx
   (>= 0.12))
  (alcotest
   (and
    :with-test
    (>= 1.9.1)))
  (qcheck-core
   (and
    :with-test
    (>= 0.25)))
  (qcheck-alcotest
   (and
    :with-test
    (>= 0.25)))
  (ocaml-lsp-server
   (and
    :with-dev-setup
    (>= 1.25.0)))
  (ocamlmerlin-mlx
   (and
    :with-dev-setup
    (>= 0.12)))
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.29.0)))
  (ocamlformat-mlx
   (and
    :with-dev-setup
    (= 0.29.0.1)))
  (hypha-litany
   (and
    :with-dev-setup
    (>= 1.6.0)
    (< 2.0.0)))))
