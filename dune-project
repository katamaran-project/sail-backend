(lang dune 3.8)

(using dune_site 0.1)

(name sail_katamaran_backend)
(version 0.1)

(generate_opam_files true)

(source
	(github katamaran-project/sail-backend))

(authors "Marius Goyet" "Frederic Vogels" "Tex Schönlank")

(maintainers "Frederic Vogels")

(package
	(name monads)
	(synopsis
		"Monad Library")
	(depends ocaml
                 dune
                 base)
	(allow_empty))

(package
	(name sail_katamaran_backend)
	(synopsis "Sail to µSail translation: the Sail plugin and its libraries (common, sail_rewrites, nanosail, microsail)")
	(depends ocaml
                 ocaml_intrinsics_kernel
                 dune
                 sail
                 monads
                 ppx_here
                 base
                 stdio
                 pprint
                 parsexp
                 yojson)
	(allow_empty))
