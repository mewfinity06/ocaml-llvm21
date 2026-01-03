(lang dune 3.20)

(name llvm21)

(generate_opam_files true)

(source
 (github mewfinity06/ocaml-llvm))

(authors "Ashton Sickler <sickler.ashton06@gmail.com>")

(maintainers "Ashton Sickler <sickler.ashton06@gmail.com>")

(license MIT)

(documentation https://github.com/mewfinity06/ocaml-llvm)

(package
 (name llvm21)
 (synopsis "OCaml ctypes bindings for LLVM 21")
 (description
  "OCaml bindings to the LLVM 21 C API using ctypes. Includes raw FFI, higher-level wrappers, and expect tests.")
 (depends
  (ocaml
   (>= 4.14))
  ctypes
  ctypes-foreign
  base
  stdio
  ppx_expect)
 (tags
  ("llvm" "ocaml" "ctypes" "ffi" "jit")))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
