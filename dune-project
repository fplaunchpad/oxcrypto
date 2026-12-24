(lang dune 3.24)
(using ctypes 0.3)
(generate_opam_files true)

(package
 (name oxcrypto)
 (allow_empty)
 (synopsis "Performance engineering of cryptographic primitives in OxCaml")
 (license "MIT")
 (authors "Anirudh Sudhir")
 (maintainers "Anirudh Sudhir")
 (homepage "https://github.com/fplaunchpad/oxcrypto")
 (bug_reports "https://github.com/fplaunchpad/oxcrypto/issues")
 (depends
  ocaml
  (ocaml_simd (= :arch x86_64))
  (alcotest :with-test)
  (qcheck-core :with-test)
  (qcheck-alcotest :with-test)
  (ctypes :with-test)
  (core_bench :with-test)
  (core_unix :with-test)
  (mirage-crypto :with-test)
  (cryptokit :with-test)))
