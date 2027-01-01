(lang dune 3.0)

(name gazette_pdf_fixer)

(generate_opam_files true)

(source
 (github aryankori/gazette-pdf-fixer))

(license MIT)

(authors "gazette-pdf-fixer contributors")

(maintainers "gazette-pdf-fixer contributors")

(package
 (name gazette_pdf_fixer)
 (synopsis
  "Extract tables and Unicode text from PDFs set in legacy Hindi fonts")
 (description
  "Government PDFs set in Kruti Dev 010 or DevLys 010 break copy and search. gazette-pdf-fixer reads the PDF, finds the legacy-font text by font (even when the font name is hidden), converts it to Unicode Devanagari, and writes the page text and the ruled tables as UTF-8 text and CSV.")
 (depends
  (ocaml
   (>= 5.1))
  (camlpdf
   (>= 2.9.4))
  (cmdliner
   (>= 1.3))
  (yojson
   (>= 2.0))
  (ppx_expect :with-test)
  (qcheck-core :with-test)))
