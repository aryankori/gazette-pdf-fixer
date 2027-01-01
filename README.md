# gazette-pdf-fixer

Reads government PDFs set in legacy Hindi fonts and writes their text in Unicode and their tables as CSV.

## Why it exists

Many official Hindi documents (gazettes, RTI manuals, notices, circulars) were typed in Kruti Dev 010 or DevLys 010. These fonts draw Devanagari on the Latin keys of an ordinary 8-bit font, so the text inside the PDF is not Hindi at all. Copy a line and you get `jkT; xzkeh.k fodkl foHkkx` instead of राज्य ग्रामीण विकास विभाग. Search finds nothing, and tables cannot be pasted into a spreadsheet.

Text converters exist for these fonts, but they need the text already copied out in the right order, and they need to know which parts are in the legacy font. This tool works on the PDF itself: it finds the legacy text font by font, even when the font name is hidden, and keeps the tables.

## Sample output

From a [public Bihar government PDF](https://lokshikayat.bihar.gov.in/DepartmentsPDF/Law_Departments.pdf), whose fonts are all named `CIDFont+F...`:

```text
$ gazette-pdf-fixer fonts Law_Departments.pdf
Law_Departments.pdf
  CIDFont+F1                   obj11    kruti-dev-010 (content: k is 21% of 1987 letters)
      Øe la0 ;kstuk@dk ;ZØe ,oa lsok,¡ ;kstuk@dk;Z Øe lsok,¡ ds rgr nh tkus okyh
      -> क्रम सं0 योजना/का र्यक्रम एवं सेवाएँ योजना/कार्य क्रम सेवाएँ के तहत दी जाने वाली
  CIDFont+F2                   obj19    latin (too little text to tell (0 letters))
  CIDFont+F3                   obj27    unicode
  CIDFont+F4                   obj35    latin (too little text to tell (6 letters))
```

## Install

Needs OCaml 5.1 or later and opam 2. The legacy fonts do not have to be installed.

```sh
git clone https://github.com/aryankori/gazette-pdf-fixer.git
cd gazette-pdf-fixer
opam install . --deps-only --with-test
dune build
dune install
```

On native Windows, name the mingw tools before the `opam install` line, because the C code in camlpdf looks for `cc` and `ar`:

```powershell
$env:CC='x86_64-w64-mingw32-gcc'; $env:AR='x86_64-w64-mingw32-ar'; $env:RANLIB='x86_64-w64-mingw32-ranlib'
```

To run it without `dune install`, put `dune exec gazette-pdf-fixer --` in place of `gazette-pdf-fixer`.

## Usage

```sh
curl -O https://lokshikayat.bihar.gov.in/DepartmentsPDF/Law_Departments.pdf
gazette-pdf-fixer fix Law_Departments.pdf -o out
```

Output:

```text
Law_Departments.pdf: 3 pages, 1 legacy font(s) converted, 3 table(s)
  wrote out\Law_Departments.txt
  wrote out\Law_Departments_p1_t1.csv
  wrote out\Law_Departments_p1_t2.csv
  wrote out\Law_Departments_p2_t1.csv
  wrote out\Law_Departments.report.json
```

For each PDF, `fix` writes `NAME.txt`, one `NAME_pP_tT.csv` per table and `NAME.report.json` into the output folder, creating it and its parents if needed. The report lists each font's decision and any part of the PDF that could not be read. When several inputs share a file name (`jan/report.pdf`, `feb/report.pdf`), each gets its parent folder's name in front (`jan_report`, `feb_report`), then `_2`, `_3` if that is still taken; `fix` prints every renamed file and the report records the name used as `output_stem`. A table cell that a spreadsheet would run as a formula (`=...`, `@...`, or text after `+` or `-`) is written with an apostrophe in front, because the PDF may come from anyone. Plain numbers are not changed.

The other commands:

```sh
gazette-pdf-fixer fonts notice.pdf          # what will be converted, and why
gazette-pdf-fixer convert 'Hkkjr ljdkj'     # prints भारत सरकार
gazette-pdf-fixer runs notice.pdf --page 3  # debugging: raw text runs with positions
```

`fix` takes several files at once. If the font check gets a font wrong, override it by the name `fonts` prints:

```sh
gazette-pdf-fixer fix sheet.pdf --legacy CIDFont+F2 --not-legacy CIDFont+F5
```

Keep the original PDF, and check names, dates and amounts against the page before relying on the output for anything official.

## How it works

1. **Read the page.** A small content-stream interpreter tracks the text matrix, font and glyph widths for every string drawn, and records stroked and filled lines. PDFs that are encrypted with an empty user password (open freely but block copying) are decrypted the way a viewer does.
2. **Decide per font.** A font named Kruti Dev or DevLys is converted (names are matched on whole words, so Akruti is not taken for Kruti). Word's "Print to PDF" hides font names (`CIDFont+F1`), so an unnamed font is judged on all of its text in the document: in Kruti Dev text the key `k` (the aa matra) is about one letter in seven, in English under one in a hundred. Fonts that already contain Devanagari are left alone.
3. **Keep typing order.** These fonts draw matras, the reph and the below-base ra as separate glyphs at their visual position. Sorting glyphs by x scrambles words, so glyphs are kept in content-stream order within each stretch of adjacent text, and only those stretches are sorted.
4. **Convert.** Longest-token substitution, then the reorderings the fonts encode visually: the short i matra typed before its consonant cluster, the reph typed after its syllable, and a half form followed by the `k` stroke as the full consonant.
5. **Find tables.** Horizontal and vertical rules that touch form a grid. A missing rule between two cells merges them; the merged text goes to the top-left cell.

## Mapping notes

The mapping table in [`lib/kruti.ml`](lib/kruti.ml) marks every token as either seen in real PDFs or known only from the Kruti Dev 010 layout. Findings from real documents and from the font's own glyphs:

- Word replaces the straight quote keys with curly quotes. In Kruti Dev 010 those draw the other letter: both curly double quotes are श and both curly single quotes are ष, while the straight `'` is श and the straight `"` is ष. In Kruti Dev 040 the curly quotes draw the same letter as the straight ones, so the font's name decides how they are read. The output follows the page, so a word the typist left misprinted (आवष्यक for आवश्यक) stays that way.
- `é` is न्न, `Ù` is त्त्, `¶` is फ्, `ª` is the below-base ra, `|` is द्य.
- `%` is the visarga, but typists also use it as a colon. After a space or digit, or before `&`, it is written as `:` (so `gSa%&` gives हैं:-).
- Typing slips that cannot be Hindi are cleaned up. A sign typed twice is kept once (`yss[kk` is लेखा, `xks'kkkyk` is गोशाला), also after the tra glyph (`=kksa` and `=ksa` are both त्रों). Most doubled signs overprint and look single on the page, but a second aa stroke does show there, so in this one case the output is tidier than the page. e followed by ai is read as ai.
- An aa stroke split from its e stroke by a reph (`inkFkkZsa`) is read as o (पदार्थों).
- Everything else follows the page, slips included: पुलिास stays पुलिास if that is what is printed.

## Known limitations

- **DevLys 010** is converted with the Kruti Dev 010 table. The glyphs of DevLys fonts embedded in 23 PDFs were compared with Kruti Dev 010: all 92 characters in use have the same shape on the same key. Rarer keys did not occur, so they are assumed to match.
- **Other Kruti Dev numbers.** Only 010 was checked key by key. For 040 Wide only the quote keys were checked, in one PDF; its other keys, and every other number, are converted with the 010 table. If a PDF hides the font name, 040 cannot be told from 010, and श and ष typed as curly quotes come out swapped.
- **Scanned pages** have no text layer. They are listed in the report as `scanned` and skipped; OCR is not built in yet.
- **Text drawn as images** (common for headings in Excel exports) cannot be read without OCR.
- **Broken Unicode PDFs.** Some PDFs set in Mangal have a wrong character map inside the file (some letters come out as the wrong letter in every extractor, not only this one). That is not a legacy-font problem and is not fixed here.
- **Other legacy fonts** (Chanakya, Krishna, Walkman Chanakya, 4C Gandhi and others) are detected and reported but not converted. Each needs its own table and test corpus.
- **Tables without rules** are not detected as tables; their text still appears in the page text.
- Rotated pages are read in their unrotated orientation.

## Project structure

```text
gazette-pdf-fixer/
  bin/main.ml       command line: fix, fonts, convert, runs
  lib/extract.ml    reads pages: text runs with positions, ruled lines, warnings
  lib/legacy.ml     decides per font whether its text is Kruti Dev
  lib/kruti.ml      key table and conversion to Unicode
  lib/layout.ml     lines and tables from positions
  lib/fixer.ml      whole-document pipeline, text, CSV and JSON output
  test/             expect tests
  .github/          CI: build, tests and a command line check on Ubuntu
```

## Tests

```sh
dune test
```

The tests build their own synthetic PDFs, so no real document is needed. Do not put real government or personal documents in issues or test fixtures.

## Tech stack

- OCaml 5.1 or later, built with dune
- [camlpdf](https://github.com/johnwhitington/camlpdf) for PDF parsing, cmdliner for the command line, yojson for the report, ppx_expect for tests
- Native command line program, works offline; developed on Windows, CI on Ubuntu

[kruti_dev_converter](https://github.com/aryankori/kruti_dev_converter) is a Python toolkit for converting Kruti Dev text in CSV and XLSX columns. This project shares its regression vectors and adds PDF reading, per-font detection and the mapping fixes found in real PDFs.

## Status

active. Kruti Dev 010 and DevLys 010 text and ruled tables work; scanned pages and other legacy fonts are reported but not converted.

## Licence

MIT, see [LICENSE](LICENSE).
