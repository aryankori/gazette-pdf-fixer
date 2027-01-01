# Architecture

How gazette-pdf-fixer is built. The first two levels of the [C4 model](https://c4model.com/): who uses it, then its parts.

## 1. Context

```mermaid
flowchart LR
  user([Person with a government PDF])
  pdf[(PDF file, not trusted)]
  gz[gazette-pdf-fixer]
  out[(Text, CSV tables and report.json)]
  sheet[Spreadsheet or search]
  user -- runs --> gz
  pdf --> gz
  gz --> out --> sheet
```

It uses no network. The PDF comes from outside, so every part that reads it must cope with bad input.

## 2. Parts

```mermaid
flowchart TB
  main[bin/main.ml: commands and messages]
  fixer[fixer.ml: runs the steps, writes files]
  extract[extract.ml: text pieces, lines and fonts from a page]
  camlpdf[(camlpdf library)]
  legacy[legacy.ml: which fonts are Kruti Dev?]
  kruti[kruti.ml: Kruti Dev keys to Unicode]
  layout[layout.ml: text lines and tables]
  main --> fixer
  main --> extract
  main --> kruti
  fixer --> extract --> camlpdf
  fixer --> legacy
  fixer --> layout
  layout --> kruti
  layout --> legacy
```

- Only `extract` knows camlpdf. The other parts work on its own `page` and `run` types.
- `kruti` and `legacy` are pure: text in, answer out.
- Files are written in one place, `Fixer.write`.

## Rules the tests hold

`test/prop` checks these on random text:

- Any bytes give valid UTF-8, and never an error.
- No key letter and no internal marker is left in converted text.
- Words convert the same alone or together.
- Work grows in step with the length of a line, so a hostile PDF cannot stall it here.
