# 0001: Find legacy fonts by their text

**State:** accepted

## Why a choice was needed

Many PDFs hide the font name behind names such as `CIDFont+F1`.

## Choice

Use the name when it helps. If not, count the letter `k`: about one in seven in Kruti Dev text, under one in a hundred in English.

## What follows

- Works on PDFs with hidden names.
- Short texts (under 20 letters) are left alone, as there is too little to count.
- `--legacy` and `--not-legacy` let the user overrule it.
