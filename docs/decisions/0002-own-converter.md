# 0002: Convert in the program, not with a font tool

**State:** accepted

## Why a choice was needed

The short i and the reph are typed in a different place from where Unicode wants them, and a word can be split over several pieces of a PDF.

## Choice

Join the pieces of one font first, then convert with a fixed table and a few reordering steps.

## What follows

- Every step can be tested on its own.
- Each new font family needs its own table. Fonts without one are reported, not guessed.
