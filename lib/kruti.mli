(** Kruti Dev 010 / DevLys 010 text to Unicode Devanagari.

    Both fonts put Devanagari glyphs on the Latin keys of a Windows-1252
    font, so text pulled out of a PDF reads like [Hkkjr] instead of भारत. The
    input here is that pulled-out text, already decoded to Unicode through
    the font's encoding (so Windows-1252 bytes such as 0x92 arrive as U+2019).

    The conversion is token substitution (longest match first) followed by
    the reorderings the fonts encode visually: the short i matra is typed
    before its consonant cluster and the reph after its syllable. Only call
    this on text known to be in one of these fonts: ordinary Latin text is
    turned into nonsense. *)

val convert : ?curly_as_straight:bool -> string -> string
(** [convert s] converts a UTF-8 string of legacy-font text to UTF-8 Unicode
    Devanagari. Characters without a mapping (ASCII digits, spaces, unknown
    symbols) pass through unchanged. [curly_as_straight] (default [false])
    reads curly quotes as the straight quote keys, which is how Kruti Dev 040
    draws them; in Kruti Dev 010 they are the opposite letters. *)

val passthrough : string -> int * (string * int) list
(** [passthrough s] counts the characters of [s] that [convert] copies
    through because no token maps them, leaving out ASCII digits and
    whitespace (which are the same in these fonts). Returns the total and a
    count per character, in order of first appearance. Many such characters
    in a font's text suggest it is a different legacy font, not Kruti Dev. *)

val tokens : (string * string * bool) list
(** The mapping table: legacy token, Unicode output, and whether the token
    was seen in the test corpus of real PDFs ([true]) or comes only from the
    Kruti Dev 010 layout ([false]). *)
