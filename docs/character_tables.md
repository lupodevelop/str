# Character tables — authoritative reference

This document is the authoritative reference for the pragmatic transliteration mappings used by this library.

Scope and guarantees

- These tables are intended to support common European Latin-script characters encountered in user-facing text (Western, Central and Baltic languages). Every letter from U+00C0 to U+017F is covered.
- The mappings are pragmatic: they prioritise readability and predictability (e.g. `ß -> ss`, `Æ -> AE`) rather than linguistically perfect transliteration for every language.
- This is NOT a comprehensive Unicode transliteration. Scripts such as Cyrillic, Greek, Arabic, Hebrew, Devanagari, East Asian CJK characters are out of scope for these tables and should be handled with dedicated libraries if needed.

The table lives in the `replacement` function of `src/str/internal/translit.gleam`.

Design notes

- `ascii_fold` removes combining marks, then replaces each remaining character that is in the table. Composed and decomposed input give the same result.
- `ascii_fold_no_decompose` only replaces characters and keeps combining marks.

Machine-readable data

- The full mapping is available in `docs/character_tables.json` (machine-readable). Use that file to generate language-specific tables or tests.

## Highlights (human-readable summary)

- Ligatures: `Æ -> AE`, `æ -> ae`, `Œ -> OE`, `œ -> oe`.
- German sharp s: `ß -> ss`.
- Scandinavian letters: `Å/å -> A`, `Ø/ø -> O`, `Ä/ä -> A`, `Ö/ö -> O`.
- Common diacritics are folded to their base letters: e.g. `É/È/Ê/Ë -> E`, `Ç/ç -> C`.
- Central European letters mapped to ASCII equivalents: `Ł/ł -> L`, `Ń/ń -> N`, `Š/š -> S`, `Ž/ž -> Z`, etc.
- Romanian and Turkish special letters handled: `Ț/ț -> T`, `Ș/ș -> S`, `Ş/ş -> S`, `İ/ı -> I`.

For the exhaustive list, consult [docs/character_tables.json](./character_tables.json).

## Maintenance guidance

- To add or change a mapping, edit the `replacement` function, then run `python3 scripts/generate_character_tables.py` to regenerate the JSON.
- Keep replacements idempotent where possible: prefer mapping to ASCII sequences (e.g. `Æ -> AE`) rather than language-specific transliteration that could vary.

## OTP and normalization

- The module `:unicode` is part of Erlang/OTP. It provides full Unicode normalization (NFC/NFD/NFKC/NFKD) which is more correct and complete than a manual table-based approach.
- This library intentionally provides a pure-Gleam fallback to avoid forcing an OTP-specific dependency. If you run on the standard BEAM with OTP available you may choose to enable OTP normalization for maximum correctness.
