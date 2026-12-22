//// Internal transliteration tables and helpers.
//// Not part of the public API - may change without notice.

import gleam/list
import gleam/string

/// Converts every character that has an ASCII equivalent and keeps the others.
/// Works one codepoint at a time, so a letter is converted even when combining
/// marks follow it. The marks are removed unless `keep_marks` is True.
pub fn fold(text: String, keep_marks: Bool) -> String {
  text
  |> string.to_utf_codepoints
  |> fold_loop(keep_marks, [])
  |> string.from_utf_codepoints
}

fn fold_loop(
  codepoints: List(UtfCodepoint),
  keep_marks: Bool,
  acc: List(UtfCodepoint),
) -> List(UtfCodepoint) {
  case codepoints {
    [] -> list.reverse(acc)
    [cp, ..rest] -> {
      let code = string.utf_codepoint_to_int(cp)
      let acc = case code < 0x80 {
        True -> [cp, ..acc]
        False ->
          case is_combining_mark(code) {
            True if keep_marks -> [cp, ..acc]
            True -> acc
            False ->
              string.from_utf_codepoints([cp])
              |> replacement
              |> string.to_utf_codepoints
              |> list.fold(acc, list.prepend)
          }
      }
      fold_loop(rest, keep_marks, acc)
    }
  }
}

fn is_combining_mark(code: Int) -> Bool {
  { code >= 0x0300 && code <= 0x036F }
  || { code >= 0x1AB0 && code <= 0x1AFF }
  || { code >= 0x1DC0 && code <= 0x1DFF }
  || { code >= 0x20D0 && code <= 0x20FF }
  || { code >= 0xFE20 && code <= 0xFE2F }
}

fn replacement(char: String) -> String {
  case char {
    "À" -> "A"
    "Á" -> "A"
    "Â" -> "A"
    "Ã" -> "A"
    "Ä" -> "A"
    "Å" -> "A"
    "à" -> "a"
    "á" -> "a"
    "â" -> "a"
    "ã" -> "a"
    "ä" -> "a"
    "å" -> "a"
    "Ç" -> "C"
    "ç" -> "c"
    "È" -> "E"
    "É" -> "E"
    "Ê" -> "E"
    "Ë" -> "E"
    "è" -> "e"
    "é" -> "e"
    "ê" -> "e"
    "ë" -> "e"
    "Ì" -> "I"
    "Í" -> "I"
    "Î" -> "I"
    "Ï" -> "I"
    "ì" -> "i"
    "í" -> "i"
    "î" -> "i"
    "ï" -> "i"
    "Ò" -> "O"
    "Ó" -> "O"
    "Ô" -> "O"
    "Õ" -> "O"
    "Ö" -> "O"
    "Ø" -> "O"
    "ò" -> "o"
    "ó" -> "o"
    "ô" -> "o"
    "õ" -> "o"
    "ö" -> "o"
    "ø" -> "o"
    "Ù" -> "U"
    "Ú" -> "U"
    "Û" -> "U"
    "Ü" -> "U"
    "ù" -> "u"
    "ú" -> "u"
    "û" -> "u"
    "ü" -> "u"
    "Ñ" -> "N"
    "ñ" -> "n"
    "Ý" -> "Y"
    "ý" -> "y"
    "ÿ" -> "y"
    "Æ" -> "AE"
    "æ" -> "ae"
    "ß" -> "ss"
    "Ā" -> "A"
    "ā" -> "a"
    "Ă" -> "A"
    "ă" -> "a"
    "Ą" -> "A"
    "ą" -> "a"
    // Baltic: Latvian, Lithuanian, Estonian common letters
    "Ė" -> "E"
    "ė" -> "e"
    "Ļ" -> "L"
    "ļ" -> "l"
    "Ŗ" -> "R"
    "ŗ" -> "r"
    "Ū" -> "U"
    "ū" -> "u"
    "Ķ" -> "K"
    "ķ" -> "k"
    "Ģ" -> "G"
    "ģ" -> "g"
    "Ē" -> "E"
    "ē" -> "e"
    "Į" -> "I"
    "į" -> "i"
    "Ų" -> "U"
    "ų" -> "u"
    // Central European
    "Ć" -> "C"
    "ć" -> "c"
    "Č" -> "C"
    "č" -> "c"
    "Ď" -> "D"
    "ď" -> "d"
    "Đ" -> "D"
    "đ" -> "d"
    "Ę" -> "E"
    "ę" -> "e"
    "Ě" -> "E"
    "ě" -> "e"
    "Ğ" -> "G"
    "ğ" -> "g"
    "İ" -> "I"
    "ı" -> "i"
    "Ł" -> "L"
    "ł" -> "l"
    "Ń" -> "N"
    "ń" -> "n"
    "Ň" -> "N"
    "ň" -> "n"
    "Ő" -> "O"
    "ő" -> "o"
    "Ř" -> "R"
    "ř" -> "r"
    "Ś" -> "S"
    "ś" -> "s"
    "Š" -> "S"
    "š" -> "s"
    "Ţ" -> "T"
    "ţ" -> "t"
    "Ť" -> "T"
    "ť" -> "t"
    "Ź" -> "Z"
    "ź" -> "z"
    "Ž" -> "Z"
    "ž" -> "z"
    "Ż" -> "Z"
    "ż" -> "z"
    "Œ" -> "OE"
    "œ" -> "oe"
    "Þ" -> "TH"
    "þ" -> "th"
    // Romanian
    "Ț" -> "T"
    "ț" -> "t"
    "Ș" -> "S"
    "ș" -> "s"
    // Turkish
    "Ş" -> "S"
    "ş" -> "s"
    // Icelandic / Old Norse
    "Ð" -> "D"
    "ð" -> "d"
    // Additional Latin Extended-A
    "Ů" -> "U"
    "ů" -> "u"
    // Czech/Slovak extras
    "Ŕ" -> "R"
    "ŕ" -> "r"
    // Other European letters
    "Ĉ" -> "C"
    "ĉ" -> "c"
    "Ċ" -> "C"
    "ċ" -> "c"
    "Ĕ" -> "E"
    "ĕ" -> "e"
    "Ĝ" -> "G"
    "ĝ" -> "g"
    "Ġ" -> "G"
    "ġ" -> "g"
    "Ĥ" -> "H"
    "ĥ" -> "h"
    "Ħ" -> "H"
    "ħ" -> "h"
    "Ĩ" -> "I"
    "ĩ" -> "i"
    "Ī" -> "I"
    "ī" -> "i"
    "Ĭ" -> "I"
    "ĭ" -> "i"
    "Ĳ" -> "IJ"
    "ĳ" -> "ij"
    "Ĵ" -> "J"
    "ĵ" -> "j"
    "ĸ" -> "k"
    "Ĺ" -> "L"
    "ĺ" -> "l"
    "Ľ" -> "L"
    "ľ" -> "l"
    "Ŀ" -> "L"
    "ŀ" -> "l"
    "Ņ" -> "N"
    "ņ" -> "n"
    "ŉ" -> "n"
    "Ŋ" -> "N"
    "ŋ" -> "n"
    "Ō" -> "O"
    "ō" -> "o"
    "Ŏ" -> "O"
    "ŏ" -> "o"
    "Ŝ" -> "S"
    "ŝ" -> "s"
    "Ŧ" -> "T"
    "ŧ" -> "t"
    "Ũ" -> "U"
    "ũ" -> "u"
    "Ŭ" -> "U"
    "ŭ" -> "u"
    "Ű" -> "U"
    "ű" -> "u"
    "Ŵ" -> "W"
    "ŵ" -> "w"
    "Ŷ" -> "Y"
    "ŷ" -> "y"
    "Ÿ" -> "Y"
    "ſ" -> "s"
    "ẞ" -> "SS"
    // Common Symbols
    "€" -> "EUR"
    "£" -> "GBP"
    "¥" -> "JPY"
    "©" -> "(c)"
    "®" -> "(r)"
    "™" -> "tm"
    "…" -> "..."
    _ -> char
  }
}
