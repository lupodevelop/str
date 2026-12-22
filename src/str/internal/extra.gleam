//// ASCII transliteration and slug generation utilities.
////
//// This module provides pragmatic tools for converting Unicode text to ASCII
//// and generating URL-friendly slugs. Uses curated replacement tables
//// optimized for Latin-based scripts and common ligatures.
//// OTP-free core with optional normalizer injection for production use.

import gleam/list
import gleam/string
import str/internal/translit

/// Converts Unicode text to ASCII equivalents.
/// Removes combining marks, then applies the replacement table.
///
///   ascii_fold("café") -> "cafe"
///   ascii_fold("straße") -> "strasse"
///   ascii_fold("Crème Brûlée") -> "Creme Brulee"
///
pub fn ascii_fold(s: String) -> String {
  translit.fold(s, False)
}

/// Applies only the replacement table, preserving combining marks.
///
///   ascii_fold_no_decompose("café") -> "cafe"
///
pub fn ascii_fold_no_decompose(s: String) -> String {
  translit.fold(s, True)
}

/// ASCII folding with a custom normalizer, such as NFC or NFD from OTP.
/// The normalizer receives the text after a first replacement pass. Its result
/// is folded again, so it may return either composed or decomposed letters.
///
///   ascii_fold_with_normalizer("café", my_nfd) -> "cafe"
///
pub fn ascii_fold_with_normalizer(s: String, normalizer) -> String {
  s
  |> translit.fold(True)
  |> normalizer
  |> ascii_fold
}

/// Same as `ascii_fold_with_normalizer`, but preserves combining marks.
pub fn ascii_fold_no_decompose_with_normalizer(
  s: String,
  normalizer,
) -> String {
  s
  |> translit.fold(True)
  |> normalizer
  |> translit.fold(True)
}

fn is_ascii_digit(code: Int) -> Bool {
  code >= 0x30 && code <= 0x39
}

fn is_ascii_lower(code: Int) -> Bool {
  code >= 0x61 && code <= 0x7A
}

fn is_alnum_grapheme(g: String) -> Bool {
  case string.to_utf_codepoints(g) {
    [cp] ->
      case string.utf_codepoint_to_int(cp) {
        n -> is_ascii_digit(n) || is_ascii_lower(n)
      }
    _ -> False
  }
}

/// Creates a URL-friendly slug from text.
/// Uses default settings: hyphen separator, no token limit, ASCII output.
///
///   slugify("Hello, World!") -> "hello-world"
///   slugify("Café & Bar") -> "cafe-bar"
///
pub fn slugify(s: String) -> String {
  slugify_opts(s, -1, "-", False)
}

/// Creates a slug using a custom normalizer function.
///
///   slugify_with_normalizer("Café", my_nfd) -> "cafe"
///
pub fn slugify_with_normalizer(s: String, normalizer) -> String {
  slugify_opts_with_normalizer(s, -1, "-", False, normalizer)
}

/// Converts text to kebab-case (lowercase with hyphens).
///
///   to_kebab_case("Hello World") -> "hello-world"
///
pub fn to_kebab_case(s: String) -> String {
  slugify(s)
}

/// Creates a slug with configurable options.
/// max_len limits tokens (0 or less for unlimited), sep is the separator,
/// preserve_unicode keeps Unicode chars if True.
///
///   slugify_opts("one two three", 2, "-", False) -> "one-two"
///   slugify_opts("Hello World", -1, "_", False) -> "hello_world"
///
pub fn slugify_opts(
  s: String,
  max_len: Int,
  sep: String,
  preserve_unicode: Bool,
) -> String {
  let base = case preserve_unicode {
    True -> s
    False -> ascii_fold(s)
  }
  build_slug(string.lowercase(base), max_len, sep, preserve_unicode)
}

/// Joins the tokens of an already folded and lowercased text. Tokens are split
/// on whitespace when Unicode is preserved, on anything that is not an ASCII
/// letter or digit otherwise.
fn build_slug(
  base: String,
  max_len: Int,
  sep: String,
  preserve_unicode: Bool,
) -> String {
  let is_kept = case preserve_unicode {
    True -> fn(g) { string.trim(g) != "" }
    False -> is_alnum_grapheme
  }

  let tokens =
    string.to_graphemes(base)
    |> list.fold("", fn(acc, g) {
      case is_kept(g) {
        True -> acc <> g
        False ->
          case acc == "" || string.ends_with(acc, sep) {
            True -> acc
            False -> acc <> sep
          }
      }
    })
    |> string.split(sep)
    |> drop_empty
    |> list.reverse
    |> drop_empty
    |> list.reverse

  case max_len > 0 {
    True -> list.take(tokens, max_len)
    False -> tokens
  }
  |> string.join(sep)
}

fn drop_empty(tokens: List(String)) -> List(String) {
  list.drop_while(tokens, string.is_empty)
}

/// Creates a slug with full options and custom normalizer.
///
///   slugify_opts_with_normalizer("Crème Brûlée", 2, "-", False, my_nfd) -> "creme-brulee"
///
pub fn slugify_opts_with_normalizer(
  s: String,
  max_len: Int,
  sep: String,
  preserve_unicode: Bool,
  normalizer,
) -> String {
  let base = case preserve_unicode {
    True -> s
    False -> ascii_fold_with_normalizer(s, normalizer)
  }
  build_slug(string.lowercase(base), max_len, sep, preserve_unicode)
}

/// Converts text to snake_case (lowercase with underscores).
///
///   to_snake_case("Hello World") -> "hello_world"
///
pub fn to_snake_case(s: String) -> String {
  slugify(s) |> string.replace("-", "_")
}

/// Converts text to camelCase.
/// First word is lowercase, subsequent words are capitalized.
///
///   to_camel_case("hello world") -> "helloWorld"
///   to_camel_case("get user by id") -> "getUserById"
///
pub fn to_camel_case(s: String) -> String {
  let parts = string.split(slugify(s), "-")
  list.fold(parts, "", fn(acc, part) {
    case string.is_empty(part) {
      True -> acc
      False ->
        case acc == "" {
          True -> acc <> part
          False ->
            acc
            <> string.uppercase(string.slice(part, 0, 1))
            <> string.slice(part, 1, string.length(part) - 1)
        }
    }
  })
}

/// Converts text to PascalCase.
/// All words are capitalized and joined without separator.
///
///   to_pascal_case("hello world") -> "HelloWorld"
///   to_pascal_case("get user by id") -> "GetUserById"
///
pub fn to_pascal_case(s: String) -> String {
  let parts = string.split(slugify(s), "-")
  list.fold(parts, "", fn(acc, part) {
    case string.is_empty(part) {
      True -> acc
      False ->
        acc
        <> string.uppercase(string.slice(part, 0, 1))
        <> string.slice(part, 1, string.length(part) - 1)
    }
  })
}

/// Converts text to Title Case.
/// Each word is capitalized with spaces between them.
///
///   to_title_case("hello world") -> "Hello World"
///   to_title_case("get user by id") -> "Get User By Id"
///   to_title_case("café brûlée") -> "Cafe Brulee"
///
pub fn to_title_case(s: String) -> String {
  let parts = string.split(slugify(s), "-")
  let capitalized =
    list.map(parts, fn(part) {
      case string.is_empty(part) {
        True -> part
        False ->
          string.uppercase(string.slice(part, 0, 1))
          <> string.slice(part, 1, string.length(part) - 1)
      }
    })
  string.join(capitalized, " ")
}

// ----------------------------------------------------------------------------
// Dedicated, Non-Destructive Case Converters
// ----------------------------------------------------------------------------

fn is_upper_char(g: String) -> Bool {
  case string.to_utf_codepoints(g) {
    [cp] -> {
      let code = string.utf_codepoint_to_int(cp)
      code >= 0x41 && code <= 0x5A
    }
    _ -> False
  }
}

fn is_lower_char(g: String) -> Bool {
  case string.to_utf_codepoints(g) {
    [cp] -> {
      let code = string.utf_codepoint_to_int(cp)
      code >= 0x61 && code <= 0x7A
    }
    _ -> False
  }
}

fn camel_to_snake_loop(
  chars: List(String),
  acc: String,
  prev_char: String,
) -> String {
  case chars {
    [] -> acc
    [c, ..rest] -> {
      let c_is_upper = is_upper_char(c)
      let after_word = is_alnum_grapheme(prev_char)
      let next_is_lower = case rest {
        [n, ..] -> is_lower_char(n)
        [] -> False
      }

      let insert_underscore =
        { after_word && c_is_upper }
        || { is_upper_char(prev_char) && c_is_upper && next_is_lower }

      let new_acc = case
        insert_underscore && acc != "" && !string.ends_with(acc, "_")
      {
        True -> acc <> "_" <> string.lowercase(c)
        False -> acc <> string.lowercase(c)
      }
      camel_to_snake_loop(rest, new_acc, c)
    }
  }
}

/// Converts camelCase or PascalCase to snake_case without aggressively stripping characters.
///
///   camel_to_snake("camelCase") -> "camel_case"
///   camel_to_snake("XMLHttpRequest") -> "xml_http_request"
///   camel_to_snake("user2Name") -> "user2_name"
///
pub fn camel_to_snake(s: String) -> String {
  camel_to_snake_loop(string.to_graphemes(s), "", "")
}

/// Alias for camel_to_snake.
pub fn pascal_to_snake(s: String) -> String {
  camel_to_snake(s)
}

/// Converts snake_case to camelCase without aggressively stripping characters.
///
///   snake_to_camel("snake_case_name") -> "snakeCaseName"
///   snake_to_camel("_private_name") -> "_privateName"
///
pub fn snake_to_camel(s: String) -> String {
  case string.split(s, "_") {
    [] -> ""
    ["", next, ..rest] ->
      "_" <> snake_to_camel(string.join([next, ..rest], "_"))
    [first, ..rest] -> {
      let camel_rest =
        list.fold(rest, "", fn(acc, part) {
          case string.is_empty(part) {
            True -> acc
            False ->
              acc
              <> string.uppercase(string.slice(part, 0, 1))
              <> string.slice(part, 1, string.length(part) - 1)
          }
        })
      string.lowercase(first) <> camel_rest
    }
  }
}

/// Converts snake_case to PascalCase without aggressively stripping characters.
///
///   snake_to_pascal("snake_case_name") -> "SnakeCaseName"
///
pub fn snake_to_pascal(s: String) -> String {
  let parts = string.split(s, "_")
  list.fold(parts, "", fn(acc, part) {
    case string.is_empty(part) {
      True -> acc
      False ->
        acc
        <> string.uppercase(string.slice(part, 0, 1))
        <> string.slice(part, 1, string.length(part) - 1)
    }
  })
}
// Note: normalizer helpers (NFC/NFD/NFKC/NFKD) are intentionally not
// exported by the `str` library to avoid introducing an OTP dependency.
// If you need to use OTP normalization, define a small helper in your
// application (see `EXAMPLES.md` and `examples/with_otp.gleam`).
