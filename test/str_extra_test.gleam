import gleam/list
import gleam/string
import str

pub fn ascii_fold_removes_marks_test() {
  // remove combining marks should strip acute accent
  assert str.ascii_fold("e\u{0301}") == "e"
}

pub fn ascii_fold_ligature_test() {
  // ligature æ should transliterate to ae
  assert str.ascii_fold("æ") == "ae" || str.ascii_fold("Æ") == "AE"
}

pub fn slugify_normalizer_behavior_test() {
  // If preserve_unicode is True the normalizer must NOT be applied.
  let s = "Café"
  let noisy = fn(_) { "X" }
  let res = str.slugify_opts_with_normalizer(s, -1, "-", True, noisy)
  assert res == "café"
}

pub fn slugify_with_normalizer_token_limit_test() {
  let s = "uno due tre quattro"
  let fake = fn(x) { x }
  // identity normalizer
  let slug = str.slugify_opts_with_normalizer(s, 2, "-", False, fake)
  assert slug == "uno-due"
}

pub fn camel_and_snake_test() {
  let s = "  multiple   separators__and--caps "
  let camel = str.to_camel_case(s)
  assert string.length(camel) > 0
  assert string.slice(camel, 0, 1) != "-"
  let snake = str.to_snake_case("Hello World")
  assert snake == "hello_world"
}

pub fn slugify_emoji_and_numbers_test() {
  let s = "I ❤️ Gleam 2025"
  assert str.slugify(s) == "i-gleam-2025"
}

pub fn ascii_fold_no_decompose_identity_test() {
  // ascii_fold_no_decompose with identity normalizer should preserve precomposed handling
  let s = "Ångström"
  let res = str.ascii_fold_no_decompose_with_normalizer(s, fn(x) { x })
  assert string.contains(res, "A") || string.contains(res, "Ang")
}

pub fn ascii_fold_with_normalizer_effect_test() {
  // fake normalizer that turns ö into o + diaeresis combining
  let fake = fn(x) { string.replace(x, "ö", "o\u{0308}") }
  let res = str.ascii_fold_with_normalizer("schröder", fake)
  assert string.contains(res, "o")
}

pub fn to_kebab_equals_slugify_test() {
  assert str.to_kebab_case("Hello World") == str.slugify("Hello World")
}

pub fn ascii_fold_basic_test() {
  assert str.ascii_fold("ÀÁÂÃÄÅ") == "AAAAAA"
  assert str.ascii_fold("àáâãäå") == "aaaaaa"
}

pub fn ascii_fold_specials_test() {
  assert str.ascii_fold("Çç") == "Cc"
  assert str.ascii_fold("Ææß") == "AEaess"
}

pub fn slugify_basic_test() {
  let s = "Hello, World!"
  assert str.slugify(s) == "hello-world"
}

pub fn slugify_accent_test() {
  let s = "Café déjà vu"
  assert str.slugify(s) == "cafe-deja-vu"
}

pub fn slugify_emoji_removed_test() {
  let s = "I ❤️ Gleam"
  assert str.slugify(s) == "i-gleam"
}

pub fn slugify_multiple_separators_test() {
  let s = "a--b__c"
  assert str.slugify(s) == "a-b-c"
}

pub fn slugify_numbers_test() {
  let s = "2025 Year!"
  assert str.slugify(s) == "2025-year"
}

pub fn to_snake_case_test() {
  assert str.to_snake_case("Hello World") == "hello_world"
}

pub fn to_camel_case_test() {
  let s = "Hello Fancy World"
  assert str.to_camel_case(s) == "helloFancyWorld"
}

pub fn camel_case_edge_test() {
  let s = "  multiple   separators__and--caps "
  let c = str.to_camel_case(s)
  assert string.length(c) > 0
  assert string.slice(c, 0, 1) != "-"
}

pub fn slugify_trim_test() {
  let s = "---Hello---"
  assert str.slugify(s) == "hello"
}

pub fn slugify_preserves_digits_test() {
  let s = "X1 Y2 Z3"
  assert str.slugify(s) == "x1-y2-z3"
}

pub fn slugify_opts_max_len_test() {
  let s = "a b c d e"
  assert str.slugify_opts(s, 3, "-", False) == "a-b-c"
}

pub fn slugify_opts_sep_test() {
  let s = "Hello World"
  assert str.slugify_opts(s, -1, "_", False) == "hello_world"
}

pub fn slugify_opts_preserve_unicode_true_test() {
  let s = "Café ❤️ Gleam"
  assert str.slugify_opts(s, -1, "-", True) == "café-❤️-gleam"
}

pub fn slugify_opts_preserve_unicode_false_test() {
  let s = "Café ❤️ Gleam"
  assert str.slugify_opts(s, -1, "-", False) == "cafe-gleam"
}

pub fn ascii_fold_german_test() {
  assert str.ascii_fold("Müller") == "Muller"
  assert str.ascii_fold("Größe") == "Grosse"
}

pub fn ascii_fold_french_test() {
  assert str.ascii_fold("français") == "francais"
  assert str.ascii_fold("œuvre") == "oeuvre"
}

pub fn ascii_fold_spanish_test() {
  assert str.ascii_fold("niño") == "nino"
  assert str.ascii_fold("Aragón") == "Aragon"
}

pub fn ascii_fold_scandinavian_test() {
  assert str.ascii_fold("Åse") == "Ase"
  assert str.ascii_fold("Øystein") == "Oystein"
}

pub fn slugify_long_text_test() {
  let s = "This is a very long title that should be truncated"
  let slug = str.slugify_opts(s, 5, "-", False)
  let parts = string.split(slug, "-")
  assert list.length(parts) == 5
}

pub fn to_kebab_case_multiword_test() {
  assert str.to_kebab_case("get User By Id") == "get-user-by-id"
}

pub fn to_snake_case_caps_test() {
  assert str.to_snake_case("getUserById") == "getuserbyid"
}

pub fn ascii_fold_no_decompose_precomposed_test() {
  let result = str.ascii_fold_no_decompose("café")
  assert result == "cafe"
}

pub fn slugify_whitespace_normalization_test() {
  let s = "Hello\t\n\rWorld"
  assert str.slugify(s) == "hello-world"
}

pub fn slugify_punctuation_removal_test() {
  let s = "Hello!@#$%World"
  assert str.slugify(s) == "hello-world"
}

pub fn to_pascal_case_basic_test() {
  assert str.to_pascal_case("hello world") == "HelloWorld"
}

pub fn to_pascal_case_multi_word_test() {
  assert str.to_pascal_case("get user by id") == "GetUserById"
}

pub fn to_pascal_case_with_accents_test() {
  assert str.to_pascal_case("café brûlée") == "CafeBrulee"
}

pub fn to_pascal_case_with_separators_test() {
  assert str.to_pascal_case("hello-world_test") == "HelloWorldTest"
}

pub fn to_title_case_basic_test() {
  assert str.to_title_case("hello world") == "Hello World"
}

pub fn to_title_case_multi_word_test() {
  assert str.to_title_case("get user by id") == "Get User By Id"
}

pub fn to_title_case_with_accents_test() {
  assert str.to_title_case("café brûlée") == "Cafe Brulee"
}

pub fn to_title_case_with_separators_test() {
  assert str.to_title_case("hello-world_test") == "Hello World Test"
}

pub fn slugify_multi_grapheme_separator_test() {
  assert str.slugify_opts("  Hello World! ", -1, "--", False) == "hello--world"
  assert str.slugify_opts("!a b c!", 2, "--", False) == "a--b"
  assert str.slugify_opts("Héllo Wörld ", -1, "--", True) == "héllo--wörld"
  assert str.slugify_opts_with_normalizer("a b!", -1, "--", False, fn(x) { x })
    == "a--b"
}

pub fn slugify_without_limit_test() {
  assert str.slugify_opts("one two", 0, "-", False) == "one-two"
  assert str.slugify_opts("one two", -1, "-", False) == "one-two"
  assert str.slugify_opts("one two", 1, "-", False) == "one"
}

pub fn ascii_fold_letter_with_extra_marks_test() {
  assert str.ascii_fold("ž\u{0323}") == "z"
  assert str.ascii_fold("Å\u{0323}") == "A"
  assert str.ascii_fold("é\u{200D}") == "e\u{200D}"
  assert str.ascii_fold("Œ\u{0301}") == "OE"
}

pub fn ascii_fold_no_decompose_keeps_marks_test() {
  assert str.ascii_fold_no_decompose("é\u{0323}") == "e\u{0323}"
  assert str.ascii_fold_no_decompose("Žž") == "Zz"
}

pub fn ascii_fold_applies_normalizer_between_passes_test() {
  let compose = string.replace(_, "e", "é\u{0301}")
  assert str.ascii_fold_with_normalizer("ñe", compose) == "ne"
  assert str.ascii_fold_no_decompose_with_normalizer("ñe", compose)
    == "ne\u{0301}"
}

pub fn ascii_fold_mark_ranges_test() {
  [0x300, 0x36F, 0x1AB0, 0x1AFF, 0x1DC0, 0x1DFF, 0x20D0, 0x20FF, 0xFE20, 0xFE2F]
  |> list.each(fn(code) {
    let assert Ok(mark) = string.utf_codepoint(code)
    let marked = "e" <> string.from_utf_codepoints([mark])
    assert str.ascii_fold(marked) == "e"
    assert str.ascii_fold_no_decompose(marked) == marked
  })
}

pub fn ascii_fold_covers_european_latin_test() {
  // U+00C0 to U+017F, without the multiplication and division signs
  list.repeat(Nil, 0x180 - 0xC0)
  |> list.index_map(fn(_, index) { 0xC0 + index })
  |> list.filter(fn(code) { code != 0xD7 && code != 0xF7 })
  |> list.each(fn(code) {
    let assert Ok(letter) = string.utf_codepoint(code)
    assert str.is_alpha(str.ascii_fold(string.from_utf_codepoints([letter])))
  })
}

pub fn slugify_long_vowels_and_double_acute_test() {
  assert str.slugify("Tōkyō") == "tokyo"
  assert str.slugify("fűtő") == "futo"
  assert str.slugify("Rīga ņem") == "riga-nem"
  assert str.slugify("Ľubica") == "lubica"
  assert str.slugify("STRAẞE") == "strasse"
}

pub fn normalizer_receives_combining_marks_test() {
  let mark_to_letter = string.replace(_, "e\u{0301}", "x")
  assert str.ascii_fold_with_normalizer("e\u{0301}", mark_to_letter) == "x"
  assert str.ascii_fold_no_decompose_with_normalizer(
      "e\u{0301}",
      mark_to_letter,
    )
    == "x"
}
