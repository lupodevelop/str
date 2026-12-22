import gleam/int
import str

pub fn choose_strategy_small_random_test() {
  let text = "abcdefghij"
  let pat = "cd"
  assert str.choose_search_strategy(text, pat) == str.Sliding
}

pub fn choose_strategy_large_pat_test() {
  let text = repeat("a", 100)
  let pat = repeat("a", 100)
  assert str.choose_search_strategy(text, pat) == str.Kmp
}

pub fn choose_strategy_long_text_small_pat_test() {
  let text = repeat("a", 200_000)
  let pat = "abcdabcd"
  assert str.choose_search_strategy(text, pat) == str.Kmp
}

pub fn choose_strategy_repetitive_border_test() {
  // pattern with large border: 'abababab...'
  let pat = repeat("ab", 50)
  let text = repeat("ab", 1000)
  assert str.choose_search_strategy(text, pat) == str.Kmp
}

pub fn choose_strategy_empty_pattern_test() {
  assert str.choose_search_strategy("hello", "") == str.Sliding
}

fn repeat(s: String, n: Int) -> String {
  int.range(from: 1, to: n + 1, with: "", run: fn(acc, _) { acc <> s })
}

pub fn choose_strategy_thresholds_test() {
  let long = str.kmp_min_pattern_len()
  let medium = str.kmp_large_text_min_pat()
  let large_text = repeat("a", str.kmp_large_text_threshold())
  let smaller_text = str.drop(large_text, 1)

  assert str.choose_search_strategy("", repeat("a", long)) == str.Kmp
  assert str.choose_search_strategy("", repeat("a", long - 1)) == str.Sliding
  assert str.choose_search_strategy(large_text, repeat("a", medium)) == str.Kmp
  assert str.choose_search_strategy(large_text, repeat("a", medium - 1))
    == str.Sliding
  assert str.choose_search_strategy(smaller_text, repeat("a", medium))
    == str.Sliding
}
