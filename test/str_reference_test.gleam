//// Compares the optimised functions with naive definitions, over every text
//// that can be built from a small set of pieces.

import gleam/int
import gleam/list
import gleam/string
import str

/// Pieces that merge with their neighbours into larger grapheme clusters.
const clustering = ["a", "\u{0301}", "\r", "\n", "👩\u{200D}"]

const plain = ["a", "b"]

fn texts(pieces: List(String), max: Int) -> List(String) {
  case max {
    0 -> [""]
    _ -> {
      let shorter = texts(pieces, max - 1)
      let longer =
        list.flat_map(shorter, fn(text) {
          list.map(pieces, fn(piece) { text <> piece })
        })
      list.unique(["", ..longer])
    }
  }
}

fn each_pair(check: fn(String, String) -> Nil) -> Nil {
  let pairs = fn(texts, needles) {
    list.each(texts, fn(text) { list.each(needles, check(text, _)) })
  }
  pairs(texts(clustering, 3), texts(clustering, 2))
  pairs(texts(plain, 6), texts(plain, 3))
}

fn each_indexed(check: fn(String, Int) -> Nil) -> Nil {
  use text <- list.each(texts(clustering, 3))
  list.each([-1, 0, 1, 2, 3, 4], check(text, _))
}

fn naive_matches(text: String, needle: String) -> List(Int) {
  let clusters = string.to_graphemes(text)
  let wanted = string.to_graphemes(needle)
  let size = list.length(wanted)
  clusters
  |> list.index_map(fn(_, index) { index })
  |> list.filter(fn(index) {
    wanted != [] && list.take(list.drop(clusters, index), size) == wanted
  })
}

fn naive_count(matches: List(Int), size: Int, from: Int) -> Int {
  case matches {
    [] -> 0
    [index, ..rest] if index < from -> naive_count(rest, size, from)
    [index, ..rest] -> 1 + naive_count(rest, size, index + size)
  }
}

fn naive_distance(a: List(String), b: List(String)) -> Int {
  case a, b {
    [], rest | rest, [] -> list.length(rest)
    [x, ..a_rest], [y, ..b_rest] if x == y -> naive_distance(a_rest, b_rest)
    [_, ..a_rest], [_, ..b_rest] ->
      1
      + int.min(
        naive_distance(a_rest, b_rest),
        int.min(naive_distance(a_rest, b), naive_distance(a, b_rest)),
      )
  }
}

pub fn index_reference_test() {
  use text, needle <- each_pair
  let matches = naive_matches(text, needle)
  assert str.index_of(text, needle) == list.first(matches)
  assert str.index_of_auto(text, needle) == list.first(matches)
  assert str.kmp_index_of(text, needle) == list.first(matches)
  assert str.sliding_index_of(text, needle) == list.first(matches)
  assert str.last_index_of(text, needle) == list.last(matches)
  assert str.contains(text, needle) == { matches != [] }
}

pub fn count_reference_test() {
  use text, needle <- each_pair
  let matches = naive_matches(text, needle)
  let size = list.length(string.to_graphemes(needle))
  assert str.count(text, needle, True) == list.length(matches)
  assert str.count(text, needle, False) == naive_count(matches, size, 0)
  assert str.kmp_search_all(text, needle) == matches
  assert str.sliding_search_all(text, needle) == matches
}

pub fn affix_reference_test() {
  use text, affix <- each_pair
  let clusters = string.to_graphemes(text)
  let wanted = string.to_graphemes(affix)
  let size = list.length(wanted)
  assert str.starts_with(text, affix) == { list.take(clusters, size) == wanted }
  assert str.ends_with(text, affix)
    == { list.take(list.reverse(clusters), size) == list.reverse(wanted) }
}

pub fn extraction_reference_test() {
  use text, n <- each_indexed
  let clusters = string.to_graphemes(text)
  let at = case n < 0 {
    True -> Error(Nil)
    False -> list.first(list.drop(clusters, n))
  }
  assert str.take(text, n) == string.concat(list.take(clusters, n))
  assert str.drop(text, n) == string.concat(list.drop(clusters, n))
  assert str.at(text, n) == at
  assert str.length(text) == list.length(clusters)
}

pub fn distance_reference_test() {
  let words = texts(["a", "b", "e\u{0301}"], 3)
  use a <- list.each(words)
  use b <- list.each(words)
  assert str.distance(a, b)
    == naive_distance(string.to_graphemes(a), string.to_graphemes(b))
}

pub fn prefix_table_reference_test() {
  use pattern <- list.each(texts(plain, 6))
  let clusters = string.to_graphemes(pattern)
  let borders =
    list.index_map(clusters, fn(_, index) {
      let prefix = list.take(clusters, index + 1)
      list.index_map(prefix, fn(_, size) { size })
      |> list.filter(fn(size) {
        list.take(prefix, size) == list.drop(prefix, index + 1 - size)
      })
      |> list.fold(0, int.max)
    })
  assert str.build_prefix_table(pattern) == borders
}

fn naive_split(text: String, separator: String, parts: Int) -> List(String) {
  case parts > 1, naive_matches(text, separator) {
    True, [index, ..] -> {
      let clusters = string.to_graphemes(text)
      let size = list.length(string.to_graphemes(separator))
      let rest = string.concat(list.drop(clusters, index + size))
      [
        string.concat(list.take(clusters, index)),
        ..naive_split(rest, separator, parts - 1)
      ]
    }
    _, _ -> [text]
  }
}

pub fn split_reference_test() {
  let pieces = ["a", "\u{0301}", "\r", "\n", "👩", "\u{1F3FD}"]
  use text <- list.each(texts(pieces, 3))
  use separator <- list.each(texts(pieces, 2))
  let halves = naive_split(text, separator, 2)
  let #(partition, replaced) = case halves {
    [before, after] -> #(#(before, separator, after), before <> "-" <> after)
    _ -> #(#(text, "", ""), text)
  }
  assert str.partition(text, separator) == partition
  assert str.replace_first(text, separator, "-") == replaced
  assert str.splitn(text, separator, 2) == halves
  assert str.splitn(text, separator, 4) == naive_split(text, separator, 4)
}
