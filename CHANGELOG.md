# Changelog

All notable changes to this project are documented in this file.

## [2.2.0] - 2026-12-22

No signature changes. Results change only where listed under Fixed. Slugs of
texts with the letters listed there differ from the ones made by 2.1.1: check
any slug you have stored before regenerating it.

### Performance

- `ascii_fold`, `slugify` and the `to_*_case` functions read the text once instead of once per table entry. Short titles are much faster, most of all on Erlang. On JavaScript, long texts with many accents are somewhat slower.
- `index_of`, `last_index_of`, `contains` and `count` return at once when the needle is absent, and no longer copy the text at each position. Repetitive texts no longer take seconds on JavaScript.
- `starts_with`, `ends_with`, `take`, `drop`, `at` and `length` no longer split the whole text into graphemes when they do not need to.
- `index_of_auto`, `count_auto` and `choose_search_strategy` no longer build a prefix table to choose the algorithm.
- `build_prefix_table` and `build_kmp_maps` run in linear time.
- `distance` and `similarity` skip the parts that the two strings share at both ends.

### Fixed

- The package compiles with every `gleam_stdlib` version it declares. Before, it needed 0.69.0 or later.
- `is_ascii` returns `True` for text that contains `\r\n`.
- `slugify_opts` trims separators longer than one character: `"Hello World!"` with `"--"` gives `"hello--world"`, not `"hello--world--"`.
- On Erlang, `ascii_fold` and `slugify` convert letters followed by extra combining marks, joiners or emoji modifiers, as they already did on JavaScript.
- `ascii_fold`, `slugify` and the `to_*_case` functions convert every letter from U+00C0 to U+017F, and `ẞ`. `slugify("Tōkyō")` gives `"tokyo"`, not `"t-ky"`. `ascii_fold_no_decompose` converts the same letters, `Ž` and `ž` included.
- `partition`, `splitn` and `replace_first` never cut a grapheme in two, and on JavaScript an empty separator no longer matches. The check makes them slower on large texts.
- `slugify_opts` with `preserve_unicode` trims a leading separator followed by a combining mark on JavaScript.
- `camel_to_snake` and `pascal_to_snake` split after a digit: `"user2Name"` gives `"user2_name"`.
- `snake_to_camel` keeps leading underscores: `"_private_name"` gives `"_privateName"`.

### Documentation

- `slugify_opts`: a `max_len` of `0` means no limit, as it always did.
- `truncate`: explained when the result can exceed `max_len`.
- `truncate_default`, `truncate_strict`, `to_snake_case`, `swapcase` and the search thresholds: descriptions match the behaviour.

Contributed by: Daniele (`lupodevelop`)

---

## [2.1.1] - 2026-04-22

### Documentation

- **`similarity`**: documented the formula (normalized Levenshtein:
  `1.0 - distance(a, b) / max(len(a), len(b))`). Added edge-case examples
  (`""` / `""` → 1.0, fully different → 0.0).
- **`ascii_fold_no_decompose`**: explained when to use it vs `ascii_fold` —
  skips NFD decomposition, applies only the precomposed replacement table.
  Added concrete examples.
- **`strip`**: clarified that `chars` is a **set of graphemes**, not a
  literal substring (analogous to Python's `str.strip`).
- **`slugify_opts`**: documented that `max_len: -1` means no limit;
  `max_len: 0` produces an empty string. Added examples for all options.
- **`chars`**: promoted the experimental warning to be more prominent —
  function may produce incorrect results on complex Unicode sequences.
  Directs users to `chars_stdlib` for correctness.
- **`pascal_to_snake`**: noted explicitly that it is an alias for
  `camel_to_snake` with identical behaviour.
- **README**: fixed `fill` example — was showing string `"both"` instead
  of the `Both` type constructor.

---

## [2.1.0] - 2026-03-31

### Added

- `is_mixed_case`: validation function to check if a string contains both uppercase and lowercase characters.
- Dedicated case converters: `camel_to_snake`, `pascal_to_snake`, `snake_to_camel`, `snake_to_pascal` that don't aggressively strip non-alphanumeric characters.

### Changed

- Updated `gleam_stdlib` usage to comply with latest versions:
    - Replaced deprecated `list.range` with `int.range` for improved performance and zero-warning compilation.
    - Optimized string building in `repeat_str` by replacing basic concatenation with `gleam/string_tree`.
- Enhanced `words` to handle additional Unicode whitespace characters (non-breaking space, en-space, em-space, thin space, zero-width space, ideographic space).

---

## [2.0.1] - 2026-02-28

### Fixed

- **`truncate_with_flag`**: text that already fits within `max_len` was still being truncated when `text_len + suffix_len > max_len`. For example `truncate("Hello!", 8, "...")` returned `"Hello..."` instead of `"Hello!"`. The suffix is now only appended when the text is actually cut.
- **`starts_with_any` / `ends_with_any`**: used the stdlib's byte-level `string.starts_with`/`string.ends_with` instead of the library's grapheme-aware versions, causing incorrect matches on strings with combining marks (e.g. `"e\u{0301}"` would wrongly match prefix `"e"`).
- **`center` doc comment**: stated "left side receives more" but the implementation gives more padding to the right side. Comment corrected.

### Changed

- **`find_emoji_index`**: removed unused `start` parameter that was always passed as `0`, simplified the internal loop.
- **`repeat_str`**: replaced `list.range` + `list.fold` with a direct recursive loop to avoid an intermediate list allocation.

### Tests

- Added regression tests for the `truncate` noop case, grapheme-aware `starts_with_any`/`ends_with_any`, and `center` right-bias.

### Documentation

- Updated examples and documentation to reflect the 2.0 public API and clean up outdated snippets.

Contributed by: Daniele (`lupodevelop`)

---

## [2.0.0] - 2026-01-24

### Major Release — Unified API

This release completes the migration to a **single-module architecture**, providing a simpler, more intuitive API while maintaining all existing functionality.

### Breaking Changes

- **Module consolidation**: `str/core`, `str/extra`, and `str/tokenize` are now internal. Import `import str` instead.
- **Removed deprecated public APIs** from `str/core`, `str/extra`, and `str/tokenize`.
- **Type re-exports**: `SearchStrategy` and `FillPosition` types are now exported directly from `str`.

### Added

- **Unified entry point**: All functions are now accessible via `import str`.
- **New `str/advanced` module** for power users who need fine-grained control:
  - `build_kmp_maps/1` — Build KMP prefix/lookup maps for a pattern.
  - `kmp_search_all_with_maps/3` — KMP search with pre-built maps.
  - `kmp_index_of_with_maps/4` — KMP index with pre-built maps.
  - `kmp_index_of/2`, `kmp_search_all/2` — Direct KMP algorithm access.
  - `sliding_index_of/2`, `sliding_search_all/2` — Direct sliding-window access.
  - `choose_search_strategy/2` — Expose the library's heuristic chooser.
- **Alias functions** for clarity:
  - `index_of_simple/2` — Explicit simple/stable implementation.
  - `count_simple/3` — Explicit simple/stable implementation.
- **Re-exported types** from main module:
  - `str.SearchStrategy` with constructors `str.Kmp`, `str.Sliding`.
  - `str.FillPosition` with constructors `str.Left`, `str.Right`, `str.Both`.

### Changed

- **Default search behavior**: `index_of/2` and `count/3` remain simple/stable implementations. Use `index_of_auto/2` and `count_auto/3` for heuristic-based auto-optimization.
- **Internal restructure**: Implementation details moved to `str/internal/*` modules.
- **Improved documentation**: Module-level docs with comprehensive examples.

### Deprecated

- **`str/core`, `str/extra`, `str/tokenize`**: These modules are now internal. All public APIs have been moved to `str` or `str/advanced`.

### Notes

- Zero OTP dependencies maintained.
- Grapheme-aware behavior unchanged.

Contributed by: Daniele (`lupodevelop`)

---

## [1.3.0] - 2026-01-09
### Deprecated
- Deprecated public APIs in internal modules (`str/core`, `str/extra`, and `str/tokenize`) in
  preparation for the upcoming 2.0.0 release. These functions have `@deprecated` annotations
  and will be consolidated under the unified `str` module in 2.0.0. The public convenience
  module `str.gleam` itself remains the recommended entry point and is not deprecated.

### Notes
- You may see deprecation warnings when running tests or building the project; these
  warnings are intentional and indicate that the APIs have been marked for migration
  to the unified `str` module in the next major release.

## [1.2.3] - 2026-01-08
### Changed
- Replaced `escape_html` implementation with `houdini.escape` for faster,
  allocation-friendly HTML escaping.
- Replaced `unescape_html` with `odysseus.unescape` for comprehensive HTML
  entity unescaping (named entities, numeric decimal and hex entities).
- Added dependencies: `houdini`, `odysseus`.

### Tests
- Added tests for HTML escape/unescape and numeric entities (decimal and hex).

Contributed by: Daniele (`lupodevelop`)
Suggested by: Louis Pilfold (`@lpil`)

Suggested by: NNB (`@NNBnh`)
Suggested change: updated README logo pointer to use the raw.githubusercontent URL
(pointing to the repository commit) so the logo is resolvable on Hexdocs.

## [1.2.2] - 2026-01-05
### Added
- Added internal helper `grapheme_len/1` (internal) to centralize grapheme cluster length computation and avoid repetitive `string.to_graphemes |> list.length` patterns.
- **Experimental:** Implemented two substring search strategies optimized for different workloads:
  - **KMP (Knuth–Morris–Pratt)**: prefix-table based search with both full-search (`kmp_search_all`) and early-exit index (`kmp_index_of`) variants. Good performance on long or highly repetitive patterns.
  - **Sliding-match**: a non-allocating sliding-window matcher (`sliding_search_all`) with an early-exit index variant (`sliding_index_of`). Often fastest for short, non-repetitive patterns.
- **Experimental, opt-in APIs:** `index_of_auto` and `count_auto` — heuristic-based automatic selection between KMP and Sliding (experimental; disabled by default). Added explicit APIs for deterministic control: `index_of_strategy` and `count_strategy` (accept `core.Kmp` or `core.Sliding`).
- Added `src/str/config.gleam` with tunable thresholds (`kmp_min_pattern_len`, `kmp_large_text_threshold`, `kmp_large_text_min_pat`, `kmp_border_multiplier`) to allow projects to control heuristic behavior.

### Style
- Replaced direct grapheme-length patterns with `grapheme_len/1` where appropriate to improve readability and maintainability.

### Tests
- Added tests verifying grapheme-aware length behavior (ASCII, combining marks, ZWJ emoji sequences, regional flags, and long ASCII strings).
- Added unit tests for KMP, Sliding, heuristic chooser, and explicit strategy APIs (`test/str_kmp_test.gleam`, `test/str_sliding_test.gleam`, `test/str_strategy_test.gleam`, `test/str_auto_test.gleam`, `test/str_strategy_explicit_test.gleam`). All tests pass locally (355 passed at time of change).

### Performance & Benchmarking
- Added BEAM-native benchmark harness (`scripts/bench_beam.erl`) and Python micro-benchmark (`scripts/bench_kmp.py`) to evaluate algorithmic trade-offs on the VM. The BEAM harness now records `max_border` (prefix-table max) in CSV output to help heuristic tuning.
- Micro-optimizations: converted `prefix_eq_list` and `sliding_index_loop` to iterative implementations and removed redundant list reversals in KMP prefix table construction (also reduced `list.last` usage by tracking `k`), lowering per-iteration overhead and improving BEAM measurements.
- Observed behavior from benchmarks:
  - KMP performs very well on long and highly repetitive patterns (it no longer exhibits the prior pathological slowdown after optimizations).
  - Sliding wins on short, largely random patterns.
  - `index_of_auto` remains heuristic and may choose a non-optimal algorithm for some inputs — explicit strategy APIs are recommended for performance-critical code.

### Fixed
- Made `remove_prefix`, `remove_suffix`, `ensure_prefix` and `ensure_suffix` grapheme-aware to avoid splitting multi-codepoint graphemes (emoji, combining sequences); added tests to cover these cases.

Contributed by: Daniele (`lupodevelop`)

## [1.2.1] - 2026-01-02
### Fixed
- Made `repeat_str/2` iterative to avoid deep recursion and improve performance on large repetition counts.
- Fixed `wrap_at/2` to measure word lengths using grapheme clusters to avoid splitting emoji and other multi-codepoint graphemes.
- Replaced several `string.length(part) == 0` checks with `string.is_empty(part)` for clarity.

### Performance
- Optimized `find_common_prefix` to accept pre-segmented grapheme lists (`List(List(String))`) to avoid repeated `string.to_graphemes` conversions and expensive string concatenation/drop operations in recursive calls, reducing allocations and improving performance on lists of long strings (contributed by Miao `lemorage`).


### Tests
- Added `wrap_at_emoji_grapheme_test` to verify grapheme-aware wrapping behavior.

### Style
- Ran `gleam format` to normalize formatting.

Contributed by: Daniele (`lupodevelop`), Miao (`lemorage`)

## [1.2.0] - 2025-12-20
### Changed
- `reverse/1` now uses the BEAM stdlib grapheme segmentation (`string.to_graphemes`) for better Unicode correctness and consistency across the library.

### Performance
- Optimized `count/3` internals to avoid repeated `list.length` calls inside recursive loops, improving performance on long strings.

### CI
- Pinned Gleam version in CI and fixed build cache path/key for more reproducible and faster runs.

Contributed by: Daniele (`lupodevelop`)


## [1.1.1] - 2025-11-30
### Fixed
- Robustness fixes for grapheme-aware utilities; resolved parity issues in `ends_with/2` for complex ZWJ sequences.

### Performance
- Minor optimizations and safe fast-paths for ASCII suffix handling.

### Documentation
- Minor clarifications in the tokenizer documentation.

### Tests
- Updated tests covering emoji/ZWJ and tokenization edge cases.

Contributed by: Daniele (`lupodevelop`)


## [1.1.0] - 2025-11-30
### Added
- `length(text)` — grapheme-aware length function returning the number of grapheme clusters. Correctly counts emoji, combining sequences, flags, and other multi-codepoint graphemes.
- `contains(text, needle)` — grapheme-aware substring search returning `True` if `needle` is found in `text`.
- `starts_with(text, prefix)` — returns `True` if `text` starts with `prefix` on grapheme boundaries.
- `ends_with(text, suffix)` — returns `True` if `text` ends with `suffix` on grapheme boundaries.
- `is_empty(text)` — returns `True` if `text` is an empty string.

### Tests
- Comprehensive tests for all new functions covering ASCII, combining marks, ZWJ emoji sequences, skin-tone modifiers, regional indicator flags, edge cases (empty strings, long needles, etc.).

Contributed by: Daniele (`lupodevelop`)

## [1.0.1] - 2025-11-28
- Improvement: Optimized the `index_of` and `last_index_of` functions to avoid repeated calls to `list.length` while matching grapheme clusters. This reduces overhead on long strings and improves search performance.

Contributed by: Miao (`lemorage`) — commit `63a2b0c` (merged in PR #2)

Note: The test suite has been run and all tests pass.

## [1.0.0] - Initial release
- Initial release of the package.

