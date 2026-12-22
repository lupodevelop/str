//// Thresholds used to choose a search strategy.
////
//// The values are fixed. They are public so that callers can apply the same
//// limits when they choose a strategy explicitly.

/// Returns True when the smart search (heuristic KMP/sliding selection)
/// is enabled by default. It is `False`: the heuristic is used only by
/// the `_auto` functions.
pub fn smart_search_enabled() -> Bool {
  False
}

/// Minimum pattern length (in grapheme clusters) at which KMP is preferred
pub fn kmp_min_pattern_len() -> Int {
  24
}

/// Threshold for "large" text lengths where KMP may be preferred
pub fn kmp_large_text_threshold() -> Int {
  50_000
}

/// Minimum pattern length to consider KMP on large texts
pub fn kmp_large_text_min_pat() -> Int {
  8
}

/// Multiplier for the longest border of a pattern. The search heuristic does not
/// use it: with this value it never changed the chosen strategy.
pub fn kmp_border_multiplier() -> Int {
  1
}
