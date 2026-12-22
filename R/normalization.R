# German-specific transliteration (mirrors the historical dyn_comparator()
# approach): umlaut expansion + accent stripping + lowercasing. No
# non-alphanumeric stripping yet -- see nk_plain()/nk_street() for that.
nk <- function(expr) {
  sprintf(
    paste0(
      "lower(strip_accents(",
      "replace(replace(replace(replace(replace(replace(replace(",
      "%s, '\u00e4','ae'), '\u00f6','oe'), '\u00fc','ue'), '\u00df','ss'), '\u00c4','Ae'), '\u00d6','Oe'), '\u00dc','Ue')",
      "))"
    ),
    expr
  )
}

# nk() + stripping all non-alphanumeric characters. Used wherever two
# strings should be compared as plain normalized keys (place names, house
# numbers) without any further domain-specific reduction.
nk_plain <- function(expr) {
  sprintf("regexp_replace(%s, '[^a-z0-9]', '', 'g')", nk(expr))
}

# Street normalization:
#   1. nk() handles umlauts+accents+lower ("strasse/stra\u00dfe" spellings)
#   2. Reduce strasse/weg at WORD BOUNDARIES (\b)
#   3. Strip all non-alphanumeric chars
nk_street <- function(expr) {
  reduced <- sprintf(
    "regexp_replace(regexp_replace(%s, 'strasse\\b', 'x', 'g'), 'weg\\b', 'y', 'g')",
    nk(expr)
  )
  sprintf("regexp_replace(%s, '[^a-z0-9]', '', 'g')", reduced)
}

# Street tokenization for token-based matching: nk(), expand "str" and
# split glued suffixes ("frankstrasse" -> "frank strasse"), then split on
# non-alphanumerics. Returns a SQL list of tokens (may contain '').
nk_tokens <- function(expr) {
  expanded <- sprintf(
    "regexp_replace(%s, '([a-z]?)str\\b', '\\1strasse', 'g')",
    nk(expr)
  )
  split <- sprintf(
    "regexp_replace(%s, '([a-z])(strasse|weg|platz|allee|gasse)\\b', '\\1 \\2', 'g')",
    expanded
  )
  sprintf(
    "string_split(trim(regexp_replace(%s, '[^a-z0-9]+', ' ', 'g')), ' ')",
    split
  )
}
