# The no-break spaces the package writes in its notes, titles and
# headers (U+00A0): on both sides of "=", "<", ">", "\u2264" and "\u2265"
# ("N = 159", "p < .05", "CI = confidence interval"), and between
# "Valeur" and "p" in French. An expected string is written with plain
# spaces, so that it stays readable, and passed through `nb()`, which
# applies the same rule: the expectation stays exact.
nb <- function(x) {
  x <- gsub(" ([=<>\u2264\u2265]) ", "\u00a0\\1\u00a0", x)
  gsub("\\b([Vv]aleurs?) p\\b", "\\1\u00a0p", x, perl = TRUE)
}
