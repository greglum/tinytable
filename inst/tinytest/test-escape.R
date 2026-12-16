source("helpers.R")
using("tinysnapshot")

dat <- data.frame(
  "LaTeX_Special" = c(
    "Dollars $",
    "Percent %",
    "Underscore _",
    "Backslash \\",
    "Hash #",
    "Ampersand &"
  ),
  "HTML_Special" = c(
    "<br>",
    "<sup>4</sup>",
    "<emph>blah</emph>",
    "&amp;",
    "&lt;",
    "&gt;"
  ),
  "Mixed_Content" = c(
    "$100 & <b>bold</b>",
    "50% & <i>italic</i>",
    "user_name & <code>code</code>"
  )
)

set.seed(1024) # reproducibility of html unique IDs
tab <- tt(dat) |> format_tt(escape = TRUE)
t <- expect_table(tab, formats = c("html"))
expect_snapshot_print(t[["html"]], "escape-latex.html")
tab <- tt(dat, escape = TRUE)
t <- expect_table(tab, formats = c("html"))
expect_snapshot_print(t[["html"]], "escape-latex.html")

tab <- tt(dat, escape = TRUE)
t <- expect_table(tab, formats = c("all", "html", "typst"))
expect_snapshot_print(t[["latex"]], "escape-simple.tex")
expect_snapshot_print(t[["html"]], "escape-simple.html")
expect_snapshot_print(t[["typst"]], "escape-simple.typ")

# escape columns
dat <- data.frame(
  "blah_blah_underscore" = 1:2,
  "dollar$sign" = 3:4,
  "percent%sign" = 5:6
)
tab <- tt(dat) |> format_tt(escape = TRUE)
t <- expect_table(tab, formats = c("latex", "html", "typst"))
expect_snapshot_print(t[["latex"]], "escape-latex_colnames.tex")
expect_snapshot_print(t[["html"]], "escape-latex_colnames.html")
expect_snapshot_print(t[["typst"]], "escape-latex_colnames.typ")

# Issue #150: avoid double escaping captions
tab <- tt(
  head(iris),
  caption = "Blah blah $100 & <b>bold</b> \\label{tab:blah-blah}"
)
t <- expect_table(tab, formats = c("latex", "html", "typst"))
expect_snapshot_print(t[["latex"]], "escape-issue150_caption.tex")
expect_snapshot_print(t[["html"]], "escape-issue150_caption.html")
# backslash should be escpaed in typst, so this breaks compile
# expect_snapshot_print(t[["typst"]], "escape-issue150_caption.typ")

tab <- mtcars[1:3, 1:4] |>
  setNames(c(
    "blah_blah_underscore",
    "dollar$sign",
    "percent%sign",
    "ampersand&sign"
  )) |>
  tt() |>
  format_tt(escape = TRUE) |>
  group_tt(j = list("foo_bar" = 1:2, "banana_fish" = 3:4))
t <- expect_table(tab, formats = c("latex", "html", "typst"))
expect_snapshot_print(t[["latex"]], "escape-issue150_caption_02.tex")
expect_snapshot_print(t[["html"]], "escape-issue150_caption_02.html")
expect_snapshot_print(t[["typst"]], "escape-issue150_caption_02.typ")

# Escape caption and notes
tab <- mtcars[1:3, 1:4] |>
  setNames(c(
    "blah_blah_underscore",
    "dollar$sign",
    "percent%sign",
    "ampersand&sign"
  )) |>
  tt(
    caption = "banana_fish $100 & <b>bold</b>",
    notes = list(
      "banana_fish $100 & <b>bold</b>",
      "b" = list(i = 1, j = 1:2, text = "banana_fish $100 & <b>bold</b>")
    )
  ) |>
  format_tt(escape = TRUE) |>
  group_tt(j = list("foo_bar" = 1:2, "banana_fish" = 3:4))
t <- expect_table(tab, formats = c("latex", "html", "typst"))
expect_snapshot_print(t[["latex"]], "escape-issue150_caption_03.tex")
expect_snapshot_print(t[["html"]], "escape-issue150_caption_03.html")
expect_snapshot_print(t[["typst"]], "escape-issue150_caption_03.typ")

# Vectorized escaping edge cases and single-pass substitution
f_esc <- tinytable:::format_vector_escape

html_in <- c("&amp; <tag>", "a > b & c", "clean", NA_character_, "")
html_exp <- c("&amp;amp; &lt;tag&gt;", "a &gt; b &amp; c", "clean", NA_character_, "")
for (fmt in c("html", "bootstrap", "tabulator")) {
  expect_identical(f_esc(html_in, output = fmt), html_exp)
}

expect_identical(
  f_esc(c("\\{a_b\\} & ~^%$#", "clean", NA_character_, ""), output = "latex"),
  c(
    "\\textbackslash{}\\{a\\_b\\textbackslash{}\\} \\& \\textasciitilde{}\\textasciicircum{}\\%\\$\\#",
    "clean",
    NA_character_,
    ""
  )
)

expect_identical(
  f_esc(c("\\<a*b_c>@=+-/$#[]`~\"", "clean", NA_character_), output = "typst"),
  c(
    "\\\\\\<a\\*b\\_c\\>\\@\\=\\+\\-\\/\\$\\#\\[\\]\\`\\~\\\"",
    "clean",
    NA_character_
  )
)

for (fmt in c("html", "latex", "typst", "markdown", FALSE)) {
  expect_identical(f_esc(character(0), output = fmt), character(0))
  expect_identical(f_esc(c(NA_character_, NA_character_), output = fmt), c(NA_character_, NA_character_))
  expect_identical(f_esc(c("plain", "123.45"), output = fmt), c("plain", "123.45"))
}
expect_identical(f_esc(c("$10 & <x>"), output = FALSE), c("$10 & <x>"))
expect_identical(f_esc(c("$10 & <x>"), output = "markdown"), c("$10 & <x>"))

fac <- factor(c("a & b", "$10", NA))
expect_identical(f_esc(fac, output = "html"), fac)
expect_identical(f_esc(c(1.5, NA_real_), output = "latex"), c(1.5, NA_real_))
expect_identical(f_esc(list("a & b", 1L), output = "typst"), list("a & b", 1L))

nv <- c(k1 = "caf\u00e9 & $1", k2 = "clean", k3 = NA_character_)
expect_identical(f_esc(nv, output = "html"), c(k1 = "caf\u00e9 &amp; $1", k2 = "clean", k3 = NA_character_))
expect_identical(f_esc(nv, output = "latex"), c(k1 = "caf\u00e9 \\& \\$1", k2 = "clean", k3 = NA_character_))

cm <- matrix(
  c("1 & 2", "clean", NA_character_, "<x> $5"),
  nrow = 2L,
  dimnames = list(c("r1", "r2"), c("c1", "c2"))
)
expect_identical(
  f_esc(cm, output = "html"),
  matrix(
    c("1 &amp; 2", "clean", NA_character_, "&lt;x&gt; $5"),
    nrow = 2L,
    dimnames = list(c("r1", "r2"), c("c1", "c2"))
  )
)
expect_identical(
  f_esc(cm, output = "latex"),
  matrix(
    c("1 \\& 2", "clean", NA_character_, "<x> \\$5"),
    nrow = 2L,
    dimnames = list(c("r1", "r2"), c("c1", "c2"))
  )
)

# Mixed bytes + invalid UTF-8 inputs preserve whole-vector byte matching
b_clean <- "plain\xff"
Encoding(b_clean) <- "bytes"
b_raw <- "a\xff & b $ c"
mixed_vec <- c(b_clean, b_raw)
for (fmt in c("html", "bootstrap", "tabulator")) {
  out <- f_esc(mixed_vec, output = fmt)
  exp <- c(b_clean, "a\xff &amp; b $ c")
  Encoding(exp) <- c("bytes", "bytes")
  expect_identical(out, exp)
}
out_latex <- f_esc(mixed_vec, output = "latex")
exp_latex <- c(b_clean, "a\xff \\& b \\$ c")
Encoding(exp_latex) <- c("bytes", "bytes")
expect_identical(out_latex, exp_latex)

out_typst <- f_esc(mixed_vec, output = "typst")
exp_typst <- c(b_clean, "a\xff & b \\$ c")
Encoding(exp_typst) <- c("bytes", "bytes")
expect_identical(out_typst, exp_typst)

u8_clean <- "caf\xc3\xa9 clean"
Encoding(u8_clean) <- "UTF-8"
b_hit <- "a\xff & b $ c"
Encoding(b_hit) <- "bytes"
mixed_u8_bytes <- c(u8_clean, b_hit)
bytes_expected <- list(
  html = "a\xff &amp; b $ c",
  bootstrap = "a\xff &amp; b $ c",
  tabulator = "a\xff &amp; b $ c",
  latex = "a\xff \\& b \\$ c",
  typst = "a\xff & b \\$ c"
)
for (fmt in names(bytes_expected)) {
  out_u8_bytes <- f_esc(mixed_u8_bytes, output = fmt)
  expect_identical(Encoding(out_u8_bytes), c("bytes", "bytes"))
  expect_identical(charToRaw(out_u8_bytes[1]), charToRaw(u8_clean))
  exp_b <- c(u8_clean, bytes_expected[[fmt]])
  Encoding(exp_b) <- c("bytes", "bytes")
  expect_identical(out_u8_bytes, exp_b)
}

# latin1 strings match regmatches baseline encoding under the active locale
lat1 <- "caf\xe9 & tea <x>"
Encoding(lat1) <- "latin1"
ref_html <- lat1
m_lat1 <- gregexpr("[&<>]", ref_html, perl = TRUE)
regmatches(ref_html, m_lat1) <- lapply(
  regmatches(ref_html, m_lat1),
  function(cs) unname(c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;")[cs])
)
for (fmt in c("html", "bootstrap", "tabulator")) {
  out_lat1 <- f_esc(lat1, output = fmt)
  expect_identical(out_lat1, ref_html)
  expect_identical(Encoding(out_lat1), Encoding(ref_html))
}

lat_clean <- "caf\xe9 clean"
Encoding(lat_clean) <- "latin1"
u8_hit <- "caf\xc3\xa9 & <x> $5"
Encoding(u8_hit) <- "UTF-8"
mixed_lat_u8 <- c(lat_clean, u8_hit)
lat_pats <- list(
  html = list(chars = c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;"), pattern = "[&<>]"),
  bootstrap = list(chars = c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;"), pattern = "[&<>]"),
  tabulator = list(chars = c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;"), pattern = "[&<>]"),
  latex = list(
    chars = c("\\" = "\\textbackslash{}", "~" = "\\textasciitilde{}", "^" = "\\textasciicircum{}",
              "&" = "\\&", "%" = "\\%", "$" = "\\$", "#" = "\\#", "_" = "\\_", "{" = "\\{", "}" = "\\}"),
    pattern = "[\\\\&%$#_{}~^]"
  ),
  typst = list(
    chars = c("\\" = "\\\\", "<" = "\\<", ">" = "\\>", "*" = "\\*", "_" = "\\_", "@" = "\\@",
              "=" = "\\=", "-" = "\\-", "+" = "\\+", "/" = "\\/", "$" = "\\$", "#" = "\\#",
              "[" = "\\[", "]" = "\\]", "`" = "\\`", "~" = "\\~", "\"" = "\\\""),
    pattern = "[\\\\<>*_@=+/\\$#\\[\\]\\-`~\"]"
  )
)
for (fmt in names(lat_pats)) {
  ref_mix <- mixed_lat_u8
  m_mix <- gregexpr(lat_pats[[fmt]]$pattern, ref_mix, perl = TRUE)
  regmatches(ref_mix, m_mix) <- lapply(
    regmatches(ref_mix, m_mix),
    function(cs) vapply(cs, function(ch) lat_pats[[fmt]]$chars[[ch]], character(1))
  )
  out_mix <- f_esc(mixed_lat_u8, output = fmt)
  expect_identical(out_mix, ref_mix)
  expect_identical(Encoding(out_mix), Encoding(ref_mix))
  expect_identical(lapply(out_mix, charToRaw), lapply(ref_mix, charToRaw))
}

# Mixed UTF-8 and unknown encoding tags preserve original Encoding()
u8_item <- "caf\xc3\xa9 & tea"
Encoding(u8_item) <- "UTF-8"
for (fmt in c("html", "bootstrap", "tabulator")) {
  out_ascii_mix <- f_esc(c(u8_item, "plain & ascii"), output = fmt)
  expect_identical(Encoding(out_ascii_mix), c("UTF-8", "unknown"))
  expect_identical(out_ascii_mix, c(
    `Encoding<-`("caf\xc3\xa9 &amp; tea", "UTF-8"),
    "plain &amp; ascii"
  ))
}
if (isTRUE(l10n_info()[["UTF-8"]])) {
  unk_item <- "caf\xc3\xa9 & b <c>"
  Encoding(unk_item) <- "unknown"
  mixed_u8_unk <- c(u8_item, unk_item)
  exp_unk <- "caf\xc3\xa9 &amp; b &lt;c&gt;"
  Encoding(exp_unk) <- "unknown"
  for (fmt in c("html", "bootstrap", "tabulator")) {
    out_mix <- f_esc(mixed_u8_unk, output = fmt)
    expect_identical(Encoding(out_mix), c("UTF-8", "unknown"))
    expect_identical(
      out_mix,
      c(`Encoding<-`("caf\xc3\xa9 &amp; tea", "UTF-8"), exp_unk)
    )
  }
}
