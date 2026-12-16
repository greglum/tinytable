format_vector_escape <- function(vec, output = "latex", ...) {
  # Early returns for edge cases
  if (!is.character(vec) || length(vec) < 1L || isFALSE(output)) {
    return(vec)
  }

  # Define escape patterns for each output format
  escape_patterns <- list(
    latex = list(
      # LaTeX escaping code adapted from the `gt` package, published under MIT
      # https://github.com/rstudio/gt/
      # YEAR: 2018-2024
      # COPYRIGHT HOLDER: gt authors
      chars = c(
        "\\" = "\\textbackslash{}",
        "~" = "\\textasciitilde{}",
        "^" = "\\textasciicircum{}",
        "&" = "\\&",
        "%" = "\\%",
        "$" = "\\$",
        "#" = "\\#",
        "_" = "\\_",
        "{" = "\\{",
        "}" = "\\}"
      ),
      pattern = "[\\\\&%$#_{}~^]"
    ),
    html = list(
      chars = c(
        "&" = "&amp;",
        "<" = "&lt;",
        ">" = "&gt;"
      ),
      pattern = "[&<>]"
    ),
    typst = list(
      chars = c(
        "\\" = "\\\\",
        "<" = "\\<",
        ">" = "\\>",
        "*" = "\\*",
        "_" = "\\_",
        "@" = "\\@",
        "=" = "\\=",
        "-" = "\\-",
        "+" = "\\+",
        "/" = "\\/",
        "$" = "\\$",
        "#" = "\\#",
        "[" = "\\[",
        "]" = "\\]",
        "`" = "\\`",
        "~" = "\\~",
        "\"" = "\\\""
      ),
      pattern = "[\\\\<>*_@=+/\\$#\\[\\]\\-`~\"]"
    )
  )

  if (isTRUE(output == "latex")) {
    return(apply_escape_pattern(vec, escape_patterns$latex))
  } else if (isTRUE(output %in% c("html", "bootstrap", "tabulator"))) {
    enc <- Encoding(vec)
    if (any(enc == "bytes" | enc == "latin1")) {
      return(apply_escape_pattern(vec, escape_patterns$html))
    }
    hit <- grepl(escape_patterns$html$pattern, vec, perl = TRUE)
    if (!any(hit)) {
      return(vec)
    }
    sub <- vec[hit]
    orig_unknown <- enc[hit] == "unknown"
    sub <- gsub("&", "&amp;", sub, fixed = TRUE)
    sub <- gsub("<", "&lt;", sub, fixed = TRUE)
    sub <- gsub(">", "&gt;", sub, fixed = TRUE)
    fix_unknown <- orig_unknown & Encoding(sub) != "unknown"
    if (any(fix_unknown)) {
      enc_sub <- Encoding(sub)
      enc_sub[fix_unknown] <- "unknown"
      Encoding(sub) <- enc_sub
    }
    vec[hit] <- sub
    return(vec)
  } else if (isTRUE(output == "typst")) {
    return(apply_escape_pattern(vec, escape_patterns$typst))
  }

  return(vec)
}



apply_escape_pattern <- function(vec, pattern_info) {
  na_out <- is.na(vec)
  if (all(na_out)) {
    return(vec)
  }
  enc <- Encoding(vec)
  if (any(enc == "bytes" | enc == "latin1")) {
    vec_clean <- vec[!na_out]
    if (!any(grepl(pattern_info$pattern, vec_clean, perl = TRUE))) {
      return(vec)
    }
    m <- gregexpr(pattern_info$pattern, vec_clean, perl = TRUE)
    special_chars <- regmatches(vec_clean, m)
    lens <- lengths(special_chars)
    hit <- lens > 0L
    escaped_chars <- rep.int(list(character(0)), length(special_chars))
    if (any(hit)) {
      flat <- unlist(special_chars[hit], use.names = FALSE)
      escaped_flat <- unname(pattern_info$chars[flat])
      idx <- rep.int(which(hit), lens[hit])
      escaped_chars[hit] <- unname(split(escaped_flat, idx))
    }
    regmatches(vec_clean, m) <- escaped_chars
    vec[!na_out] <- vec_clean
    return(vec)
  }

  hit <- grepl(pattern_info$pattern, vec, perl = TRUE)
  if (!any(hit)) {
    return(vec)
  }

  vec_hit <- vec[hit]
  m <- gregexpr(pattern_info$pattern, vec_hit, perl = TRUE)
  special_chars <- regmatches(vec_hit, m)
  flat <- unlist(special_chars, use.names = FALSE)
  escaped_flat <- unname(pattern_info$chars[flat])
  idx <- rep.int(seq_along(special_chars), lengths(special_chars))
  regmatches(vec_hit, m) <- unname(split(escaped_flat, idx))
  vec[hit] <- vec_hit

  return(vec)
}
