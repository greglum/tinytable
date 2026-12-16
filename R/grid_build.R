# =============================================================================
# UTILITY FUNCTIONS
# =============================================================================

#' Create a grid line with specified character
#' @keywords internal
#' @noRd
grid_create_line <- function(width_cols, char = "-") {
  paste0("+", paste(strrep(char, width_cols), collapse = "+"), "+")
}


# =============================================================================
# DATA EXTRACTION FUNCTIONS
# =============================================================================

#' Extract colspan information from table styling
#' @keywords internal
#' @noRd
extract_colspan_info <- function(x) {
  if (!inherits(x, "tinytable") || nrow(x@style) == 0) {
    return(NULL)
  }

  sty <- x@style
  colspan_info <- sty[
    !is.na(sty$colspan) & sty$colspan > 1,
    c("i", "j", "colspan")
  ]

  if (nrow(colspan_info) == 0) {
    return(NULL)
  }

  return(colspan_info)
}

#' Check if a cell is part of a colspan
#' @keywords internal
#' @noRd
is_colspan_cell <- function(i, j, colspan_info, header) {
  if (is.null(colspan_info)) {
    return(FALSE)
  }

  data_row_idx <- if (header) i - 1 else i
  if (data_row_idx <= 0) {
    return(FALSE)
  }

  any(colspan_info$i == data_row_idx & colspan_info$j == j)
}

# =============================================================================
# WIDTH CALCULATION FUNCTIONS
# =============================================================================

#' Adjust column widths for colspan cells
#' @keywords internal
#' @noRd
adjust_colspan_widths <- function(tab, width_cols, colspan_info, header) {
  if (is.null(colspan_info)) {
    return(width_cols)
  }

  for (idx in seq_len(nrow(colspan_info))) {
    i_row <- colspan_info[idx, "i"]
    j_col <- colspan_info[idx, "j"]
    colspan <- colspan_info[idx, "colspan"]

    # Get the actual row index in the tab matrix
    tab_row_idx <- if (header) i_row + 1 else i_row

    # Skip if row index is invalid (negative indices are used for group headers)
    if (tab_row_idx <= 0 || tab_row_idx > nrow(tab) || j_col <= 0 || j_col > ncol(tab)) {
      next
    }
      # Get content width of the colspan cell
      content_width <- tab[tab_row_idx, j_col]

      # Calculate current total width of spanned columns
      spanned_cols <- j_col:(j_col + colspan - 1)
      spanned_cols <- spanned_cols[spanned_cols <= length(width_cols)]
      current_total_width <- sum(width_cols[spanned_cols]) +
        length(spanned_cols) -
        1

      # Expand columns if content is longer than current width
      if (content_width > current_total_width) {
        extra_width <- content_width - current_total_width
        width_per_col <- extra_width / length(spanned_cols)

        for (col in spanned_cols) {
          width_cols[col] <- width_cols[col] + ceiling(width_per_col)
        }
      }
  }

  return(width_cols)
}

#' Adjust column widths for group headers
#' @keywords internal
#' @noRd
adjust_group_widths <- function(x, width_cols) {
  # Handle column groups using @group_data_j
  if (nrow(x@group_data_j) > 0) {
    # Process each header row to extract column spans
    for (row_idx in seq_len(nrow(x@group_data_j))) {
      group_row <- as.character(x@group_data_j[row_idx, ])
      spans <- parse_group_spans(group_row)

      # Adjust widths for each span
      for (span_idx in seq_len(nrow(spans))) {
        group_cols <- spans$start[span_idx]:spans$end[span_idx]
        g_len <- ansi_nchar(spans$label[span_idx]) + 2
        # Space available to the spanning cell includes absorbed separators
        c_len <- sum(width_cols[group_cols]) + length(group_cols) - 1

        if (g_len > c_len) {
          width_cols[group_cols] <- width_cols[group_cols] +
            ceiling((g_len - c_len) / length(group_cols))
        }
      }
    }
  }

  # Handle row groups (they span entire table width)
  if (nrow(x@group_data_i) > 0) {
    # Check labels in first column of group data
    if (ncol(x@group_data_i) >= 1) {
      labels <- x@group_data_i[, 1]
      for (label in labels) {
        if (!is.na(label) && ansi_nchar(label) > 0) {
          g_len <- ansi_nchar(label) + 2
          # Total table width including separators
          c_len <- sum(width_cols) + length(width_cols) - 1
          if (g_len > c_len) {
            # Distribute extra width across all columns
            extra_width <- ceiling((g_len - c_len) / length(width_cols))
            width_cols <- width_cols + extra_width
          }
        }
      }
    }
  }

  return(width_cols)
}

#' Calculate all column widths including colspan and group adjustments
#' @keywords internal
#' @noRd
calculate_column_widths <- function(tab, x, header, width_cols) {
  colspan_info <- extract_colspan_info(x)

  # Mark colspan cells once instead of rescanning colspan_info for every cell.
  # Rows in colspan_info use body indices; tab includes the header when present.
  if (!is.null(colspan_info)) {
    excluded <- matrix(FALSE, nrow = nrow(tab), ncol = ncol(tab))
    tab_i <- colspan_info$i + as.integer(header)
    tab_j <- colspan_info$j
    valid <- !is.na(tab_i) & !is.na(tab_j) &
      tab_i > 0L & tab_i <= nrow(tab) & tab_j > 0L & tab_j <= ncol(tab)
    if (any(valid)) {
      excluded[cbind(tab_i[valid], tab_j[valid])] <- TRUE
    }
  }

  # Calculate basic widths excluding colspan cells.
  for (j in seq_len(ncol(tab))) {
    keep <- if (is.null(colspan_info)) NULL else !excluded[, j]
    if (!is.null(keep) && any(keep)) {
      width_cols[j] <- max(tab[keep, j])
    } else {
      width_cols[j] <- max(tab[, j])
    }
  }

  # Adjust for colspan cells
  width_cols <- adjust_colspan_widths(tab, width_cols, colspan_info, header)

  # Adjust for group headers
  if (inherits(x, "tinytable")) {
    width_cols <- adjust_group_widths(x, width_cols)
  }

  return(width_cols)
}


# =============================================================================
# TABLE BUILDING FUNCTIONS
# =============================================================================

#' Pad table cells to match column widths
#' @keywords internal
#' @noRd
pad_table_cells <- function(tab, width_cols, nc_mat) {
  if (nrow(tab) == 0L || ncol(tab) == 0L) return(tab)
  for (j in seq_len(ncol(tab))) {
    pad <- strrep(" ", pmax.int(0L, width_cols[j] - nc_mat[, j]))
    tab[, j] <- paste0(tab[, j], pad)
  }
  return(tab)
}

#' Format table rows with proper separators
#' @keywords internal
#' @noRd
format_table_rows <- function(tab, x, header, width_cols, cols) {
  nr <- nrow(tab)
  nc <- ncol(tab)
  if (nr == 0L || nc == 0L) return(character(0))

  # Get vertical line character - use "|" if enabled, space if disabled
  vline_char <- if (inherits(x, "tinytable") && isTRUE(x@grid_vline)) {
    "|"
  } else if (inherits(x, "tinytable") && !isTRUE(x@grid_vline)) {
    " " # Use space if vertical lines are disabled
  } else {
    "|" # Default fallback
  }

  # Use vertical line character for borders
  left_border <- vline_char
  right_border <- vline_char

  # Get group row indices if available
  group_rows <- if (inherits(x, "tinytable")) x@group_index_i else integer(0)
  if (header) {
    group_rows <- group_rows + 1 # Header adds one row at the top
  }

  body <- paste0(left_border, do.call(paste, c(cols, list(sep = vline_char))), right_border)

  candidates <- if (length(group_rows) > 0L) intersect(group_rows, seq_len(nr)) else integer(0)
  for (row_idx in candidates) {
    row_data <- tab[row_idx, ]
    if (isTRUE(ansi_nchar(trimws(row_data[1L])) > 0) && all(trimws(row_data[-1L]) == "")) {
      total_width <- sum(width_cols) + length(width_cols) - 1
      padding_needed <- pmax.int(0L, total_width - ansi_nchar(row_data[1L]))
      body[row_idx] <- paste0(left_border, row_data[1L], strrep(" ", padding_needed), right_border)
    }
  }

  return(body)
}

#' Assemble final table string with borders
#' @keywords internal
#' @noRd
assemble_table_string <- function(body, header, width_cols, x = NULL) {
  # Get line characters - use hardcoded values
  if (!is.null(x) && inherits(x, "tinytable")) {
    hline_char <- if (isTRUE(x@grid_hline)) "-" else NULL
    hline_header_char <- if (isTRUE(x@grid_hline_header)) "=" else NULL
  } else {
    hline_char <- "-"
    hline_header_char <- "="
  }

  # Create rule lines only if enabled; NULL parts drop out of c() below
  rule_head <- if (!is.null(hline_header_char)) {
    grid_create_line(width_cols, hline_header_char)
  } else {
    NULL
  }

  rule_line <- if (!is.null(hline_char)) {
    grid_create_line(width_cols, hline_char)
  } else {
    NULL
  }

  tab <- c(
    "\n",
    rule_line,
    if (header) c(body[1], rule_head, body[-1]) else body,
    rule_line,
    "\n"
  )

  return(paste(tab, collapse = "\n"))
}

# =============================================================================
# MAIN FUNCTION
# =============================================================================

build_eval_grid <- function(x, width_cols = NULL, ...) {
  is_matrix <- is.matrix(x)
  if (is_matrix) {
    tab <- x
  } else {
    tab <- x@data_body
  }

  if (is.null(width_cols)) {
    width_cols <- x@width_cols
  }

  is_tt <- !is_matrix && inherits(x, "tinytable")
  hs <- if (is_tt) attr(x@style_other, "has_style", exact = TRUE) else NULL
  has_style_entries <- is_tt && nrow(x@style) > 0L && (is.null(hs) || length(hs) != nrow(x@style_other) || any(hs))

  # Apply text styling before padding (for non-matrix formats)
  if (has_style_entries) {
    x <- style_grid_body(x)
    tab <- x@data_body
  }

  tthead <- inherits(x, "tinytable") && isTRUE(x@nhead > 0)
  if (length(colnames(x)) != 0 || tthead) {
    tab <- as.matrix(tab)
    tab <- base::rbind(colnames(x), tab)
    header <- TRUE
  } else {
    tab <- as.matrix(tab)
    header <- FALSE
  }

  # pad for readability
  padded <- sprintf(" %s ", tab)
  tab <- matrix(padded, ncol = ncol(tab))
  nc_pad <- matrix(0L, nrow = nrow(tab), ncol = ncol(tab))
  for (j in seq_len(ncol(tab))) nc_pad[, j] <- ansi_nchar(tab[, j])

  if (is.null(width_cols) || length(width_cols) == 0) {
    width_cols <- calculate_column_widths(nc_pad, x, header, width_cols)
  }

  # Pad cells to match column widths
  tab <- pad_table_cells(tab, width_cols, nc_pad)

  # Apply background styling to padded cells (for grid formats only)
  if (has_style_entries) {
    tab <- style_grid_body_background(tab, x, header)
  }

  cols <- lapply(seq_len(ncol(tab)), function(j) tab[, j])
  if (inherits(x, "tinytable")) {
    x@data_body <- stats::setNames(list2DF(cols, nrow = nrow(tab)), names(x@data_body))
  }

  # Format rows with proper separators
  body <- format_table_rows(tab, x, header, width_cols, cols)

  # Assemble final table string
  out <- assemble_table_string(body, header, width_cols, x)

  if (is_matrix) {
    return(out)
  }

  # rebuild output
  x@width_cols <- width_cols
  x@table_string <- out

  # output
  return(x)
}

# =============================================================================
# AUXILIARY FUNCTIONS
# =============================================================================

# insert horizontal rules everywhere (important for word)
grid_hlines <- function(x) {
  # Only add lines if horizontal lines are enabled
  if (!isTRUE(x@grid_hline)) {
    return(x)
  }

  rule_line <- grid_create_line(x@width_cols, "-")
  out <- x@table_string
  lines <- strsplit(out, split = "\\n")[[1]]
  if (length(lines) > 1) {
    corner_char <- "+"
    add_before <- c(
      FALSE,
      !startsWith(lines[-length(lines)], corner_char) &
        !startsWith(lines[-1L], corner_char) &
        lines[-1L] != ""
    )
    if (any(add_before)) {
      end_pos <- cumsum(1L + add_before)
      expanded <- character(length(lines) + sum(add_before))
      expanded[end_pos] <- lines
      expanded[end_pos[add_before] - 1L] <- rule_line
      lines <- expanded
    }
  }
  x@table_string <- paste(lines, collapse = "\n")
  return(x)
}

setMethod(
  f = "build_eval",
  signature = "tinytable_grid",
  definition = build_eval_grid
)

setMethod(
  f = "build_eval",
  signature = "matrix",
  definition = build_eval_grid
)

setMethod(
  f = "build_eval",
  signature = "tinytable_dataframe",
  definition = build_eval_grid
)
