## Plain-text layout helpers shared by the format() methods

#' Console width for the package's own formatters
#' @noRd
fmt_width <- function(width = NULL) {
  w <- width %||% getOption("width", 80L)
  if (!is.numeric(w) || length(w) != 1L || is.na(w) || !is.finite(w)) {
    w <- 80L
  }
  max(20L, as.integer(w))
}

#' Terminal columns taken by each string, counting wide and combining
#' characters
#' @noRd
fmt_display_width <- function(x) {
  if (length(x) == 0L) {
    return(integer(0))
  }
  x <- as.character(x)
  w <- suppressWarnings(nchar(x, type = "width", allowNA = TRUE))
  bad <- is.na(w)
  if (any(bad)) {
    w[bad] <- nchar(x[bad], type = "bytes")
  }
  as.integer(w)
}

#' Escape line breaks, tabs and other control characters, so that a label
#' supplied by the user prints literally on one line
#'
#' Escaping is idempotent, because the escaped form contains no control
#' character. Braces and quotes are left as they are.
#' @noRd
fmt_escape_text <- function(x) {
  if (length(x) == 0L) {
    return(character(0))
  }
  x <- as.character(x)
  x[is.na(x)] <- "NA"
  x <- gsub("\r\n", "\\n", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  if (any(grepl("[\x01-\x1f\x7f]", x, perl = TRUE))) {
    for (cp in c(1:31, 127L)) {
      x <- gsub(intToUtf8(cp), sprintf("\\x%02x", cp), x, fixed = TRUE)
    }
  }
  x
}

#' Pad strings to a display width
#' @noRd
fmt_pad_right <- function(x, width) {
  pad <- pmax(0L, as.integer(width) - fmt_display_width(x))
  paste0(x, strrep(" ", pad))
}

#' @noRd
fmt_pad_left <- function(x, width) {
  pad <- pmax(0L, as.integer(width) - fmt_display_width(x))
  paste0(strrep(" ", pad), x)
}

#' @noRd
fmt_trim_right <- function(lines) {
  sub(" +$", "", lines)
}

#' Format counts with a thousands separator
#' @noRd
fmt_count <- function(v) {
  vapply(
    v,
    format,
    character(1),
    big.mark = ",",
    trim = TRUE,
    scientific = FALSE,
    USE.NAMES = FALSE
  )
}

#' Format a rate with fixed decimals, so that a tiny positive value never
#' prints as zero
#' @noRd
fmt_rate <- function(v, digits = 4L) {
  cutoff <- 10^(-digits)
  out <- formatC(v, format = "f", digits = digits)
  tiny <- !is.na(v) & v != 0 & abs(v) < cutoff
  out[tiny] <- paste0(
    ifelse(v[tiny] < 0, "-", ""),
    "<",
    formatC(cutoff, format = "f", digits = digits)
  )
  out[is.na(v)] <- "NA"
  out
}

#' Format a value to 3 significant digits
#' @noRd
fmt_sig3 <- function(v) {
  vapply(
    v,
    function(x) {
      if (is.na(x)) {
        return("NA")
      }
      if (!is.finite(x)) {
        return(as.character(x))
      }
      x <- signif(x, 3)
      fixed <- x == 0 || (abs(x) >= 1e-4 && abs(x) < 1e7)
      format(x, scientific = !fixed, trim = TRUE)
    },
    character(1),
    USE.NAMES = FALSE
  )
}

#' A heading wrapped at word boundaries, with its full text
#'
#' A heading that fits is returned unchanged after its `indent`. A longer
#' one breaks between words, its continuation lines indented by `exdent`. A
#' word wider than the line is placed on a separate line.
#' @noRd
fmt_wrap_heading <- function(
  text,
  width = fmt_width(),
  exdent = 0L,
  indent = 0L
) {
  if (indent + fmt_display_width(text) <= width) {
    return(paste0(strrep(" ", indent), text))
  }
  strwrap(text, width = width + 1L, indent = indent, exdent = exdent)
}

#' Title line, with a short state in parentheses
#'
#' A title wider than the line wraps between words. The state follows the
#' last title line, or moves to separate lines when it would overflow,
#' continued inside its parenthesis.
#' @noRd
fmt_anchor <- function(title, meta = NULL, width = fmt_width(), exdent = 0L) {
  title <- fmt_wrap_heading(fmt_escape_text(title), width, exdent)
  meta <- meta[!is.na(meta) & nzchar(meta)]
  if (length(meta) == 0L) {
    return(title)
  }
  state <- paste0("(", paste(meta, collapse = ", "), ")")
  last <- length(title)
  one_line <- paste(title[[last]], state)
  if (fmt_display_width(one_line) <= width) {
    title[[last]] <- one_line
    return(title)
  }
  c(title, fmt_wrap_heading(state, width, exdent + 1L, indent = exdent))
}

#' Split items into lines of at most `avail` columns, never inside an item
#'
#' Returns a list of character vectors, one per line. An item wider than
#' `avail` is placed on a separate line.
#' @noRd
fmt_pack_items <- function(items, avail, sep = ", ") {
  sep_w <- fmt_display_width(sep)
  groups <- list()
  cur <- character(0)
  cur_w <- 0L
  for (item in items) {
    iw <- fmt_display_width(item)
    cand_w <- if (length(cur) == 0L) iw else cur_w + sep_w + iw
    if (length(cur) > 0L && cand_w > avail) {
      groups <- c(groups, list(cur))
      cur <- item
      cur_w <- iw
    } else {
      cur <- c(cur, item)
      cur_w <- cand_w
    }
  }
  if (length(cur) > 0L) {
    groups <- c(groups, list(cur))
  }
  groups
}

#' Join packed items, ending each line but the last with the trimmed
#' separator
#' @noRd
fmt_join_groups <- function(groups, heads, sep = ", ") {
  n_g <- length(groups)
  end_sep <- sub(" +$", "", sep)
  vapply(
    seq_len(n_g),
    function(i) {
      txt <- paste(groups[[i]], collapse = sep)
      if (i < n_g) {
        txt <- paste0(txt, end_sep)
      }
      paste0(heads[[min(i, length(heads))]], txt)
    },
    character(1)
  )
}

#' Pack items onto lines under a fixed indent
#' @noRd
fmt_wrap_items <- function(
  items,
  indent = 2L,
  width = fmt_width(),
  sep = ", "
) {
  items <- fmt_escape_text(items)
  if (length(items) == 0L) {
    return(character(0))
  }
  avail <- max(10L, width - indent)
  fmt_join_groups(
    fmt_pack_items(items, avail, sep),
    strrep(" ", indent),
    sep
  )
}

#' Wrap a sentence under a fixed indent
#' @noRd
fmt_wrap_prose <- function(text, indent = 0L, width = fmt_width()) {
  text <- fmt_escape_text(text)
  if (length(text) == 0L || !nzchar(text)) {
    return(character(0))
  }
  avail <- max(20L, width - indent)
  paste0(strrep(" ", indent), strwrap(text, width = avail))
}

#' One label with its value items, wrapped under the value column
#'
#' When the value column is narrower than `min_val_width` and the items do
#' not fit, the items move under the label, indented 2 more spaces.
#' @noRd
fmt_kv_entry <- function(
  label,
  items,
  indent = 2L,
  label_width = 0L,
  width = fmt_width(),
  sep = ", ",
  min_val_width = 20L
) {
  label <- fmt_escape_text(label)
  items <- fmt_escape_text(items)
  lead <- strrep(" ", indent)
  if (length(items) == 0L) {
    return(fmt_trim_right(paste0(lead, label)))
  }
  first_head <- paste0(lead, fmt_pad_right(label, label_width))
  val_indent <- fmt_display_width(first_head)
  avail <- width - val_indent
  if (avail < min_val_width) {
    one_w <- fmt_display_width(paste(items, collapse = sep))
    if (one_w > avail) {
      return(c(
        paste0(lead, label),
        fmt_wrap_items(items, indent = indent + 2L, width = width, sep = sep)
      ))
    }
  }
  fmt_join_groups(
    fmt_pack_items(items, max(10L, avail), sep),
    c(first_head, strrep(" ", val_indent)),
    sep
  )
}

#' A block of label lines with one aligned value column
#'
#' `entries` is a list of `list(label = , items = , sep = )`, with `sep`
#' optional.
#' @noRd
fmt_kv_block <- function(
  entries,
  indent = 2L,
  gap = 2L,
  width = fmt_width(),
  label_width = NULL
) {
  if (length(entries) == 0L) {
    return(character(0))
  }
  labels <- fmt_escape_text(vapply(entries, `[[`, character(1), "label"))
  lw <- label_width %||% (max(fmt_display_width(labels)) + gap)
  unlist(lapply(entries, function(e) {
    fmt_kv_entry(
      label = e$label,
      items = e$items,
      indent = indent,
      label_width = lw,
      width = width,
      sep = e$sep %||% ", "
    )
  }))
}

#' An aligned table without row names
#'
#' Columns are left-aligned unless `align` is `"right"`. When the table is
#' wider than `width`, each row becomes a short record: the first column on
#' a separate line, then one label line per other column. With `record_header =
#' FALSE`, for a table of figures rather than of entities, every column
#' becomes a label line.
#' @noRd
fmt_table <- function(
  df,
  indent = 2L,
  gap = 2L,
  align = NULL,
  width = fmt_width(),
  record_header = TRUE
) {
  if (!is.data.frame(df) || nrow(df) == 0L || ncol(df) == 0L) {
    return(character(0))
  }
  cols <- lapply(df, fmt_escape_text)
  nms <- fmt_escape_text(names(df))
  nc <- length(cols)
  align <- align %||% rep("left", nc)
  col_w <- vapply(
    seq_len(nc),
    function(j) max(fmt_display_width(c(nms[[j]], cols[[j]]))),
    integer(1)
  )
  if (indent + sum(col_w) + gap * (nc - 1L) <= width) {
    padded <- lapply(seq_len(nc), function(j) {
      v <- c(nms[[j]], cols[[j]])
      if (identical(align[[j]], "right")) {
        fmt_pad_left(v, col_w[[j]])
      } else {
        fmt_pad_right(v, col_w[[j]])
      }
    })
    rows <- do.call(paste, c(padded, sep = strrep(" ", gap)))
    return(fmt_trim_right(paste0(strrep(" ", indent), rows)))
  }
  if (!record_header) {
    out <- character(0)
    for (i in seq_len(nrow(df))) {
      entries <- lapply(names(df), function(nm) {
        list(label = nm, items = as.character(df[[nm]][[i]]))
      })
      out <- c(
        out,
        if (i > 1L) "",
        fmt_kv_block(entries, indent = indent, gap = gap, width = width)
      )
    }
    return(fmt_trim_right(out))
  }
  body_lw <- if (nc > 1L) max(fmt_display_width(nms[-1L])) + gap else 0L
  out <- character(0)
  for (i in seq_len(nrow(df))) {
    if (i > 1L) {
      out <- c(out, "")
    }
    out <- c(out, paste0(strrep(" ", indent), cols[[1L]][[i]]))
    for (j in seq_len(nc)[-1L]) {
      out <- c(
        out,
        fmt_kv_entry(
          nms[[j]],
          cols[[j]][[i]],
          indent = indent + 2L,
          label_width = body_lw,
          width = width
        )
      )
    }
  }
  fmt_trim_right(out)
}

#' Write the lines of format() and return the object invisibly
#' @noRd
print_formatted <- function(x, ...) {
  lines <- format(x, ...)
  if (length(lines) > 0L) {
    cat(paste0(lines, "\n"), sep = "")
  }
  invisible(x)
}
