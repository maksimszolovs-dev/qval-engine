# QVal engine - psychometric validation engine for QVal Desktop
# Copyright (C) 2026 the QVal authors listed in engine/AUTHORS
#
# This program is free software: you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the Free
# Software Foundation, either version 3 of the License, or (at your option)
# any later version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License along with
# this program (engine/LICENSE). If not, see <https://www.gnu.org/licenses/>.

args <- commandArgs(trailingOnly = TRUE)

arg_value <- function(flag) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) return(NA_character_)
  args[[i + 1L]]
}

request_path <- arg_value("--request")
result_path <- arg_value("--result")

write_result <- function(x) {
  if (!is.na(result_path) && nzchar(result_path)) {
    try(
      writeLines(
        jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null"),
        result_path,
        useBytes = TRUE
      ),
      silent = TRUE
    )
  }
}

fail <- function(message, stage = "export") {
  write_result(list(status = "EXPORT_ERROR", stage = stage, message = as.character(message)))
  stop(as.character(message), call. = FALSE)
}

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("QVal export dependency 'jsonlite' is unavailable.", call. = FALSE)
}
if (is.na(request_path) || !file.exists(request_path)) {
  fail("Publication table export request is missing.", "request")
}
if (is.na(result_path) || !nzchar(result_path)) {
  stop("Publication table export result path is missing.", call. = FALSE)
}

req <- tryCatch(
  jsonlite::fromJSON(request_path, simplifyVector = FALSE),
  error = function(e) fail(paste0("Could not read the export request: ", conditionMessage(e)), "request")
)

scalar_chr <- function(x, default = "") {
  if (is.null(x) || length(x) == 0L) return(default)
  as.character(x[[1L]])
}

# dev.317: multi-sheet workbook mode used by the analysis-history export.
# Each analysis sheet reproduces the tables captured from the QVal result screen.
# Request: {format:"xlsx", output_path, sheets:[{name, title, subtitle, blocks:[...]}]}
# Block types: {type:"heading", text} | {type:"table", title, headers, rows, highlight, notes, links}
#              | {type:"metrics", labels, values} | {type:"text", title, lines}
if (length(req$sheets)) {
  output_path <- scalar_chr(req$output_path, "")
  if (!nzchar(output_path)) fail("No output path was supplied.", "request")
  if (!identical(tolower(scalar_chr(req$format, "xlsx")), "xlsx")) fail("Multi-sheet export supports only .xlsx.", "request")
  if (!requireNamespace("openxlsx", quietly = TRUE)) fail("Required R package for XLSX export is unavailable: openxlsx.", "dependency")
  cell <- function(v) { if (is.null(v) || length(v) == 0L) "" else as.character(v[[1L]]) }
  chr <- function(x) if (is.null(x) || !length(x)) character() else vapply(x, cell, character(1))
  font <- "Arial"; ink <- "#24363E"
  st_title <- openxlsx::createStyle(fontName = font, fontSize = 13, textDecoration = "bold", fontColour = "#1D3640")
  st_sub <- openxlsx::createStyle(fontName = font, fontSize = 9, fontColour = "#5E727A")
  st_part <- openxlsx::createStyle(fontName = font, fontSize = 11, textDecoration = "bold", fontColour = "#1D3640", border = "Bottom", borderColour = "#7F9AA4")
  st_block <- openxlsx::createStyle(fontName = font, fontSize = 10, textDecoration = "bold", fontColour = "#213943")
  st_head <- openxlsx::createStyle(fontName = font, fontSize = 9, textDecoration = "bold", fgFill = "#EAF1F4", fontColour = "#213943", border = "TopBottom", borderColour = "#AABCC3", wrapText = TRUE, halign = "center", valign = "center")
  st_head_first <- openxlsx::createStyle(fontName = font, fontSize = 9, textDecoration = "bold", fgFill = "#EAF1F4", fontColour = "#213943", border = "TopBottom", borderColour = "#AABCC3", wrapText = TRUE, halign = "left", valign = "center")
  body_style <- function(first, fill = NULL, fmt = NULL) openxlsx::createStyle(fontName = font, fontSize = 9, fontColour = ink, wrapText = TRUE,
    halign = if (first) "left" else "center", valign = "top", border = "Bottom", borderColour = "#E1E8EB", fgFill = fill, numFmt = if (is.null(fmt)) "GENERAL" else fmt)
  st_note <- openxlsx::createStyle(fontName = font, fontSize = 8, textDecoration = "italic", fontColour = "#596C74", wrapText = TRUE, valign = "top")
  st_text <- openxlsx::createStyle(fontName = font, fontSize = 9, fontColour = ink, wrapText = TRUE, valign = "top")
  st_text_lead <- openxlsx::createStyle(fontName = font, fontSize = 9.5, textDecoration = "bold", fontColour = "#1D3640", wrapText = TRUE, valign = "top")
  st_link <- openxlsx::createStyle(fontName = font, fontSize = 9, fontColour = "#1F5F8B", textDecoration = "underline", halign = "center", valign = "top", border = "Bottom", borderColour = "#E1E8EB")
  hl_fill <- "#FFF4E0"
  num_re <- "^[-+]?[0-9]+([.][0-9]+)?$"
  as_number <- function(x) {
    x <- trimws(gsub("\u2212", "-", x, fixed = TRUE))
    if (!grepl(num_re, x, useBytes = TRUE)) return(NULL)
    v <- suppressWarnings(as.numeric(x))
    if (!is.finite(v)) return(NULL)
    dec <- if (grepl(".", x, fixed = TRUE)) nchar(sub("^[^.]*\\.", "", x)) else 0L
    list(value = v, fmt = if (dec > 0) paste0("0.", strrep("0", dec)) else "0")
  }
  style_cache <- new.env()
  get_style <- function(first, hl, fmt) {
    key <- paste(first, hl, if (is.null(fmt)) "text" else fmt)
    if (is.null(style_cache[[key]])) style_cache[[key]] <- body_style(first, if (hl) hl_fill else NULL, fmt)
    style_cache[[key]]
  }
  line_len <- function(x) if (!nzchar(x)) 0L else max(nchar(strsplit(x, "\n", fixed = TRUE)[[1]]), 0L)
  wb <- openxlsx::createWorkbook(); used <- character(); total_rows <- 0L
  sheet_names <- character()
  for (sh in req$sheets) {
    nm <- cell(sh[["name"]]); for (ch in c("[", "]", ":", "*", "?", "/", "\\", "'")) nm <- gsub(ch, "_", nm, fixed = TRUE); nm <- substr(if (nzchar(trimws(nm))) trimws(nm) else "Sheet", 1L, 31L)
    base <- nm; k <- 1L
    while (tolower(nm) %in% tolower(used)) { k <- k + 1L; suf <- paste0(" (", k, ")"); nm <- paste0(substr(base, 1L, 31L - nchar(suf)), suf) }
    used <- c(used, nm); sheet_names <- c(sheet_names, nm)
  }
  tryCatch({
    for (si in seq_along(req$sheets)) {
      sh <- req$sheets[[si]]; nm <- sheet_names[[si]]
      openxlsx::addWorksheet(wb, nm, gridLines = FALSE)
      r <- 1L; widths <- numeric(); notes_rows <- list()
      bump <- function(j, w) { while (length(widths) < j) widths[length(widths) + 1L] <<- 0; widths[j] <<- max(widths[j], w) }
      openxlsx::writeData(wb, nm, cell(sh[["title"]]), startRow = r, colNames = FALSE); openxlsx::addStyle(wb, nm, st_title, rows = r, cols = 1); r <- r + 1L
      if (nzchar(cell(sh[["subtitle"]]))) { openxlsx::writeData(wb, nm, cell(sh[["subtitle"]]), startRow = r, colNames = FALSE); openxlsx::addStyle(wb, nm, st_sub, rows = r, cols = 1); r <- r + 1L }
      r <- r + 1L
      for (b in sh[["blocks"]]) {
        type <- cell(b[["type"]]); if (!nzchar(type)) type <- "table"
        if (type == "heading") {
          r <- r + 1L
          openxlsx::writeData(wb, nm, cell(b[["text"]]), startRow = r, colNames = FALSE); openxlsx::addStyle(wb, nm, st_part, rows = r, cols = 1:6, gridExpand = TRUE); r <- r + 2L
          next
        }
        if (type == "text") {
          lines <- chr(b[["lines"]]); if (!length(lines)) next
          if (nzchar(cell(b[["title"]]))) { openxlsx::writeData(wb, nm, cell(b[["title"]]), startRow = r, colNames = FALSE); openxlsx::addStyle(wb, nm, st_block, rows = r, cols = 1); r <- r + 1L }
          for (i in seq_along(lines)) {
            openxlsx::writeData(wb, nm, lines[[i]], startRow = r, colNames = FALSE)
            openxlsx::addStyle(wb, nm, if (i == 1L && length(lines) > 1L) st_text_lead else st_text, rows = r, cols = 1)
            notes_rows[[length(notes_rows) + 1L]] <- list(row = r, text = lines[[i]], span = 8L)
            r <- r + 1L
          }
          r <- r + 1L
          next
        }
        if (type == "metrics") { hd <- chr(b[["labels"]]); rows <- list(chr(b[["values"]])); title <- ""; notes <- character(); hl <- integer(); links <- NULL }
        else {
          hd <- chr(b[["headers"]]); rows <- lapply(b[["rows"]], chr); title <- cell(b[["title"]])
          notes <- c(chr(b[["notes"]]), if (nzchar(cell(b[["note"]]))) paste0("Note. ", cell(b[["note"]])) else character())
          hl <- as.integer(unlist(b[["highlight"]])); links <- b[["links"]]
        }
        width <- max(length(hd), vapply(rows, length, integer(1)), 0L); if (!width) next
        if (nzchar(title)) { openxlsx::writeData(wb, nm, title, startRow = r, colNames = FALSE); openxlsx::addStyle(wb, nm, st_block, rows = r, cols = 1); r <- r + 1L }
        if (length(hd)) {
          hd <- c(hd, rep("", width - length(hd)))
          openxlsx::writeData(wb, nm, as.data.frame(t(hd), stringsAsFactors = FALSE), startRow = r, colNames = FALSE)
          openxlsx::addStyle(wb, nm, st_head, rows = r, cols = seq_len(width), gridExpand = TRUE)
          openxlsx::addStyle(wb, nm, st_head_first, rows = r, cols = 1)
          for (j in seq_len(width)) bump(j, min(18, line_len(hd[j]) + 2))
          r <- r + 1L
        }
        link_col <- if (!is.null(links)) as.integer(cell(links[["column"]])) else NA_integer_
        link_targets <- if (!is.null(links)) chr(links[["targets"]]) else character()
        for (i in seq_along(rows)) {
          row <- c(rows[[i]], rep("", width - length(rows[[i]])))
          is_hl <- (i - 1L) %in% hl
          for (j in seq_len(width)) {
            v <- row[[j]]
            if (!is.na(link_col) && j == link_col && i <= length(link_targets) && nzchar(link_targets[[i]])) {
              ti <- suppressWarnings(as.integer(link_targets[[i]])); if (is.na(ti) || ti < 1L || ti > length(sheet_names)) { openxlsx::writeData(wb, nm, v, startRow = r, startCol = j, colNames = FALSE); next }
              target <- sheet_names[[ti]]
              openxlsx::writeFormula(wb, nm, x = openxlsx::makeHyperlinkString(sheet = target, row = 1, col = 1, text = v), startRow = r, startCol = j)
              openxlsx::addStyle(wb, nm, st_link, rows = r, cols = j)
              bump(j, min(48, nchar(v) + 3)); next
            }
            n <- as_number(v)
            if (!is.null(n)) openxlsx::writeData(wb, nm, n$value, startRow = r, startCol = j, colNames = FALSE)
            else if (nzchar(v)) openxlsx::writeData(wb, nm, v, startRow = r, startCol = j, colNames = FALSE)
            openxlsx::addStyle(wb, nm, get_style(j == 1L, is_hl, if (is.null(n)) NULL else n$fmt), rows = r, cols = j)
            bump(j, min(45, line_len(v) + 2))
          }
          r <- r + 1L
        }
        total_rows <- total_rows + length(rows)
        for (nt in notes) {
          openxlsx::writeData(wb, nm, nt, startRow = r, colNames = FALSE); openxlsx::addStyle(wb, nm, st_note, rows = r, cols = 1)
          notes_rows[[length(notes_rows) + 1L]] <- list(row = r, text = nt, span = max(width, 8L), merge = TRUE)
          r <- r + 1L
        }
        r <- r + 1L
      }
      widths <- pmax(8, pmin(48, ifelse(is.finite(widths), widths, 10)))
      if (length(widths)) openxlsx::setColWidths(wb, nm, cols = seq_along(widths), widths = widths)
      # Long notes and text lines span several columns; give them room to wrap.
      for (nr in notes_rows) {
        span <- max(1L, min(nr$span, max(length(widths), 1L)))
        if (span > 1L) openxlsx::mergeCells(wb, nm, cols = seq_len(span), rows = nr$row)
        avail <- sum(c(widths, rep(10, span))[seq_len(span)]) * 1.2
        lines <- sum(vapply(strsplit(nr$text, "\n", fixed = TRUE)[[1]], function(x) max(1, ceiling(nchar(x) / max(20, avail))), numeric(1)))
        if (lines > 1) openxlsx::setRowHeights(wb, nm, rows = nr$row, heights = 11.5 * lines + 2)
      }
      openxlsx::pageSetup(wb, nm, orientation = "landscape", fitToWidth = TRUE, fitToHeight = FALSE)
    }
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    openxlsx::saveWorkbook(wb, output_path, overwrite = TRUE)
  }, error = function(e) fail(paste0("Excel export failed: ", conditionMessage(e)), "xlsx"))
  if (!file.exists(output_path)) fail("Export completed without creating the requested file.", "xlsx")
  write_result(list(status = "EXPORTED", format = "xlsx", output_path = normalizePath(output_path, winslash = "/", mustWork = FALSE), rows = total_rows, sheets = as.list(sheet_names)))
  quit(save = "no", status = 0)
}

title <- scalar_chr(req$title, "QVal table")
note <- scalar_chr(req$note, "")
format <- tolower(scalar_chr(req$format, "xlsx"))
output_path <- scalar_chr(req$output_path, "")
headers <- unlist(req$headers, use.names = FALSE)
rows <- req$rows

if (!nzchar(output_path)) fail("No output path was supplied.", "request")
if (!length(headers)) fail("No table headers were supplied.", "request")
if (!format %in% c("xlsx", "docx")) fail(paste0("Unsupported export format: ", format), "request")

# Load only dependencies needed by the requested format.
required <- if (identical(format, "xlsx")) {
  c("openxlsx")
} else {
  c("officer", "flextable")
}
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  fail(
    paste0(
      "Required R package(s) for ", toupper(format), " export are unavailable: ",
      paste(missing, collapse = ", "),
      ". QVal analysis packages may need to be repaired or reinstalled."
    ),
    "dependency"
  )
}

normalize_row <- function(x, n) {
  y <- vapply(x, function(v) {
    if (is.null(v) || length(v) == 0L) return("")
    as.character(v[[1L]])
  }, character(1))
  if (length(y) < n) y <- c(y, rep("", n - length(y)))
  y[seq_len(n)]
}

mat <- if (length(rows)) {
  do.call(rbind, lapply(rows, normalize_row, n = length(headers)))
} else {
  matrix(character(), nrow = 0L, ncol = length(headers))
}

df <- as.data.frame(mat, stringsAsFactors = FALSE)
names(df) <- make.unique(as.character(headers), sep = "_")

# Preserve displayed text; normalize only legacy leading-dot decimals.
leading_zero <- function(x) {
  x <- gsub("(^|[[:space:]<>=≤≥±−:;|/(])-([.]\\d+)", "\\1-0\\2", x, perl = TRUE)
  x <- gsub("(^|[[:space:]<>=≤≥±−:;|/(])([.]\\d+)", "\\1" %+% "0\\2", x, perl = TRUE)
  x
}
`%+%` <- function(a, b) paste0(a, b)
for (j in seq_along(df)) df[[j]] <- leading_zero(as.character(df[[j]]))

write_xlsx <- function() {
  tryCatch({
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, "Table", gridLines = FALSE)
    nc <- max(1L, ncol(df))

    openxlsx::writeData(wb, "Table", title, startRow = 1, startCol = 1, colNames = FALSE)
    if (nc > 1L) openxlsx::mergeCells(wb, "Table", cols = 1:nc, rows = 1)

    title_style <- openxlsx::createStyle(
      fontName = "Arial", fontSize = 12, textDecoration = "bold",
      fontColour = "#213943", halign = "left", valign = "center"
    )
    header_style <- openxlsx::createStyle(
      fontName = "Arial", fontSize = 9, textDecoration = "bold",
      fgFill = "#EAF1F4", fontColour = "#213943",
      border = "Bottom", borderColour = "#AABCC3",
      halign = "center", valign = "center", wrapText = TRUE
    )
    body_center <- openxlsx::createStyle(
      fontName = "Arial", fontSize = 9, fontColour = "#24363E",
      halign = "center", valign = "center", wrapText = TRUE
    )
    body_left <- openxlsx::createStyle(
      fontName = "Arial", fontSize = 9, fontColour = "#24363E",
      halign = "left", valign = "center", wrapText = TRUE
    )
    note_style <- openxlsx::createStyle(
      fontName = "Arial", fontSize = 8, textDecoration = "italic",
      fontColour = "#596C74", wrapText = TRUE
    )

    openxlsx::addStyle(wb, "Table", title_style, rows = 1, cols = 1:nc, gridExpand = TRUE)
    openxlsx::setRowHeights(wb, "Table", rows = 1, heights = 22)

    openxlsx::writeData(
      wb, "Table", df, startRow = 3, startCol = 1,
      colNames = TRUE, rowNames = FALSE, keepNA = FALSE
    )
    openxlsx::addStyle(wb, "Table", header_style, rows = 3, cols = 1:nc, gridExpand = TRUE)

    if (nrow(df)) {
      body_rows <- 4:(3 + nrow(df))
      openxlsx::addStyle(wb, "Table", body_center, rows = body_rows, cols = 1:nc, gridExpand = TRUE)
      openxlsx::addStyle(wb, "Table", body_left, rows = body_rows, cols = 1, gridExpand = TRUE, stack = TRUE)
    }

    for (j in seq_len(nc)) {
      vals <- c(headers[[j]], if (nrow(df)) as.character(df[[j]]) else "")
      lens <- nchar(vals)
      lens <- lens[is.finite(lens)]
      width <- if (length(lens)) min(28, max(8, as.numeric(stats::quantile(lens, probs = 0.90, na.rm = TRUE)) + 2)) else 10
      openxlsx::setColWidths(wb, "Table", cols = j, widths = width)
    }

    note_row <- 5 + nrow(df)
    if (nzchar(note)) {
      openxlsx::writeData(wb, "Table", paste0("Note. ", note), startRow = note_row, startCol = 1, colNames = FALSE)
      if (nc > 1L) openxlsx::mergeCells(wb, "Table", cols = 1:nc, rows = note_row)
      openxlsx::addStyle(wb, "Table", note_style, rows = note_row, cols = 1:nc, gridExpand = TRUE)
    }

    openxlsx::freezePane(wb, "Table", firstActiveRow = 4)
    openxlsx::saveWorkbook(wb, output_path, overwrite = TRUE)
  }, error = function(e) {
    fail(paste0("Excel export failed: ", conditionMessage(e)), "xlsx")
  })
}

write_docx <- function() {
  tryCatch({
    ft <- flextable::flextable(df)
    ft <- flextable::theme_booktabs(ft)
    ft <- flextable::font(ft, fontname = "Arial", part = "all")
    ft <- flextable::fontsize(
      ft,
      size = if (ncol(df) > 12) 7.3 else if (ncol(df) > 8) 8.2 else 9.2,
      part = "all"
    )
    ft <- flextable::bold(ft, part = "header")
    ft <- flextable::bg(ft, bg = "#EAF1F4", part = "header")
    ft <- flextable::color(ft, color = "#213943", part = "header")
    ft <- flextable::align(ft, align = "center", part = "header")
    if (ncol(df) >= 1L) {
      if (ncol(df) > 1L) ft <- flextable::align(ft, j = 2:ncol(df), align = "center", part = "body")
      ft <- flextable::align(ft, j = 1, align = "left", part = "body")
    }
    ft <- flextable::valign(ft, valign = "center", part = "all")
    ft <- flextable::padding(ft, padding = 3.5, part = "all")
    ft <- flextable::set_table_properties(
      ft, layout = "autofit", width = 1,
      opts_word = list(split = FALSE, repeat_headers = TRUE, keep_with_next = TRUE)
    )
    ft <- flextable::autofit(ft)

    doc <- officer::read_docx()
    title_fp <- officer::fp_text(
      font.family = "Arial", font.size = 10.5,
      bold = TRUE, color = "#213943"
    )
    doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(title, title_fp)))
    doc <- officer::body_add_par(doc, "", style = "Normal")
    doc <- flextable::body_add_flextable(doc, value = ft)

    if (nzchar(note)) {
      note_fp <- officer::fp_text(
        font.family = "Arial", font.size = 8,
        italic = TRUE, color = "#596C74"
      )
      doc <- officer::body_add_fpar(
        doc,
        officer::fpar(officer::ftext(paste0("Note. ", note), note_fp))
      )
    }

    # Landscape is useful for wide publication tables, but officer versions vary.
    # Prefer the compatibility helper where available; otherwise export reliably
    # in the default section instead of failing the whole document.
    if (ncol(df) > 8L &&
        exists("body_end_section_landscape", where = asNamespace("officer"), mode = "function")) {
      doc <- officer::body_end_section_landscape(doc)
    }

    print(doc, target = output_path)
  }, error = function(e) {
    fail(paste0("Word export failed: ", conditionMessage(e)), "docx")
  })
}

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)

if (identical(format, "xlsx")) write_xlsx()
if (identical(format, "docx")) write_docx()

if (!file.exists(output_path)) {
  fail("Export completed without creating the requested file.", format)
}

write_result(list(
  status = "EXPORTED",
  format = format,
  output_path = normalizePath(output_path, winslash = "/", mustWork = FALSE),
  rows = nrow(df),
  columns = ncol(df)
))
