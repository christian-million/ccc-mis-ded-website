# Code and lookup tables, whose columns vary by element.

# ---- Tables with varying columns ----------------------------------------------
# Codes and lookup tables differ between elements, so they are built here.

CODE_LABELS <- c(char_position = "Position", code = "Code", meaning = "Meaning",
                 description = "Description", criteria = "Criteria", examples = "Examples",
                 effective_from = "Effective from", effective_to = "Effective to")

md_table <- function(header, rows) {
  line <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
  paste(c(line(header), line(rep("---", length(header))), vapply(rows, line, "")), collapse = "\n")
}

code_groups <- function(e, up) {
  codes <- e$codes
  if (!length(codes)) return(list())
  # Show code and meaning, plus any other column that has content.
  filled <- function(k) any(vapply(codes, function(c) !is_blank(c[[k]]), TRUE))
  cols <- Filter(function(k) k %in% c("code", "meaning") || filled(k), names(CODE_LABELS))
  labels <- CODE_LABELS[cols]
  h <- trimws(lines_of(e$code_headings))
  if (length(h) == length(cols)) labels[] <- h else if (length(h) == 2) labels[c("code", "meaning")] <- h

  row <- function(c) vapply(cols, function(k) {
    v <- cell(c[[k]], up)
    if (k == "criteria" && nzchar(v) && !is_blank(c$criteria_logic)) v <- paste0("(", esc(str1(c$criteria_logic)), ")<br>", v)
    v
  }, "")

  runs <- rle(vapply(codes, function(c) str1(c$group), ""))  # keeps the DED's order
  ends <- cumsum(runs$lengths)
  lapply(seq_along(ends), function(i) {
    idx <- (ends[i] - runs$lengths[i] + 1):ends[i]
    list(subheading = if (nzchar(runs$values[i])) list(heading = esc(runs$values[i])),
         table = md_table(pipes(esc(labels)), lapply(codes[idx], row)))
  })
}

lookup_tables <- function(e, up) {
  # Some row keys differ from their column names only by dash style.
  dash <- function(s) gsub("[\u2010-\u2015]", "-", s)
  lapply(e$lookup_tables, function(t) {
    cols <- lines_of(t$columns)
    rows <- lapply(t$rows, function(r) {
      names(r) <- dash(names(r))
      vapply(dash(cols), function(k) cell(r[[k]], up), "")
    })
    list(subheading = if (nzchar(str1(t$name))) list(heading = esc(str1(t$name))),
         table = md_table(pipes(esc(cols)), rows))
  })
}
