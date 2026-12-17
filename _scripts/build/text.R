# Escaping DED text, building links and filling templates.

# ---- Text helpers -------------------------------------------------------------

str1     <- function(x) paste(unlist(x), collapse = " ")   # "" when missing
lines_of <- function(x) unlist(strsplit(as.character(unlist(x)), "\n", fixed = TRUE))
is_blank <- function(x) !length(x) || identical(unlist(x), "")
yaml_esc <- function(s) gsub('"', '\\\\"', gsub("\\\\", "\\\\\\\\", s))

# Neutralise characters Pandoc would read as syntax, keeping **bold**, *italic*,
# "- " bullets and existing backslash escapes.
esc <- function(s) {
  s <- gsub("<", "&lt;", s, fixed = TRUE)
  s <- gsub(">", "&gt;", s, fixed = TRUE)
  s <- gsub("@", "\\@", s, fixed = TRUE)
  s <- gsub("$", "\\$", s, fixed = TRUE)
  s <- sub("^(\\s*)([#:]|~(?!~[^~]))", "\\1\\\\\\2", s, perl = TRUE)
  # "70901. (b)" or "a. text" would become numbered lists.
  s <- sub("^(\\s*)([0-9]+|[A-Za-z]|[ivxIVX]+)([.)])(\\s|$)", "\\1\\2\\\\\\3\\4", s)
  sub("^(\\s*)\\((?=([0-9]+|[A-Za-z]|[ivxIVX]+)\\)(\\s|$))", "\\1\\\\(", s, perl = TRUE)
}

# ---- Links --------------------------------------------------------------------

TOKEN <- "\\[\\[([A-Za-z0-9]+)\\]\\]"

# `up` is the path from the current page to ded/.
elink <- function(id, up) paste0("[", id, "](", up, ELEMENTS[[id]]$domain, "/", id, ".qmd)")
dlink <- function(d, up, text = d) paste0("[", text, "](", up, d, "/index.qmd)")

# Escape DED text and turn [[ID]] into links.
md <- function(s, up) {
  s <- esc(s)
  m <- gregexpr(TOKEN, s)
  regmatches(s, m) <- lapply(regmatches(s, m), function(tokens) {
    vapply(tokens, function(t) {
      id <- sub(TOKEN, "\\1", t)
      if (id %in% names(ELEMENTS)) elink(id, up) else id
    }, "")
  })
  s
}

# One paragraph per array item, or "".
para <- function(x, up) {
  l <- lines_of(x)
  l <- l[nzchar(trimws(l))]
  if (length(l)) paste(md(l, up), collapse = "\n\n") else ""
}

pipes <- function(s) gsub("|", "\\|", s, fixed = TRUE)

# Text for one table cell.
cell <- function(x, up) {
  l <- lines_of(x)
  l <- l[nzchar(trimws(l))]
  if (!length(l)) return("")
  pipes(paste(md(trimws(l), up), collapse = "<br>"))
}

# ---- Template helpers ---------------------------------------------------------

block <- function(items) if (length(items)) list(items = items)
text_block <- function(text) if (nzchar(text)) list(text = text)

render <- function(template, values) {
  text <- readLines(file.path("_templates", template), warn = FALSE, encoding = "UTF-8")
  whisker::whisker.render(paste(text, collapse = "\n"), values)
}
