# Values for _templates/_domain.qmd.

# ---- Domain page --------------------------------------------------------------

elements_in <- function(d) names(ELEMENTS)[vapply(ELEMENTS, function(e) e$domain == d, TRUE)]

element_row <- function(i, up) {
  e <- ELEMENTS[[i]]
  list(link = elink(i, up), name = esc(str1(e$name)), domain_link = dlink(e$domain, up),
       element_type = esc(str1(e$element_type)), status = esc(str1(e$status)), format = esc(str1(e$format)))
}

domain_values <- function(d) {
  x <- DOMAINS[[d]]
  up <- "../"
  records <- lapply(x$specification, function(r) {
    list(record = esc(str1(r$record)), name = esc(str1(r$name)),
         length = text_block(str1(r$length)),
         fields = lapply(r$fields, function(f) {
           id <- str1(f$ded)
           list(link = if (id %in% names(ELEMENTS)) elink(id, up) else esc(id),
                name = esc(str1(f$name)), format = esc(str1(f$format)), key = esc(str1(f$key)),
                start = str1(f$start), end = str1(f$end))
         }))
  })

  list(
    title = yaml_esc(paste0(d, ": ", str1(x$title))),
    pdf = text_block(str1(x$website)),
    general_note = d != "GI",
    description = text_block(para(x$description, up)),
    notes = text_block(para(x$notes, up)),
    record_layout = block(records),
    elements = block(lapply(elements_in(d), element_row, up = up))
  )
}
