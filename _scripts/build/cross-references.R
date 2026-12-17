# Which pages mention which elements.

# ---- Cross-references ---------------------------------------------------------

tokens_in <- function(x) unique(sub(TOKEN, "\\1", unlist(regmatches(x, gregexpr(TOKEN, x)))))

# Turns "page -> IDs it mentions" into "ID -> pages that mention it".
invert <- function(refs) {
  out <- list()
  for (from in names(refs)) for (to in setdiff(refs[[from]], from)) out[[to]] <- c(out[[to]], from)
  out
}

referenced_by <- invert(lapply(ELEMENTS, function(e) {
  e$source_elements <- NULL   # shown under "Used to derive" instead
  tokens_in(as.character(unlist(e)))
}))
used_to_derive <- invert(lapply(ELEMENTS, function(e) {
  unique(unlist(lapply(e$source_elements, function(s) lapply(s$elements, `[[`, "id"))))
}))
domain_refs <- list()
for (d in names(DOMAINS)) {
  for (t in tokens_in(as.character(unlist(DOMAINS[[d]])))) domain_refs[[t]] <- c(domain_refs[[t]], d)
}
