# Values for _templates/_element.qmd.

# ---- Element page -------------------------------------------------------------

EDIT_TYPES <- c("syntactical", "integrity", "referential", "quality", "rule")

id_items <- function(ids, up) {
  lapply(intersect(names(ELEMENTS), ids), function(i) {   # natural order
    list(link = elink(i, up), name = esc(str1(ELEMENTS[[i]]$name)))
  })
}

element_values <- function(id) {
  e <- ELEMENTS[[id]]
  up <- "../"

  sources <- lapply(e$source_elements, function(s) {
    list(intro = para(s$intro, up), sources = lapply(s$elements, function(x) {
      list(link = if (x$id %in% names(ELEMENTS)) elink(x$id, up) else x$id,
           listed_name = esc(str1(x$name_as_listed)))
    }))
  })

  types <- vapply(e$processing_edits, function(p) str1(p$type), "")
  edit_types <- lapply(intersect(EDIT_TYPES, types), function(ty) {
    list(type = tools::toTitleCase(ty), items = lapply(e$processing_edits[types == ty], function(p) {
      list(edit_id = esc(str1(p$edit_id)), rule = cell(p$text, up))
    }))
  })

  history <- lapply(e$change_history, function(c) {
    date <- str1(c$date)
    if (!nzchar(date)) date <- str1(c$date_as_written)
    if (!nzchar(date)) date <- "undated"
    list(date = esc(date), action = esc(str1(c$action)), change = cell(c$description, up))
  })

  referenced <- id_items(referenced_by[[id]], up)
  in_domains <- lapply(domain_refs[[id]], function(d) list(link = dlink(d, up, paste(d, "domain"))))

  list(
    id = id,
    title = yaml_esc(paste0(id, ": ", str1(e$name))),
    # Quarto sorts the sidebar by file name, which would put STD10 before STD2.
    order = as.integer(sub("^[A-Z]+", "", id)),
    deleted = e$status == "deleted",
    domain_link = dlink(e$domain, up, paste0(e$domain, ": ", esc(str1(DOMAINS[[e$domain]]$title)))),
    element_type = esc(str1(e$element_type)),
    status = esc(str1(e$status)),
    format = esc(str1(e$format)),
    aliases = text_block(paste(esc(lines_of(e$aliases)), collapse = "; ")),
    pdf = text_block(str1(e$website)),
    definition = text_block(para(e$definition, up)),
    derived_from = block(sources),
    derivation = block(lapply(e$derivation, function(x) {
      list(subheading = if (nzchar(str1(x$heading))) list(heading = esc(str1(x$heading))),
           text = para(x$text, up))
    })),
    coding_instructions = text_block(para(e$coding_instructions, up)),
    codes = block(code_groups(e, up)),
    lookup_tables = block(lookup_tables(e, up)),
    processing_notes = text_block(para(e$processing_notes, up)),
    processing_edits = block(edit_types),
    legal_references = block(lapply(e$legal_references, function(x) {
      list(citation = esc(str1(x$citation)), text = para(x$text, up))
    })),
    change_history = block(history),
    used_to_derive = block(id_items(used_to_derive[[id]], up)),
    referenced_by = if (length(referenced) || length(in_domains)) list(items = referenced, domains = in_domains)
  )
}
