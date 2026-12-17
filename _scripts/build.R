# Write the site's pages into ded/ from data/ccc-mis-ded.json.
# Page layouts live in _templates/:
#   - a section value is NULL when there is nothing to show
#   - a list is list(items = ...), so the template can loop over it

data     <- jsonlite::read_json("data/ccc-mis-ded.json", simplifyVector = FALSE)
DOMAINS  <- data$domains    # named by domain code
ELEMENTS <- data$elements   # named by element ID, already in natural order
script_path <- "_scripts/build"
dest_dir <- "ded"

# Helpers, in _scripts/build/. Order matters: each may use the ones above it.

source(file.path(script_path, "text.R"))
source(file.path(script_path, "cross-references.R"))
source(file.path(script_path, "tables.R"))
source(file.path(script_path, "element-page.R"))
source(file.path(script_path, "domain-page.R"))
source(file.path(script_path, "domain-list.R"))
source(file.path(script_path, "sidebar.R"))

# ---- Write --------------------------------------------------------------------
write_lines <- function(x, p){
  writeLines(enc2utf8(x), p, useBytes = TRUE)
}

write_page <- function(text, ...) {
  path <- file.path(dest_dir, ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_lines(text, path)
}

unlink(dest_dir, recursive = TRUE)   # start clean, so removed elements leave no pages

# Both are read by _quarto.yml: the sidebar, and the version in the page footer.
write_lines(yaml::as.yaml(sidebar_values()), "_sidebar.yml")
write_lines(yaml::as.yaml(list(`ded-version` = data$version)), "_variables.yml")

write_page(render("_domain-list.qmd", domain_list_values()), "_domains.qmd")

element_listing <- lapply(seq_along(ELEMENTS), function(i) {
  id <- names(ELEMENTS)[i]
  e  <- ELEMENTS[[i]]
  list(path = file.path(dest_dir, e$domain, paste0(id, ".qmd")),
       order = i, element = id, name = str1(e$name), domain = e$domain,
       `element-type` = str1(e$element_type), status = str1(e$status),
       `element-format` = str1(e$format))
})

write_lines(yaml::as.yaml(element_listing), "elements.yml")

# Write Each domain
for (d in names(DOMAINS)) {
  write_page(render("_domain.qmd", domain_values(d)), d, "index.qmd")
}

# Write each element
for (id in names(ELEMENTS)) {
  write_page(render("_element.qmd", element_values(id)), ELEMENTS[[id]]$domain, paste0(id, ".qmd"))
}

