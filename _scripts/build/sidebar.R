# The sidebar, written out page by page to _sidebar.yml.

sidebar_domain <- function(d, label) {
  text <- paste(d, "|", label)
  href <- file.path("ded", d, "index.qmd")
  ids  <- elements_in(d)
  if (!length(ids)) return(list(text = text, href = href))
  list(section = text, href = href,
       contents = as.list(file.path("ded", d, paste0(ids, ".qmd"))))   # natural order
}

sidebar_values <- function() {
  cats <- read_categories()
  sections <- lapply(names(cats), function(title) {
    domains <- cats[[title]]
    list(section = title,
         contents = unname(Map(sidebar_domain, names(domains), domains)))
  })
  top <- list(list(text = "Overview", href = "dictionary.qmd"),
              list(text = "All elements", href = "elements.qmd"))

  list(website = list(sidebar = list(
    id = "ded", title = "Data Element Dictionary", style = "docked",
    `collapse-level` = 2L, contents = c(top, sections)
  )))
}
