# Values for _templates/_domain-list.qmd, the category tables on the home and
# DED pages.

# ---- Tables included by index.qmd and elements.qmd ----------------------------

# Categories come from categories.yml. Returns, for each category, the sidebar
# labels of its domains, named by domain code.
read_categories <- function() {
  cats <- lapply(yaml::read_yaml("categories.yml"), unlist)
  rest <- setdiff(names(DOMAINS), unlist(lapply(cats, names)))
  if (length(rest)) {
    cats[["Other"]] <- setNames(vapply(rest, function(d) str1(DOMAINS[[d]]$title), ""), rest)
  }
  lapply(cats, function(x) x[names(x) %in% names(DOMAINS)])
}

domain_list_values <- function() {
  cats <- read_categories()
  info <- read.csv("domain_summaries.csv", colClasses = "character")
  list(
    version = data$version,
    domain_count = length(DOMAINS),
    element_count = length(ELEMENTS),
    categories = lapply(names(cats), function(title) {
      list(category = esc(title),
           items = lapply(names(cats[[title]]), function(d) {
             i <- match(d, info$domain)
             list(link = dlink(d, "ded/"),
                  domain_title = pipes(esc(str1(DOMAINS[[d]]$title))),
                  submitted = if (is.na(i)) "" else pipes(esc(info$submitted[i])),
                  count = length(elements_in(d)))
           }))
    })
  )
}
