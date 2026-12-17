version <- "2026.0.0"
path <- "data/ccc-mis-ded.json"
stamp <- "data/version.txt"

if (!file.exists(stamp) || readLines(stamp) != version) {
  dir.create("data", showWarnings = FALSE)
  url <- sprintf("https://github.com/christian-million/ccc-mis-ded/releases/download/%s/ccc-mis-ded.json", version)
  download.file(url, path, mode = "wb")
  writeLines(version, stamp)
}
