# Audit executable code. Literature/provenance links in prose are not dependencies.
files <- list.files(c("R", "scripts", "tests", "config"), pattern = "\\.R$",
                    recursive = TRUE, full.names = TRUE)
for (path in files) {
  text <- readLines(path, warn = FALSE)
  executable <- text[!grepl("^\\s*#", text)]
  banned <- paste(c("https?://", "/Users/", "/private/", "download[.]file\\s*\\(",
    "install[.]packages\\s*\\(", "library\\s*\\(", "require\\s*\\(",
    "system2?\\s*\\(", "\\.\\./"), collapse = "|")
  if (path != "scripts/check_independence.R" && any(grepl(banned, executable, perl = TRUE)))
    stop("Non-local code/dependency in ", path)
  parsed <- parse(path)
  inspect <- function(node) {
    if (!is.call(node) && !is.expression(node)) return(invisible(NULL))
    if (is.call(node) && identical(node[[1]], as.name("source"))) {
      stopifnot(length(node) >= 2L, is.character(node[[2]]), length(node[[2]]) == 1L,
        file.exists(node[[2]]), !grepl("^/|^[A-Za-z]:|\\.\\.", node[[2]]))
    }
    for (i in seq_along(node))
      if (!identical(node[[i]], quote(expr = ))) inspect(node[[i]])
  }
  inspect(parsed)
}
stopifnot(file.exists("tests/reference_values.csv"), file.exists("config/study.R"))
cat("PASS: executable code uses local sources and R standard-library functions only.\n")
