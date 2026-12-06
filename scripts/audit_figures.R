# Numeric and vector-file audit; human visual review is also required.
source("R/model.R"); source("R/operating.R"); source("R/presentation.R")
a <- readRDS("results/analysis.rds")
expected <- figure_source_data(a)
curve_error <- max(vapply(names(a$designs), function(id) {
  rows <- a$curves[a$curves$design == id, ]
  recalculated <- do.call(rbind, lapply(rows$probability, evaluate_policies,
    limits = a$designs[[id]]$limits))
  max(abs(as.matrix(rows[c("go", "en")]) - as.matrix(recalculated[c("go", "en")])))
}, numeric(1)))
stopifnot(curve_error < 1e-10)
audit <- do.call(rbind, lapply(seq_along(figure_ids), function(i) {
  path <- paste0("results/figure_data/figure_", figure_ids[i], ".csv")
  saved <- read.csv(path, stringsAsFactors = FALSE)
  stopifnot(isTRUE(all.equal(saved, expected[[i]], tolerance = 1e-12,
    check.attributes = FALSE)))
  pdf <- paste0("results/figures/figure_", figure_ids[i], ".pdf")
  bytes <- readBin(pdf, "raw", n = file.info(pdf)$size)
  embedded <- length(grepRaw(charToRaw("/FontFile"), bytes, fixed = TRUE)) > 0
  eps <- readLines(paste0("results/figures/figure_", figure_ids[i], ".eps"), n = 1L)
  stopifnot(embedded, grepl("EPSF", eps, fixed = TRUE))
  data.frame(figure = i, data_rows = nrow(saved), data_match = TRUE,
    all_curve_max_error = curve_error, pdf_font_embedded = embedded, eps = TRUE)
}))
write.csv(audit, "results/validation/figure_audit.csv", row.names = FALSE)
cat("PASS: nine figure datasets match saved results; all curves recomputed; PDF fonts embedded; EPS files valid.\n")
