# Read-only gate for a full saved run and the complete local file tree.
source("R/model.R"); source("R/operating.R"); source("config/study.R")
source("R/presentation.R")
a <- readRDS("results/analysis.rds")
stopifnot(!a$smoke, a$B == study$B, identical(a$settings, study),
  all(a$checks$passed), all(a$claims$passed), all(a$mc$covered))
expected_ids <- c(names(build_experiment()), "primary_hb_common", "primary_fixed_common")
stopifnot(setequal(names(a$designs), expected_ids))
expected_rows <- sum(vapply(a$designs, function(z) nrow(scenario_grid(z$plan, z$group)), integer(1)))
stopifnot(nrow(a$operating) == expected_rows, nrow(a$mc) == 7L * expected_rows,
  !anyDuplicated(a$operating[c("design", "scenario")]))
seed_rows <- unique(a$mc[c("design", "scenario", "seed")])
stopifnot(!anyDuplicated(seed_rows$seed),
  all(a$calibration$type1 <= a$calibration$ceiling),
  a$common_ceiling == a$designs$primary_fixed$selected$type1)
for (id in names(a$designs)) {
  z <- a$designs[[id]]; p <- z$plan
  stopifnot(nrow(z$candidates) == nrow(parameter_space()), z$selected$feasible,
    abs(evaluate_policies(p$benchmark + p$margin, z$limits)$go - z$selected$type1) < 1e-10,
    abs(evaluate_policies(p$benchmark + p$margin + p$gain, z$limits)$go - z$selected$power) < 1e-10)
}
reference <- read.csv("tests/reference_values.csv", stringsAsFactors = FALSE)
stopifnot(identical(a$claims[names(reference)], reference))
for (extension in c("pdf", "eps", "svg", "png", "tiff")) {
  expected <- paste0("results/figures/figure_", figure_ids, ".", extension)
  actual <- list.files("results/figures", pattern = paste0("\\.", extension, "$"), full.names = TRUE)
  stopifnot(setequal(expected, actual), all(file.info(expected)$size > 1000))
}
for (extension in c("csv", "tex"))
  stopifnot(all(file.exists(sprintf("results/tables/table_%02d.%s", 1:7, extension))))
manifest <- read.csv("results/manifest.csv", stringsAsFactors = FALSE)
stopifnot(all(file.exists(manifest$path)), !anyDuplicated(manifest$path),
  identical(unname(tools::md5sum(manifest$path)), manifest$md5))
figures <- read.csv("results/validation/figure_audit.csv")
stopifnot(nrow(figures) == 9L, all(figures$data_match), all(figures$pdf_font_embedded),
  all(figures$eps), all(figures$all_curve_max_error < 1e-10))
cat(sprintf("PASS: standalone full release; %d designs; %d combinations; %d numerical checks; %d claims; %d MC metrics; 9 audited figures x 5 formats; 7 tables.\n",
  length(a$designs), nrow(a$operating), nrow(a$checks), nrow(a$claims), nrow(a$mc)))
