# Run from this repository root: Rscript --vanilla scripts/run_analysis.R
source("R/model.R"); source("R/operating.R"); source("R/validation.R")
source("config/study.R")
smoke <- "--smoke" %in% commandArgs(trailingOnly = TRUE)
B <- if (smoke) 2000L else study$B
for (d in c("calibration", "tables", "validation", "figures"))
  dir.create(file.path("results", d), recursive = TRUE, showWarnings = FALSE)
csv <- function(d, name) write.csv(d, file.path("results", name), row.names = FALSE)
registry <- build_experiment(); designs <- list()
for (id in names(registry)) {
  z <- calibrate_plan(registry[[id]]$plan, ceiling = study$alpha)
  z$group <- registry[[id]]$group; designs[[id]] <- z
  message("Calibrated: ", id)
}
ceiling <- designs$primary_fixed$selected$type1
for (method in c("hb", "fixed")) {
  id <- paste0("primary_", method, "_common")
  z <- calibrate_plan(designs[[paste0("primary_", method)]]$plan, ceiling = ceiling)
  z$group <- "common"; designs[[id]] <- z
}
describe <- function(id, z) {
  p <- z$plan; null <- evaluate_policies(p$benchmark + p$margin, z$limits)
  alternative <- evaluate_policies(p$benchmark + p$margin + p$gain, z$limits)
  data.frame(design = id, group = z$group, method = p$method,
    maximum_n = max(p$visits), visits = paste(p$visits, collapse = "/"),
    history_y = p$history[1], history_n = p$history[2], benchmark = p$benchmark,
    margin = p$margin, gain = p$gain, cap = p$cap, quality = p$quality,
    ess = if (p$method == "HBOP2-FE") p$ess else NA_real_,
    comparator_mean = if (p$method == "HBOP2-FE") p$control[1] / sum(p$control) else p$benchmark,
    lambda = z$theta$lambda, gamma = z$theta$gamma, eta = z$theta$eta,
    ceiling = z$ceiling, type1 = z$selected$type1, power = z$selected$power,
    null_n = null$en, alternative_n = alternative$en,
    feasible_candidates = sum(z$candidates$feasible), grid_candidates = nrow(z$candidates))
}
calibration <- do.call(rbind, lapply(names(designs), function(id) describe(id, designs[[id]])))
operating_rows <- mc_rows <- curve_rows <- boundary_rows <- list()
for (id in names(designs)) {
  z <- designs[[id]]; scenarios <- scenario_grid(z$plan, z$group)
  csv(z$candidates, paste0("calibration/", id, ".csv"))
  for (i in seq_len(nrow(scenarios))) {
    row <- scenarios[i, ]; ix <- length(operating_rows) + 1L
    operating_rows[[ix]] <- cbind(design = id, group = z$group, method = z$plan$method,
      maximum_n = max(z$plan$visits), row, evaluate_policies(row$treatment_rate, z$limits))
    simulated <- simulate_patients(z, row$treatment_rate, B,
      trial_stream_seed(id, row$scenario, study$seed))
    mc_rows[[ix]] <- cbind(design = id, scenario = row$scenario, simulated)
  }
  ps <- seq(.10, .70, by = .005)
  curve_rows[[length(curve_rows) + 1L]] <- cbind(design = id, method = z$plan$method,
    probability = ps, do.call(rbind, lapply(ps, evaluate_policies, limits = z$limits)))
  l <- z$limits
  boundary_rows[[length(boundary_rows) + 1L]] <- data.frame(design = id,
    enrolled = l$visits, futility = as.vector(l$futility), efficacy = as.vector(l$efficacy),
    cutoff_f = as.vector(l$cutoff_f), cutoff_e = as.vector(l$cutoff_e))
  message("Exact + patient simulation: ", id)
}
operating <- do.call(rbind, operating_rows)
mc <- simultaneous_intervals(do.call(rbind, mc_rows))
seeds <- unique(mc[c("design", "scenario", "seed")]); stopifnot(!anyDuplicated(seeds$seed))
curves <- do.call(rbind, curve_rows); boundaries <- do.call(rbind, boundary_rows)
checks <- numerical_audit(designs); claims <- claim_audit(operating)
csv(calibration, "tables/calibration.csv"); csv(operating, "tables/operating_characteristics.csv")
csv(curves, "tables/curves.csv"); csv(boundaries, "tables/decision_boundaries.csv")
csv(mc, "validation/monte_carlo.csv"); csv(checks, "validation/numerical_checks.csv")
csv(claims, "validation/manuscript_claims.csv"); csv(seeds, "validation/seeds.csv")
stopifnot(all(mc$covered), all(checks$passed), all(claims$passed))
analysis <- list(version = study$version, smoke = smoke, B = B, settings = study,
  designs = designs, calibration = calibration, operating = operating, curves = curves,
  boundaries = boundaries, mc = mc, checks = checks, claims = claims,
  common_ceiling = ceiling)
saveRDS(analysis, "results/analysis.rds", version = 3)
source("R/presentation.R"); create_presentation(analysis)
source("scripts/audit_figures.R")
writeLines(trimws(capture.output(sessionInfo()), which = "right"), "results/sessionInfo.txt")
write_integrity_manifest()
message("PASS: independent study and output generation complete.")
