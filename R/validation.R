numerical_audit <- function(designs) {
  rows <- list()
  record <- function(id, name, error, tolerance = 1e-8) {
    rows[[length(rows) + 1L]] <<- data.frame(design = id, check = name,
      error = error, tolerance = tolerance, passed = error < tolerance)
  }
  for (id in names(designs)) {
    fit <- designs[[id]]; plan <- fit$plan
    for (p in unique(c(0, plan$benchmark + plan$margin,
                       plan$benchmark + plan$margin + plan$gain, 1))) {
      actual <- unlist(evaluate_policies(p, fit$limits))
      expected <- enumerate_paths(p, fit$limits)
      record(id, paste("path enumeration at", format(p, digits = 9)), max(abs(actual - expected)))
    }
    if (plan$method == "HBOP2-FE") for (k in seq_along(plan$visits)) {
      n <- plan$visits[k]
      x <- unique(pmin(n, pmax(0, c(0, n, fit$limits$futility[1, k], fit$limits$efficacy[1, k]))))
      difference <- vapply(x, function(v) abs(fit$posterior[[k]][v + 1L] -
        posterior_chance(plan, v, n, reverse = TRUE)), numeric(1))
      record(id, paste("reverse posterior integral at look", k), max(difference))
    }
    for (i in unique(c(1L, floor(nrow(fit$candidates) / 2), nrow(fit$candidates)))) {
      theta <- fit$candidates[i, c("lambda", "gamma", "eta"), drop = FALSE]
      limits <- decision_limits(plan, theta, fit$posterior)
      actual <- fit$candidates[i, c("type1", "power")]
      expected <- vapply(c(plan$benchmark + plan$margin,
        plan$benchmark + plan$margin + plan$gain), function(p)
          unname(enumerate_paths(p, limits)["go"]), numeric(1))
      record(id, paste("grid row", i, "versus independent paths"), max(abs(unlist(actual) - expected)))
    }
  }
  do.call(rbind, rows)
}

claim_audit <- function(operating, reference_file = "tests/reference_values.csv") {
  claims <- read.csv(reference_file, stringsAsFactors = FALSE)
  claims$actual <- vapply(seq_len(nrow(claims)), function(i) {
    row <- operating[operating$design == claims$design[i] &
      operating$scenario == claims$scenario[i], , drop = FALSE]
    stopifnot(nrow(row) == 1L)
    as.numeric(row[[claims$metric[i]]])
  }, numeric(1))
  claims$passed <- mapply(function(actual, expected, digits)
    round(actual, digits) == expected, claims$actual, claims$expected, claims$digits)
  claims
}

write_integrity_manifest <- function() {
  paths <- sort(list.files(c("R", "config", "scripts", "tests", "docs", "manuscript", ".github", "results"),
    recursive = TRUE, full.names = TRUE, all.files = TRUE))
  paths <- paths[!basename(paths) %in% c("manifest.csv", ".DS_Store", "run.log")]
  paths <- sort(c(paths, "README.md", "LICENSE", "CITATION.cff", ".gitignore", ".gitattributes"))
  write.csv(data.frame(path = paths, bytes = file.info(paths)$size,
    md5 = unname(tools::md5sum(paths))), "results/manifest.csv", row.names = FALSE)
}
