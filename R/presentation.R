figure_ids <- c("01_primary", "02_mismatch", "03_borrowing", "04_calibration",
  "05_case_decisions", "06_case_curves", "07_monte_carlo", "08_common_ceiling", "09_case_sizes")

figure_source_data <- function(a) {
  cal <- a$calibration
  mismatch_ids <- c("primary_fixed", "primary_hb", "sensitivity_09", "sensitivity_10", "sensitivity_12")
  mismatch <- do.call(rbind, lapply(mismatch_ids, function(id) {
    z <- a$curves[a$curves$design == id, ]; p <- a$designs[[id]]$plan
    do.call(rbind, lapply(c(FALSE, TRUE), function(alt) {
      target <- z$probability - p$margin - if (alt) p$gain else 0
      keep <- target >= .20 & target <= .45
      data.frame(design = id, method = p$method,
        estimand = if (alt) "Power" else "Type I error",
        ess = if (p$method == "HBOP2-FE") p$ess else NA_real_,
        target_comparator = target[keep], treatment_rate = z$probability[keep], go = z$go[keep])
    }))
  }))
  grid <- do.call(rbind, lapply(c("primary_fixed", "primary_hb"), function(id)
    cbind(design = id, unique(a$designs[[id]]$candidates[c("type1", "power", "feasible")]))))
  sizes <- c("case_hb_n30", "case_hb_n45", "case_hb_optimized", "case_fixed_n30", "case_fixed_n45", "case_fixed")
  list(a$curves[a$curves$design %in% c("primary_hb", "primary_fixed"), ], mismatch,
    merge(a$operating[a$operating$group == "borrowing", ], cal[c("design", "ess")], by = "design"),
    grid, a$boundaries[a$boundaries$design %in% c("case_fixed", "case_hb_optimized"), ],
    a$curves[a$curves$design %in% c("case_hb_optimized", "case_fixed"), ],
    a$mc[a$mc$metric %in% c("go", "en"), ],
    cal[cal$group %in% c("primary", "common"), ], cal[cal$design %in% sizes, ])
}

create_presentation <- function(a) {
  palette <- c("BOP2-FE" = "#244B73", "HBOP2-FE" = "#B24E29")
  line_types <- c("BOP2-FE" = 2, "HBOP2-FE" = 1)
  cal <- a$calibration; oc <- a$operating
  plot_data <- figure_source_data(a)
  dir.create("results/figure_data", showWarnings = FALSE, recursive = TRUE)
  for (i in seq_along(plot_data)) write.csv(plot_data[[i]],
    paste0("results/figure_data/figure_", figure_ids[i], ".csv"), row.names = FALSE)
  get <- function(id) cal[cal$design == id, , drop = FALSE]
  draw_curves <- function(ids) {
    d <- a$curves[a$curves$design %in% ids, ]
    par(mfrow = c(1, 2), cex = 1, mar = c(4.2, 4.4, 1.8, .7), mgp = c(2.7, .8, 0))
    for (metric in c("go", "en")) {
      plot(range(d$probability), if (metric == "go") c(0, 1) else range(d$en), type = "n",
        xlab = "Treatment response probability", ylab = if (metric == "go") "Probability of go" else "Expected current-trial N")
      p <- a$designs[[ids[1]]]$plan
      abline(v = c(p$benchmark + p$margin, p$benchmark + p$margin + p$gain), col = "#7C858D", lty = 3)
      for (method in names(palette)) {
        z <- d[d$method == method, ]; lines(z$probability, z[[metric]], col = palette[method], lty = line_types[method], lwd = 2)
      }
      legend(if (metric == "go") "bottomright" else "topright", names(palette),
        col = palette, lty = line_types, lwd = 2, bty = "n", cex = .8)
      mtext(if (metric == "go") "a" else "b", side = 3, line = .5, adj = 0, font = 2)
    }
  }
  drawings <- list()
  drawings[[1]] <- function() draw_curves(c("primary_hb", "primary_fixed"))
  drawings[[2]] <- function() {
    ids <- c("primary_fixed", "primary_hb", "sensitivity_09", "sensitivity_10", "sensitivity_12")
    colors <- c("#244B73", "#B24E29", "#008678", "#9C7915", "#805A9A")
    labels <- vapply(ids, function(id) if (id == "primary_fixed") "BOP2-FE" else paste0("HB: ESS ", get(id)$ess), character(1))
    par(mfrow = c(1, 2), cex = 1, mar = c(4.2, 4.4, 1.8, .7), mgp = c(2.7, .8, 0))
    for (alternative in c(FALSE, TRUE)) {
      plot(c(.20, .45), c(0, 1), type = "n", xlab = "Target comparator truth",
        ylab = if (alternative) "Power" else "Type I error")
      for (j in seq_along(ids)) {
        d <- plot_data[[2]]
        z <- d[d$design == ids[j] & d$estimand == if (alternative) "Power" else "Type I error", ]
        lines(z$target_comparator, z$go, col = colors[j], lty = j, lwd = 1.6)
      }
      abline(v = a$settings$primary$benchmark, col = "#7C858D", lty = 3)
      if (!alternative) abline(h = a$settings$alpha, col = "#7C858D", lty = 2)
      legend(if (alternative) "bottomright" else "topleft", labels, col = colors,
        lty = seq_along(ids), bty = "n", cex = .82)
      mtext(if (alternative) "b" else "a", side = 3, line = .5, adj = 0, font = 2)
    }
  }
  drawings[[3]] <- function() {
    par(mfrow = c(3, 1), cex = 1, mar = c(3.7, 4.5, 1.7, .7), mgp = c(2.7, .8, 0))
    d <- plot_data[[3]]
    groups <- list(c("S1", "S3", "S4"), c("S2", "S5", "S6"), c("S1", "S2"))
    colors <- c("S1" = "#244B73", "S2" = "#B24E29", "S3" = "#008678", "S4" = "#805A9A", "S5" = "#9C7915", "S6" = "#57656F")
    for (j in 1:3) {
      subset <- d[d$scenario %in% groups[[j]], ]; metric <- if (j == 3) "en" else "go"
      plot(range(d$ess), if (metric == "go") c(0, 1) else range(a$settings$primary$visits), type = "n", xlab = "Effective external size", ylab = c("Type I error", "Power", "Expected current N")[j])
      for (s in groups[[j]]) {
        z <- unique(subset[subset$scenario == s, c("ess", metric)]); z <- z[order(z$ess), ]
        index <- match(s, names(colors))
        lines(z$ess, z[[metric]], col = colors[s], type = "b", pch = index,
          lty = index, cex = .8, lwd = 1.2)
      }
      legend("topright", groups[[j]], col = colors[groups[[j]]],
        lty = match(groups[[j]], names(colors)), pch = match(groups[[j]], names(colors)),
        bty = "n", cex = .82, ncol = length(groups[[j]]))
      mtext(letters[j], side = 3, line = .3, adj = 0, font = 2)
    }
  }
  drawings[[4]] <- function() {
    par(mfrow = c(1, 2), cex = 1, mar = c(4.2, 4.4, 1.8, .7), mgp = c(2.7, .8, 0))
    for (id in c("primary_fixed", "primary_hb")) {
      z <- a$designs[[id]]; d <- plot_data[[4]][plot_data[[4]]$design == id, ]
      plot(d$type1, d$power, xlim = c(0, .65), ylim = c(0, 1),
        pch = ifelse(d$feasible, 16, 1), cex = .45,
        col = ifelse(d$feasible, "#244B73", "#8A8F96"),
        xlab = "Exact type I error", ylab = "Exact compatible power")
      abline(v = z$ceiling, lty = 2); points(z$selected$type1, z$selected$power, pch = 23, bg = "#E8AE48", cex = 1.2)
      mtext(if (id == "primary_fixed") "a" else "b", side = 3, line = .5, adj = 0, font = 2)
    }
  }
  drawings[[5]] <- function() {
    par(mfrow = c(2, 1), cex = 1, mar = c(3.5, 4.7, 2, .7), mgp = c(2.5, .7, 0))
    for (id in c("case_fixed", "case_hb_optimized")) {
      z <- a$designs[[id]]; l <- z$limits; kmax <- length(l$visits)
      plot(c(-.5, max(l$visits) + 16), c(kmax + .6, .4), type = "n", yaxt = "n",
        xlab = "Cumulative responses", ylab = "Current-trial N")
      mtext(if (id == "case_fixed") "a" else "b", side = 3, line = .5, adj = 0, font = 2)
      axis(2, at = seq_len(kmax), labels = l$visits, las = 1)
      for (k in seq_len(kmax)) {
        f <- l$futility[1, k]; e <- l$efficacy[1, k]; n <- l$visits[k]
        rect(-.5, k - .25, f + .5, k + .25, col = "#8D4939", density = 18,
          angle = 45, border = "#8D4939")
        if (e > f + 1) rect(f + .5, k - .25, e - .5, k + .25, col = "#E3E8EC", border = NA)
        rect(e - .5, k - .25, n + .5, k + .25, col = "#4A7895", border = NA)
        text(n + 1, k, paste0("F<=", f, "; E>=", e), pos = 4, cex = .82, xpd = TRUE)
      }
    }
  }
  drawings[[6]] <- function() draw_curves(c("case_hb_optimized", "case_fixed"))
  drawings[[7]] <- function() {
    par(mfrow = c(1, 2), cex = 1, mar = c(4.7, 4.4, 1.8, .7), mgp = c(3, .8, 0))
    for (metric in c("go", "en")) {
      z <- a$mc$z[a$mc$metric == metric]
      hist(z, breaks = 18, col = "#4A7895", border = "white", main = "",
        xlab = "(MC - exact) / reference SE", xlim = c(-5, 5))
      abline(v = c(-3, 3), lty = 2, col = "#B24E29")
      mtext(if (metric == "go") "a" else "b", side = 3, line = .5, adj = 0, font = 2)
    }
  }
  drawings[[8]] <- function() {
    par(mfrow = c(1, 2), cex = 1, mar = c(4.2, 4.4, 1.8, .7), mgp = c(2.7, .8, 0))
    d <- plot_data[[8]]
    for (metric in c("type1", "alternative_n")) {
      plot(range(d[[metric]]), c(.80, .90), type = "n", xlab = if (metric == "type1") "Achieved type I error" else "Alternative E(N)", ylab = "Exact compatible power")
      for (method in names(palette)) {
        z <- d[d$method == method, ]; lines(z[[metric]], z$power, col = palette[method], lty = line_types[method])
        shape <- if (method == "HBOP2-FE") ifelse(z$group == "common", 1, 16) else ifelse(z$group == "common", 0, 15)
        points(z[[metric]], z$power, col = palette[method], pch = shape, cex = 1.2)
      }
      legend("topleft", c("HBOP2-FE", "BOP2-FE", "Nominal ceiling", "Tighter ceiling"),
        col = c(palette["HBOP2-FE"], palette["BOP2-FE"], "black", "black"), pch = c(16, 15, 16, 1), lty = c(1, 2, NA, NA), bty = "n", cex = .82)
      mtext(if (metric == "type1") "a" else "b", side = 3, line = .5, adj = 0, font = 2)
    }
  }
  drawings[[9]] <- function() {
    ids <- c("case_hb_n30", "case_hb_n45", "case_hb_optimized", "case_fixed_n30", "case_fixed_n45", "case_fixed")
    d <- plot_data[[9]]
    par(mfrow = c(1, 2), cex = 1, mar = c(4.2, 4.4, 1.8, .7), mgp = c(2.7, .8, 0))
    for (metric in c("power", "alternative_n")) {
      plot(range(d$maximum_n), if (metric == "power") c(.80, 1) else c(0, max(d$maximum_n)), type = "n", xlab = "Maximum current-trial N", ylab = if (metric == "power") "Exact compatible power" else "Alternative E(N)")
      for (method in names(palette)) {
        z <- d[d$method == method, ]; z <- z[order(z$maximum_n), ]
        lines(z$maximum_n, z[[metric]], type = "b", col = palette[method], lty = line_types[method],
          pch = if (method == "BOP2-FE") 0 else 16, cex = if (method == "BOP2-FE") 1.1 else .8)
      }
      legend("topleft", names(palette), col = palette, lty = line_types, bty = "n", cex = .8)
      mtext(if (metric == "power") "a" else "b", side = 3, line = .5, adj = 0, font = 2)
    }
  }
  for (i in seq_along(drawings)) for (extension in c("pdf", "eps", "svg", "png", "tiff")) {
    path <- file.path("results/figures", paste0("figure_", figure_ids[i], ".", extension))
    width <- 174 / 25.4
    height <- if (i == 3) 185 / 25.4 else if (i == 5) 135 / 25.4 else 95 / 25.4
    switch(extension,
      pdf = cairo_pdf(path, width = width, height = height, family = "sans", pointsize = 11),
      eps = cairo_ps(path, width = width, height = height, family = "sans", pointsize = 11, onefile = FALSE),
      svg = svg(path, width = width, height = height, family = "sans", pointsize = 11),
      png = png(path, width = width, height = height, units = "in", res = 300, type = "cairo", pointsize = 11),
      tiff = tiff(path, width = width, height = height, units = "in", res = 1200, type = "cairo", pointsize = 11, compression = "lzw"))
    par(las = 1, bty = "l")
    drawings[[i]](); dev.off()
  }
  write_report(a)
}

html_escape <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
latex_escape <- function(s) {
  for (ch in c("_", "%", "&", "#")) s <- gsub(ch, paste0("\\", ch), s, fixed = TRUE)
  s
}
write_report <- function(a) {
  c <- a$calibration; o <- a$operating
  calibration_columns <- c("design", "method", "maximum_n", "ceiling", "lambda", "gamma", "eta", "type1", "power", "null_n", "alternative_n")
  main_ids <- c("primary_hb", "primary_fixed", "case_hb_optimized", "case_fixed")
  case_ids <- c("case_hb_n30", "case_hb_n45", "case_hb_optimized", "case_fixed_n30", "case_fixed_n45", "case_fixed")
  tables <- list(
    o[o$group == "primary", c("scenario", "method", "target_comparator", "treatment_rate", "go", "en", "early_futility", "early_efficacy")],
    c[c$design %in% main_ids, calibration_columns],
    c[c$group == "borrowing", c("design", "cap", "quality", "ess", "type1", "power", "null_n", "alternative_n")],
    a$boundaries[a$boundaries$design %in% main_ids, ],
    o[o$design %in% c("case_hb_optimized", "case_fixed", "case_cap10", "case_cap50", "case_discounted"),
      c("design", "scenario", "target_comparator", "treatment_rate", "go", "en", "early_futility", "early_efficacy")],
    c[c$design %in% case_ids, calibration_columns],
    c[c$group %in% c("primary", "common"), calibration_columns])
  titles <- c("Primary operating characteristics", "Baseline calibration", "Recalibrated borrowing sensitivity",
    "Current response-count boundaries", "Corrected case scenarios", "Case sample-size candidates", "Common alpha-ceiling comparison")
  html_tables <- character(length(tables))
  for (i in seq_along(tables)) {
    d <- tables[[i]]; write.csv(d, sprintf("results/tables/table_%02d.csv", i), row.names = FALSE)
    shown <- as.data.frame(lapply(d, function(z) if (is.numeric(z)) formatC(z, digits = 4, format = "f") else z), stringsAsFactors = FALSE)
    latex_rows <- apply(shown, 1, function(row) paste0(paste(latex_escape(row), collapse = " & "), " \\\\"))
    writeLines(c("\\begin{table*}[t]", "\\centering\\small", paste0("\\caption{", titles[i], "}"),
      "\\resizebox{\\textwidth}{!}{%", paste0("\\begin{tabular}{", paste(rep("l", ncol(d)), collapse = ""), "}"), "\\toprule",
      paste0(paste(latex_escape(names(d)), collapse = " & "), " \\\\"), "\\midrule", latex_rows,
      "\\bottomrule\\end{tabular}}", "\\end{table*}"), sprintf("results/tables/table_%02d.tex", i))
    rows <- apply(shown, 1, function(row) paste0("<tr><td>", paste(html_escape(row), collapse = "</td><td>"), "</td></tr>"))
    html_tables[i] <- paste0("<h3>Table ", i, ". ", titles[i], "</h3><div class='scroll'><table><thead><tr><th>",
      paste(html_escape(names(d)), collapse = "</th><th>"), "</th></tr></thead><tbody>", paste(rows, collapse = "\n"), "</tbody></table></div>")
  }
  captions <- c(
    "Primary exact curves conditional on the completed ECA 60/200. Panel a shows go probability; panel b shows E(N), counting current patients only. Guides mark the planning null and alternative. These are deterministic exact curves, so Monte Carlo error bars do not apply.",
    "Target-comparator drift with unchanged ECA and boundaries. Panel A is the target null; panel B adds the planned gain. Cap alternatives are separately calibrated. Curves can overlap when integer policies coincide.",
    "Primary cap/quality sensitivity across all six scenarios: panel a shows target-null error, b target-alternative power and c patient use. Equal effective external sizes are plotted once; lines connect the evaluated settings, not an assumed smooth relationship. Line and point styles identify scenarios in monochrome.",
    "Primary full-grid attainable error/power pairs: a fixed-null BOP2-FE, b HBOP2-FE. Duplicate pairs are plotted once; all 13,000 candidates per method are saved. Diamonds mark selected policies; filled circles are feasible and open circles exceed the compatible-null ceiling. Both panels use the same axes.",
    "N=60 corrected-case count rules: a fixed-null BOP2-FE, b HBOP2-FE. Hatched bars indicate futility/no-go; unhatched light bars indicate continuation; solid bars indicate efficacy/go. F is the largest futility count and E the smallest efficacy count. Apply only to ongoing trials.",
    "Corrected-case exact operating curves with ECA 174/637 and exact planning null 174/637: a go probability, b current E(N). The alternative adds 0.20. Methods are separately calibrated; no Monte Carlo error bars apply to these exact curves.",
    "Patient-level Bernoulli simulation versus exact results: a go probability, b expected N. Dashed +/-3 guides are descriptive, not pass/fail thresholds. Formal checks use all seven metrics and simultaneous diagnostic intervals; see the validation CSV.",
    "Nominal and tighter common ceilings: a achieved error versus power, b alternative E(N) versus power. Circles identify HBOP2-FE and squares fixed-null BOP2-FE. Filled points use 0.10; hollow points use the unrounded achieved primary fixed-null error. Coincident fixed-null points reflect the same policy. Attained alpha values remain unequal; these are conditional exact operating characteristics, not clinical efficacy estimates.",
    "Corrected-case N=30/45/60 candidates: a exact power, b alternative E(N). HBOP2-FE holds cap 30 and q=1, including at N=30. The N=30 points coincide because the selected count policies are identical. Connecting segments guide the eye between three evaluated designs; intermediate sizes were not calibrated. Three candidates do not establish a globally minimum N or clinical recommendations.")
  writeLines(paste0("Figure ", seq_along(captions), ". ", captions), "docs/figure_captions.txt")
  ph <- c[c$design == "primary_hb", ]; pf <- c[c$design == "primary_fixed", ]
  kh <- c[c$design == "case_hb_optimized", ]; kf <- c[c$design == "case_fixed", ]
  primary <- sprintf("Compatible primary error: %.6f vs %.6f; power: %.6f vs %.6f; alternative E(N): %.2f vs %.2f (HBOP2-FE vs fixed-null BOP2-FE). Greater power accompanies greater patient use; these results do not establish efficiency dominance.", ph$type1, pf$type1, ph$power, pf$power, ph$alternative_n, pf$alternative_n)
  case <- sprintf("With ECA 174/637, planning null exactly 174/637 and gain 0.20, N=60 errors are %.6f and %.6f, powers %.6f and %.6f, and alternative E(N) %.2f and %.2f. The historical count correction and exact-null convention are separate changes from the source draft.", kh$type1, kf$type1, kh$power, kf$power, kh$alternative_n, kf$alternative_n)
  stress <- sprintf("At target nulls 0.35 and 0.40, primary HBOP2-FE go probabilities are %.4f and %.4f. Fixed-null BOP2-FE also inflates. Calibration controls only the compatible null; it does not guarantee control under comparator drift.",
    o$go[o$design == "primary_hb" & o$scenario == "S3"], o$go[o$design == "primary_hb" & o$scenario == "S4"])
  validation <- sprintf("%d design objects, %d scenario-design combinations, B=%s current trials each, %d deterministic checks, %d fixed manuscript claims and %d Monte Carlo metric comparisons passed. Probability intervals are Bonferroni 99%% family Clopper-Pearson intervals. Mean-N intervals use a normal approximation with exact N variance, so the overall family diagnostic is approximate.",
    length(a$designs), nrow(o), format(a$B, big.mark = ","), nrow(a$checks), nrow(a$claims), nrow(a$mc))
  scope <- "This is aggregate, fixed-ECA methodology. Priors are independent Beta(0.5,0.5); w=q*min(1,cap/n_h). The ECA informs the comparator only and is never resampled. Cap, q and case effect assumptions require clinical justification. Patient-level PS, new BOP2m/futility-only comparisons, expanded primary setting experiments, delayed outcomes and enrollment overshoot are not implemented research contributions. Numerical verification does not establish clinical transportability."
  writeLines(c("# Independently generated results", "", primary, "", stress, "", case, "", validation, "", scope), "docs/results.md")
  figures <- vapply(seq_along(captions), function(i) paste0("<figure><img src='figures/figure_", figure_ids[i], ".svg'><figcaption>Figure ", i, ". ", html_escape(captions[i]), "</figcaption></figure>"), character(1))
  paragraph <- function(text) paste0("<p>", html_escape(text), "</p>")
  writeLines(c("<!doctype html><html lang='en'><meta charset='utf-8'><meta name='viewport' content='width=device-width,initial-scale=1'><title>HBOP2-FE independent study</title>",
    "<style>body{font:16px/1.65 Georgia,serif;color:#24313a;margin:36px auto;max-width:1100px;padding:0 24px}h1,h2,h3{font-family:Arial,sans-serif;color:#244b73}h2{border-top:1px solid #ccd4da;padding-top:20px;margin-top:36px}.scroll{overflow:auto}table{border-collapse:collapse;font:12px/1.5 Arial,sans-serif;width:100%}th,td{padding:8px;white-space:nowrap;text-align:right;border-bottom:1px solid #e4e9ec}th{background:#edf2f6}img{width:100%;height:auto}figure{margin:28px 0}figcaption{font:13px/1.6 Arial,sans-serif;color:#52616b}.notice{background:#edf2f6;padding:16px;border-left:4px solid #244b73}</style>",
    "<h1>HBOP2-FE: independent implementation</h1>", paste0("<div class='notice'>", if (a$smoke) "SMOKE RUN ONLY" else "Full validated run", "; version ", a$version, ". R standard library only.</div>"),
    "<h2>Model and scope</h2>", paragraph(scope), "<h2>Primary analysis</h2>", paragraph(primary), html_tables[1], figures[1],
    paragraph(stress), figures[2], html_tables[3], figures[3], html_tables[2], figures[4],
    "<h2>Corrected case planning example</h2>", paragraph(case), html_tables[4], figures[5], figures[6], html_tables[5], html_tables[6], figures[9],
    "<h2>Common ceiling</h2>", html_tables[7], figures[8], "<h2>Numerical verification</h2>", paragraph(validation), figures[7], "</html>"), "results/report.html")
  write.csv(data.frame(version = a$version, smoke = a$smoke, B = a$B,
    designs = length(a$designs), combinations = nrow(o), checks = nrow(a$checks),
    claims = nrow(a$claims), mc_metrics = nrow(a$mc), passed = all(a$checks$passed) && all(a$claims$passed) && all(a$mc$covered)),
    "results/validation/summary.csv", row.names = FALSE)
  # The author-supplied section fragments are text, not an imported implementation.
  path <- "manuscript/replacements.tex"
  if (file.exists(path)) {
    text <- paste(readLines(path, warn = FALSE), collapse = "\n")
    replacement <- if (a$smoke) "% BEGIN VALIDATION_COUNTS\nSMOKE RUN ONLY: regenerate full results.\n% END VALIDATION_COUNTS" else
      sprintf("%% BEGIN VALIDATION_COUNTS\nThe independent implementation passed %d deterministic numerical checks and\n%d Monte Carlo metric comparisons from %d scenario--design combinations,\nwith %s current trials per combination. Simultaneous diagnostic intervals\nwere used. Numerical validation does not establish clinical transportability.\n%% END VALIDATION_COUNTS", nrow(a$checks), nrow(a$mc), nrow(o), format(a$B, big.mark = ","))
    text <- sub("% BEGIN VALIDATION_COUNTS[\\s\\S]*?% END VALIDATION_COUNTS", replacement, text, perl = TRUE)
    writeLines(text, path)
  }
}
