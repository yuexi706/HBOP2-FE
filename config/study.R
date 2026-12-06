# Scientific inputs. Editing a benchmark, margin or gain updates scenarios too.
study <- list(version = "0.3.0", B = 100000L, seed = 20261206L, alpha = .10,
  primary = list(history = c(60, 200), visits = c(20L, 40L, 60L),
                 benchmark = .30, gain = .15, margin = 0, cap = 30, quality = 1),
  case = list(history = c(174, 637), visits = c(20L, 40L, 60L),
              benchmark = 174 / 637, gain = .20, margin = 0, cap = 30, quality = 1),
  case_sizes = c(30L, 45L, 60L),
  sensitivity = expand.grid(cap = c(10, 20, 30, 50), quality = c(.50, .75, 1)))

build_experiment <- function(settings = study) {
  registry <- list()
  insert <- function(id, args, group, method = "HBOP2-FE") {
    args$method <- method
    registry[[id]] <<- list(plan = do.call(trial_plan, args), group = group)
  }
  insert("primary_hb", settings$primary, "primary")
  insert("primary_fixed", settings$primary, "primary", "BOP2-FE")
  for (i in seq_len(nrow(settings$sensitivity))) {
    args <- settings$primary; args$cap <- settings$sensitivity$cap[i]
    args$quality <- settings$sensitivity$quality[i]
    insert(sprintf("sensitivity_%02d", i), args, "borrowing")
  }
  for (size in settings$case_sizes) {
    stopifnot(size %% 3L == 0L)
    args <- settings$case; args$visits <- as.integer(size * c(1, 2, 3) / 3)
    suffix <- if (size == max(settings$case$visits)) "" else paste0("_n", size)
    insert(if (suffix == "") "case_hb_optimized" else paste0("case_hb", suffix), args, "case")
    insert(paste0("case_fixed", suffix), args, "case", "BOP2-FE")
  }
  for (cap in c(10, 50)) {
    args <- settings$case; args$cap <- cap
    insert(paste0("case_cap", cap), args, "case")
  }
  args <- settings$case; args$quality <- .5
  insert("case_discounted", args, "case")
  registry
}

scenario_grid <- function(plan, group) {
  p <- plan$benchmark; d <- plan$margin; gain <- plan$gain
  if (group != "case") {
    comparator <- p + c(0, 0, .05, .10, -.05, -.10)
    rate <- comparator + d + c(0, gain, 0, 0, gain, gain)
    labels <- c("Compatible null", "Compatible alternative", "Target null +0.05",
                "Target null +0.10", "Target alternative -0.05", "Target alternative -0.10")
    prefix <- "S"; null <- c(TRUE, FALSE, TRUE, TRUE, FALSE, FALSE)
  } else {
    comparator <- p + c(0, 0, 0, 0, .05, .10, -.05, -.10, -.05, .05)
    rate <- p + d + c(0, gain, .10, .15, .05, .10, -.05, -.10, gain - .05, gain + .05)
    labels <- c("Compatible null", "Compatible alternative", "Improvement 0.10",
      "Improvement 0.15", "Target null +0.05", "Target null +0.10", "Target null -0.05",
      "Target null -0.10", "Target alternative -0.05", "Target alternative +0.05")
    prefix <- "K"; null <- c(TRUE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
  }
  stopifnot(all(comparator >= 0 & comparator <= 1), all(rate >= 0 & rate <= 1))
  data.frame(scenario = paste0(prefix, seq_along(rate)), purpose = labels,
    target_comparator = comparator, treatment_rate = rate,
    estimand = ifelse(null, "Type I error", "Power"))
}
