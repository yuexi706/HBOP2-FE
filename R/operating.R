# Matrix propagation evaluates every candidate at once, for any increasing schedule.
# A separate path enumerator and a patient-level simulator provide cross-checks.
evaluate_policies <- function(probability, limits) {
  stopifnot(length(probability) == 1L, is.finite(probability),
            probability >= 0, probability <= 1)
  count <- nrow(limits$futility); stages <- length(limits$visits)
  survivor <- matrix(1, 1L, count); previous <- 0L
  ef <- ee <- fg <- fn <- en <- en2 <- numeric(count)
  for (k in seq_len(stages)) {
    n <- limits$visits[k]; increment <- n - previous
    transition <- outer(0:n, 0:previous, function(to, from)
      dbinom(to - from, increment, probability))
    arriving <- transition %*% survivor
    no <- outer(0:n, limits$futility[, k], "<=")
    yes <- outer(0:n, limits$efficacy[, k], ">=")
    failure <- colSums(arriving * no); success <- colSums(arriving * yes)
    en <- en + n * (failure + success)
    en2 <- en2 + n^2 * (failure + success)
    if (k < stages) { ef <- ef + failure; ee <- ee + success
    } else { fn <- failure; fg <- success }
    survivor <- arriving * (!no & !yes); previous <- n
  }
  stopifnot(max(abs(ef + ee + fg + fn - 1)) < 1e-9,
    max(abs(survivor)) < 1e-9)
  data.frame(go = ee + fg, en = en, early_futility = ef,
    early_efficacy = ee, final_go = fg, final_no_go = fn,
    reach_final = fg + fn, variance_n = pmax(0, en2 - en^2))
}

enumerate_paths <- function(probability, limits) {
  stopifnot(nrow(limits$futility) == 1L)
  visits <- limits$visits; kmax <- length(visits)
  totals <- c(go = 0, en = 0, early_futility = 0, early_efficacy = 0,
              final_go = 0, final_no_go = 0, reach_final = 0, second_n = 0)
  visit <- function(k, x, mass) {
    previous <- if (k == 1L) 0L else visits[k - 1L]
    step <- visits[k] - previous
    for (added in 0:step) {
      total <- x + added; weight <- mass * dbinom(added, step, probability)
      if (weight == 0) next
      fail <- total <= limits$futility[1, k]
      win <- total >= limits$efficacy[1, k]
      if (!fail && !win) { visit(k + 1L, total, weight); next }
      if (k < kmax) event <- if (win) "early_efficacy" else "early_futility"
      else event <- if (win) "final_go" else "final_no_go"
      totals[event] <<- totals[event] + weight
      if (win) totals["go"] <<- totals["go"] + weight
      if (k == kmax) totals["reach_final"] <<- totals["reach_final"] + weight
      totals["en"] <<- totals["en"] + weight * visits[k]
      totals["second_n"] <<- totals["second_n"] + weight * visits[k]^2
    }
  }
  visit(1L, 0L, 1)
  c(totals[names(totals) != "second_n"], variance_n =
    unname(totals["second_n"] - totals["en"]^2))
}

calibrate_plan <- function(plan, grid = parameter_space(), ceiling = .10) {
  stopifnot(is.finite(ceiling), ceiling >= 0, ceiling <= 1)
  pp <- posterior_lookup(plan); limits <- decision_limits(plan, grid, pp)
  null <- evaluate_policies(plan$benchmark + plan$margin, limits)
  alternative <- evaluate_policies(plan$benchmark + plan$margin + plan$gain, limits)
  candidates <- cbind(grid, type1 = null$go, power = alternative$go,
    null_n = null$en, null_futility = null$early_futility,
    null_efficacy = null$early_efficacy, alternative_n = alternative$en,
    feasible = null$go <= ceiling)
  feasible <- which(candidates$feasible)
  if (!length(feasible)) stop("No feasible candidate under the unrounded ceiling")
  d <- candidates[feasible, ]
  ranking <- order(-round(d$power, 12), round(d$null_n, 12),
    -round(d$null_futility, 12), round(d$null_efficacy, 12),
    d$lambda, d$gamma, d$eta)
  winner <- feasible[ranking[1]]
  list(plan = plan, theta = grid[winner, , drop = FALSE],
    limits = one_policy(limits, winner), posterior = pp,
    candidates = candidates, selected = candidates[winner, , drop = FALSE],
    ceiling = ceiling)
}

trial_stream_seed <- function(design, scenario, root = 20261206L) {
  h <- as.double(root)
  for (v in utf8ToInt(paste(design, scenario, sep = "/")))
    h <- (h * 167 + v) %% 2147483646
  as.integer(h + 1)
}

simulate_patients <- function(fit, probability, replicates, seed) {
  stopifnot(replicates >= 2L, replicates == floor(replicates),
    probability >= 0, probability <= 1)
  RNGkind("L'Ecuyer-CMRG"); set.seed(seed)
  plan <- fit$plan; kmax <- length(plan$visits)
  # Generate individual Bernoulli outcomes. Decisions use PP cutoffs, not count limits.
  status <- rep("ongoing", replicates); count <- integer(replicates)
  end_n <- integer(replicates); previous <- 0L
  for (k in seq_len(kmax)) {
    alive <- which(status == "ongoing")
    if (!length(alive)) break
    for (patient in seq_len(plan$visits[k] - previous))
      count[alive] <- count[alive] + rbinom(length(alive), 1L, probability)
    chance <- fit$posterior[[k]][count[alive] + 1L]
    ratio <- plan$visits[k] / max(plan$visits)
    if (k < kmax) {
      low <- fit$theta$lambda * ratio^fit$theta$gamma
      high <- 1 - (1 - fit$theta$lambda) * ratio^fit$theta$eta
      fail <- chance < low; win <- chance >= high
      status[alive[fail]] <- "early_futility"; status[alive[win]] <- "early_efficacy"
      end_n[alive[fail | win]] <- plan$visits[k]
    } else {
      status[alive] <- ifelse(chance >= fit$theta$lambda, "final_go", "final_no_go")
      end_n[alive] <- plan$visits[k]
    }
    previous <- plan$visits[k]
  }
  stopifnot(!any(status == "ongoing"), all(end_n > 0))
  indicators <- list(go = status %in% c("early_efficacy", "final_go"),
    en = end_n, early_futility = status == "early_futility",
    early_efficacy = status == "early_efficacy", final_go = status == "final_go",
    final_no_go = status == "final_no_go", reach_final = end_n == max(plan$visits))
  exact <- evaluate_policies(probability, fit$limits)
  do.call(rbind, lapply(names(indicators), function(metric) {
    v <- indicators[[metric]]; truth <- exact[[metric]]
    variance <- if (metric == "en") exact$variance_n else truth * (1 - truth)
    data.frame(metric = metric, estimate = mean(v), exact = truth,
      se = sqrt(variance / replicates), successes = if (metric == "en") NA else sum(v),
      replicates = replicates, seed = seed)
  }))
}

simultaneous_intervals <- function(comparisons) {
  m <- nrow(comparisons); tail <- .01 / (2 * m)
  lo <- hi <- numeric(m)
  for (i in seq_len(m)) {
    d <- comparisons[i, ]; n <- d$replicates
    if (d$metric == "en") {
      lo[i] <- d$estimate - qnorm(1 - tail) * d$se
      hi[i] <- d$estimate + qnorm(1 - tail) * d$se
    } else {
      x <- d$successes
      lo[i] <- if (x == 0) 0 else qbeta(tail, x, n - x + 1)
      hi[i] <- if (x == n) 1 else qbeta(1 - tail, x + 1, n - x)
    }
  }
  comparisons$lower <- lo; comparisons$upper <- hi
  comparisons$covered <- comparisons$exact >= lo - 1e-12 & comparisons$exact <= hi + 1e-12
  comparisons$z <- ifelse(comparisons$se > 0,
    (comparisons$estimate - comparisons$exact) / comparisons$se, 0)
  comparisons
}
