# Independent implementation of the aggregate model in manuscript Sections 2--3.
# Only R's standard library is used. All paths in the project are local.
trial_plan <- function(history = c(60, 200), visits = c(20L, 40L, 60L),
                       benchmark = .30, gain = .15, margin = 0, cap = 30,
                       quality = 1, treatment_prior = c(.5, .5),
                       control_prior = c(.5, .5), method = "HBOP2-FE") {
  whole <- function(x) all(is.finite(x) & x == floor(x))
  stopifnot(length(history) == 2L, whole(history), history[2] > 0,
    history[1] >= 0, history[1] <= history[2], length(visits) > 0,
    whole(visits), all(diff(c(0, visits)) > 0),
    length(benchmark) == 1L, is.finite(benchmark), benchmark >= 0,
    length(gain) == 1L, is.finite(gain), gain > 0,
    length(margin) == 1L, is.finite(margin), margin >= 0,
    benchmark + margin + gain <= 1, length(cap) == 1L,
    is.finite(cap), cap >= 0, length(quality) == 1L,
    is.finite(quality), quality >= 0, quality <= 1,
    length(treatment_prior) == 2L, length(control_prior) == 2L,
    all(is.finite(c(treatment_prior, control_prior))),
    all(c(treatment_prior, control_prior) > 0),
    method %in% c("HBOP2-FE", "BOP2-FE"))
  w <- quality * min(1, cap / history[2])
  structure(list(history = history, visits = as.integer(visits),
    benchmark = benchmark, gain = gain, margin = margin, cap = cap,
    quality = quality, treatment_prior = treatment_prior,
    control_prior = control_prior, method = method, weight = w,
    ess = w * history[2],
    control = control_prior + w * c(history[1], history[2] - history[1])),
    class = "hb_trial")
}

posterior_chance <- function(plan, responders, enrolled, reverse = FALSE) {
  stopifnot(length(responders) == 1L, length(enrolled) == 1L,
    is.finite(responders), is.finite(enrolled), responders == floor(responders),
    enrolled == floor(enrolled), enrolled >= 0, responders >= 0, responders <= enrolled)
  ab <- plan$treatment_prior + c(responders, enrolled - responders)
  if (plan$method == "BOP2-FE")
    return(pbeta(plan$benchmark + plan$margin, ab[1], ab[2], lower.tail = FALSE))
  cc <- plan$control; d <- plan$margin
  # Quantile transformation gives bounded integrands even for beta shapes < 1.
  # The two branches integrate with respect to different posterior distributions.
  fn <- if (!reverse) {
    function(u) pbeta(qbeta(u, cc[1], cc[2]) + d, ab[1], ab[2], lower.tail = FALSE)
  } else {
    function(u) pbeta(pmax(0, qbeta(u, ab[1], ab[2]) - d), cc[1], cc[2])
  }
  q <- integrate(fn, 0, 1, abs.tol = 1e-10, rel.tol = 1e-10,
                 subdivisions = 3000L, stop.on.error = FALSE)
  if (q$message != "OK" || !is.finite(q$value) || q$abs.error > 1e-8)
    stop("Posterior quadrature did not converge: ", q$message)
  min(1, max(0, q$value))
}

posterior_lookup <- function(plan) {
  answer <- lapply(plan$visits, function(n) vapply(0:n,
    function(x) posterior_chance(plan, x, n), numeric(1)))
  stopifnot(all(vapply(answer, function(z) all(diff(z) >= -1e-9), logical(1))))
  answer
}

parameter_space <- function() expand.grid(lambda = seq(.50, .99, .01),
  gamma = seq(.10, 1, .10), eta = seq(.50, 3, .10))

decision_limits <- function(plan, candidates, posterior = posterior_lookup(plan)) {
  stopifnot(all(c("lambda", "gamma", "eta") %in% names(candidates)),
    nrow(candidates) > 0, all(is.finite(as.matrix(candidates))),
    all(candidates$lambda >= 0 & candidates$lambda <= 1),
    all(candidates$gamma > 0 & candidates$gamma <= 1),
    all(candidates$eta > 0 & candidates$eta <= 3))
  kmax <- length(plan$visits)
  f <- e <- cf <- ce <- matrix(NA_real_, nrow(candidates), kmax)
  for (k in seq_len(kmax)) {
    fraction <- plan$visits[k] / max(plan$visits)
    cf[, k] <- candidates$lambda * fraction^candidates$gamma
    ce[, k] <- 1 - (1 - candidates$lambda) * fraction^candidates$eta
    # At final analysis use lambda itself: avoid cancellation in 1-(1-lambda).
    if (k == kmax) cf[, k] <- ce[, k] <- candidates$lambda
    f[, k] <- vapply(cf[, k], function(v) sum(posterior[[k]] < v) - 1L, integer(1))
    e[, k] <- vapply(ce[, k], function(v) sum(posterior[[k]] < v), integer(1))
  }
  stopifnot(all(f < e))
  list(visits = plan$visits, futility = f, efficacy = e,
       cutoff_f = cf, cutoff_e = ce)
}

one_policy <- function(limits, i = 1L) lapply(limits, function(x)
  if (is.matrix(x)) x[i, , drop = FALSE] else x)
