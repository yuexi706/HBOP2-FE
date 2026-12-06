source("R/model.R"); source("R/operating.R"); source("config/study.R")
assertions <- 0L
check <- function(condition) { stopifnot(condition); assertions <<- assertions + 1L }
fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
close <- function(a, b, tolerance = 1e-8) max(abs(as.numeric(a) - as.numeric(b))) < tolerance

# Invalid inputs and explicit probability-domain constraints.
for (args in list(list(history = c(201, 200)), list(history = c(1.5, 10)),
  list(visits = c(10, 10)), list(treatment_prior = c(Inf, 1)),
  list(gain = 0), list(margin = -.1), list(quality = 1.1),
  list(benchmark = .9, gain = .2))) check(fails(do.call(trial_plan, args)))
p <- trial_plan()
check(p$weight == .15 && p$ess == 30 && close(p$control, c(9.5, 21.5)))
check(trial_plan(cap = 999)$weight == 1)
check(close(trial_plan(cap = 20, quality = .75)$control,
            trial_plan(cap = 30, quality = .5)$control, 1e-14))

# Analytical identities, separate from quadrature implementations.
uniform <- trial_plan(cap = 0, control_prior = c(1, 1))
for (x in 0:8) check(close(posterior_chance(uniform, x, 8), (x + .5) / 9))
flat_t <- trial_plan(treatment_prior = c(1, 1))
check(close(posterior_chance(flat_t, 0, 0), 1 - flat_t$control[1] / sum(flat_t$control)))
for (x in c(0, 3, 20)) check(close(posterior_chance(p, x, 20),
  posterior_chance(p, x, 20, reverse = TRUE)))
zero <- trial_plan(cap = 0); fixed <- trial_plan(method = "BOP2-FE")
check(abs(posterior_chance(zero, 6, 20) - posterior_chance(fixed, 6, 20)) > .01)

# Exact tie convention: equality continues at futility and succeeds at efficacy.
post <- posterior_lookup(p); theta <- data.frame(lambda = post[[3]][24], gamma = .8, eta = 3)
b <- decision_limits(p, theta, post)
check(b$efficacy[1, 3] == 23 && b$futility[1, 3] == 22)
check(all(vapply(post, function(z) all(diff(z) >= -1e-9), logical(1))))

# Default full grid calibration and fixed independent manuscript expectations.
fit <- calibrate_plan(p)
check(nrow(fit$candidates) == 13000L)
check(close(unlist(fit$theta), c(.77, .8, 3), 1e-14))
check(round(fit$selected$type1, 4) == .0994 && round(fit$selected$power, 4) == .8661)
check(fit$selected$type1 <= fit$ceiling)
check(fit$selected$power >= max(fit$candidates$power[fit$candidates$feasible]) - 1e-12)
check(fails(calibrate_plan(p, parameter_space()[1, , drop = FALSE], ceiling = 0)))
for (probability in c(0, .3, .45, 1)) {
  exact <- evaluate_policies(probability, fit$limits)
  paths <- enumerate_paths(probability, fit$limits)
  check(close(unlist(exact), paths))
  check(close(exact$go, exact$early_efficacy + exact$final_go))
  check(close(exact$early_futility + exact$early_efficacy + exact$final_go + exact$final_no_go, 1))
}

# Four looks and nonzero margin exercise a different schedule, not a copied fixture.
many <- trial_plan(visits = c(3, 6, 9, 12), margin = .05)
small_grid <- expand.grid(lambda = c(.8, .99), gamma = c(.5, 1), eta = c(1, 2))
many_fit <- calibrate_plan(many, small_grid)
for (i in seq_len(nrow(small_grid))) {
  lim <- decision_limits(many, small_grid[i, , drop = FALSE])
  check(close(unlist(evaluate_policies(.35, lim)), enumerate_paths(.35, lim)))
}
check(close(many_fit$selected$type1, evaluate_policies(.35, many_fit$limits)$go))
check(close(many_fit$selected$power, evaluate_policies(.5, many_fit$limits)$go))
sc <- scenario_grid(many, "primary")
check(close(sc$treatment_rate[1:2], c(.35, .5)))

case <- calibrate_plan(do.call(trial_plan, study$case))
check(close(case$limits$futility, c(3, 11, 21), 1e-14))
check(close(case$limits$efficacy, c(10, 17, 22), 1e-14))
check(round(case$selected$type1, 4) == .0884 && round(case$selected$power, 4) == .9632)
registry <- build_experiment()
check(length(registry) == 23L && registry$case_hb_n30$plan$history[1] == 174)
check(identical(registry$case_hb_n45$plan$visits, c(15L, 30L, 45L)))
first <- simulate_patients(fit, .45, 2000L, 17L)
second <- simulate_patients(fit, .45, 2000L, 17L)
check(identical(first, second))
check(trial_stream_seed("a", "S1") != trial_stream_seed("a", "S2"))
cat(sprintf("PASS: %d independent statistical assertions.\n", assertions))
