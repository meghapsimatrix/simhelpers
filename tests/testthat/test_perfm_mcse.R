skip_if_not_installed("dplyr")
skip_if_not_installed("tidyr")
library(dplyr)
library(tidyr)


# absolute criteria
set.seed(02122020)
dat <- data.frame(x = rnorm(10000, 2, 1), true_param = rep(2, 10000),
              p_value = runif(10000))

t_p <- 2
K <- nrow(dat)
t_bar <- mean(dat$x)
s_t <- sd(dat$x)
var_t <- var(dat$x)
k_t <- (1/(K * s_t^4)) * sum((dat$x - mean(dat$x))^4)
g_t <- (1/(K * s_t^3)) * sum((dat$x - mean(dat$x))^3)

t_bar_j <- (K * t_bar - dat$x) / (K - 1)
s_sq_t_j <- ((K - 1) * s_t^2 - (dat$x - t_bar)^2 * K / (K - 1)) / (K - 2)
rmse <- sqrt(mean((dat$x - t_p)^2))
rmse_j <- sqrt((t_bar_j - t_p)^2 + s_sq_t_j * (K - 2) / (K - 1))

rel_rmse <- rmse / t_p
rel_rmse_j <- rmse_j / t_p



# coverage
cov <- mean(t_res$lower_bound <= t_res$true_param & t_res$true_param <= t_res$upper_bound)

# variance related
alpha_res %>%
  head()

v_bar <- mean(alpha_res$Var_A)
s_sq_t <- var(alpha_res$A)
s_sq_v <- var(alpha_res$Var_A)
K_alpha <- nrow(alpha_res)

rb_var <- v_bar/s_sq_t

v_bar_j <- (1/(K_alpha-1)) * (K_alpha * v_bar - alpha_res$Var_A)
s_sq_t_j_alpha <- (1/(K_alpha - 2)) * ((K_alpha - 1) * s_sq_t - (K_alpha/(K_alpha - 1)) * (alpha_res$A - mean(alpha_res$A))^2)
s_sq_v_j_alpha <- (1/(K_alpha - 2)) * ((K_alpha - 1) * s_sq_v - (K_alpha/(K_alpha - 1)) * (alpha_res$Var_A - mean(alpha_res$Var_A))^2)

test_that("check the performance measures", {

  expect_equal(calc_absolute(dat, x, true_param, criteria = "bias") %>% pull(bias), mean(dat$x) - t_p)
  expect_equal(calc_absolute(dat, x, true_param, criteria = "variance") %>% pull(var), var(dat$x))
  expect_equal(calc_absolute(dat, x, true_param, criteria = "stddev") %>% pull(stddev), sd(dat$x))
  expect_equal(calc_absolute(dat, x, true_param, criteria = "mse") %>% pull(mse), mean((dat$x - t_p)^2))
  expect_equal(calc_absolute(dat, x, true_param, criteria = "rmse") %>% pull(rmse), sqrt(mean((dat$x - t_p)^2)))

  expect_equal(calc_relative(dat, x, true_param, criteria = "relative bias") %>% pull(rel_bias), mean(dat$x) / t_p)
  expect_equal(calc_relative(dat, x, true_param, criteria = "relative mse") %>% pull(rel_mse), mean((dat$x - t_p)^2)/ t_p^2)
  expect_equal(calc_relative(dat, x, true_param, criteria = "relative rmse") %>% pull(rel_rmse), sqrt(mean((dat$x - t_p)^2)) / t_p)

  expect_equal(calc_rejection(dat, p_values = p_value) %>% pull(rej_rate), mean(dat$p_value < .05))
  expect_equal(calc_rejection(dat, p_values = p_value, alpha = .10) %>% pull(rej_rate), mean(dat$p_value < .10))
  expect_equal(calc_rejection(dat, p_values = p_value, alpha = .01) %>% pull(rej_rate), mean(dat$p_value < .01))

  expect_equal(calc_coverage(t_res, lower_bound, upper_bound, true_param, criteria = "coverage") %>% pull(coverage), cov)
  expect_equal(calc_coverage(t_res, lower_bound, upper_bound, true_param, criteria = "width") %>% pull(width), mean(t_res$upper_bound) - mean(t_res$lower_bound))

})

test_that("check the mcse", {

  expect_equal(
    calc_absolute(dat, x, true_param, criteria = "bias") %>% pull(bias_mcse),
    sqrt(var(dat$x)/nrow(dat))
  )
  expect_equal(
    calc_absolute(dat, x, true_param, criteria = "variance") %>% pull(var_mcse),
    (var(dat$x) * sqrt((k_t - 1)/K))
  )
  expect_equal(
    calc_absolute(dat, x, true_param, criteria = "mse") %>% pull(mse_mcse),
    sqrt((s_t^4 * (k_t - 1) + 4 * s_t^3 * g_t * (t_bar - t_p) + 4 * s_t^2 * (t_bar - t_p)^2) / K)
  )
  expect_equal(
    calc_absolute(dat, x, true_param, criteria = "rmse") %>% pull(rmse_mcse),
    sqrt(((K - 1)/K) * sum((rmse_j - rmse)^2))
  )

  expect_equal(
    calc_relative(dat, x, true_param, criteria = "relative bias") %>% pull(rel_bias_mcse),
    sqrt(var(dat$x)/(nrow(dat) * t_p^2))
  )
  expect_equal(
    calc_relative(dat, x, true_param, criteria = "relative mse") %>% pull(rel_mse_mcse),
    sqrt((s_t^4 * (k_t  - 1) + 4 * s_t^3 * g_t * (t_bar - t_p) + 4 * s_t^2 * (t_bar - t_p)^2) / K) / t_p^2
  )
  expect_equal(
    calc_relative(dat, x, true_param, criteria = "relative rmse") %>% pull(rel_rmse_mcse),
    sqrt(((K - 1) / K) * sum((rel_rmse_j - rel_rmse)^2))
  )

  expect_equal(
    calc_rejection(dat, p_values = p_value) %>% pull(rej_rate_mcse),
    sqrt((mean(dat$p_value < .05) * (1 - mean(dat$p_value < .05)))/K)
  )

  expect_equal(
    calc_coverage(t_res, lower_bound, upper_bound, true_param, criteria = "coverage") %>% pull(coverage_mcse),
    sqrt((cov * (1 - cov))/nrow(t_res))
  )
  expect_equal(
    calc_coverage(t_res, lower_bound, upper_bound, true_param, criteria = "width") %>% pull(width_mcse),
    sqrt(var(t_res$upper_bound - t_res$lower_bound)/nrow(t_res))
  )

})

# add check for relative rmse

test_that("check perfm var jk", {
  expect_equal(calc_relative_var(alpha_res, A, Var_A, criteria = "relative bias") %>% pull(rel_bias_var), v_bar/s_sq_t)
  expect_equal(calc_relative_var(alpha_res, A, Var_A, criteria = "relative mse") %>% pull(rel_mse_var), ((v_bar - s_sq_t)^2 + s_sq_v)/ s_sq_t^2)
  expect_equal(calc_relative_var(alpha_res, A, Var_A, criteria = "relative rmse") %>% pull(rel_rmse_var), sqrt(((v_bar - s_sq_t)^2 + s_sq_v)/ s_sq_t^2))
})


test_that("check mcse var jk", {
  expect_equal(
    calc_relative_var(alpha_res, A, Var_A, criteria = "relative bias") %>% pull(rel_bias_var_mcse),
    sqrt(((K_alpha - 1)/K_alpha)  * sum((v_bar_j/s_sq_t_j_alpha - v_bar/s_sq_t)^2))
  )
  expect_equal(
    calc_relative_var(alpha_res, A, Var_A, criteria = "relative mse") %>% pull(rel_mse_var_mcse),
    sqrt(((K_alpha - 1)/(K_alpha)) * sum((((v_bar_j - s_sq_t_j_alpha)^2 + s_sq_v_j_alpha)/ s_sq_t_j_alpha^2 - ((v_bar - s_sq_t)^2 + s_sq_v)/ s_sq_t^2)^2))
  )
  expect_equal(
    calc_relative_var(alpha_res, A, Var_A, criteria = "relative rmse") %>% pull(rel_rmse_var_mcse),
    sqrt(((K_alpha - 1)/(K_alpha)) * sum((sqrt(((v_bar_j - s_sq_t_j_alpha)^2 + s_sq_v_j_alpha)/ s_sq_t_j_alpha^2) - sqrt(((v_bar - s_sq_t)^2 + s_sq_v)/ s_sq_t^2))^2))
  )
})

test_that("calc_relative() works when simhelpers is not attached", {

  env <- new.env(parent = baseenv())
  env$dat <- data.frame(x = c(1, 2, 6), true_param = 2)
  res <- eval(quote(simhelpers::calc_relative(dat, x, true_param, criteria = "relative bias")), env)

  expect_equal(res$rel_bias, 1.5)

})

test_that("calc_absolute() supports varying true_param values", {

  sims <- data.frame(
    ate_hat = c(1.2, 0.8, 1.5, 2.1, 0.9, 10.4, -4.8),
    finite_target = c(1.0, 0.9, 1.3, 2.0, 1.1, 10.0, -5.0)
  )
  errs <- sims$ate_hat - sims$finite_target
  K_err <- length(errs)
  e_bar <- mean(errs)
  s_e <- sd(errs)
  g_e <- sum((errs - e_bar)^3) / (K_err * s_e^3)
  k_e <- sum((errs - e_bar)^4) / (K_err * s_e^4)
  mse_e <- mean(errs^2)
  rmse_e <- sqrt(mse_e)
  sd_loo <- vapply(seq_along(errs), \(j) sd(errs[-j]), numeric(1))
  rmse_loo <- vapply(seq_along(errs), \(j) sqrt(mean(errs[-j]^2)), numeric(1))

  res <- calc_absolute(data = sims, estimates = ate_hat, true_param = finite_target)
  res_vec <- calc_absolute(estimates = sims$ate_hat, true_param = sims$finite_target)

  expect_equal(res, res_vec)
  expect_equal(res$K_absolute, K_err)
  expect_equal(res$bias, e_bar)
  expect_equal(res$bias_mcse, s_e / sqrt(K_err))
  expect_equal(res$var, s_e^2)
  expect_equal(res$var_mcse, s_e^2 * sqrt((k_e - 1) / K_err))
  expect_equal(res$stddev, s_e)
  expect_equal(res$stddev_mcse, sqrt(((K_err - 1) / K_err) * sum((sd_loo - s_e)^2)))
  expect_equal(res$mse, mse_e)
  expect_equal(res$mse_mcse, sqrt((s_e^4 * (k_e - 1) + 4 * s_e^3 * g_e * e_bar + 4 * s_e^2 * e_bar^2) / K_err))
  expect_equal(res$rmse, rmse_e)
  expect_equal(res$rmse_mcse, sqrt(((K_err - 1) / K_err) * sum((rmse_loo - rmse_e)^2)))

  # Pairwise NA removal and length validation
  sims_na <- data.frame(
    est = c(sims$ate_hat, NA, 5.0),
    tp = c(sims$finite_target, 3.0, NA)
  )
  expect_equal(calc_absolute(sims_na, est, tp), res)
  expect_error(
    calc_absolute(estimates = sims$ate_hat, true_param = c(1.0, 2.0)),
    "length 1 or the same length"
  )
  expect_error(
    calc_absolute(estimates = sims$ate_hat, true_param = numeric(0)),
    "length 1 or the same length"
  )
  expect_error(
    calc_relative(data = sims, estimates = ate_hat, true_param = finite_target),
    "single unique value"
  )

})

test_that("calc_absolute() winsorizes estimation errors when true_param varies", {

  sims <- data.frame(
    true_param = c(-100, -50, -10, 0, 0, 0, 0, 10, 50, 100),
    err = c(0.1, -0.2, 0.0, 0.1, -0.1, 0.2, -0.05, 0.15, -0.15, 5.0)
  )
  sims$est <- sims$true_param + sims$err

  qrtls <- quantile(sims$err, c(.25, .75))
  iqr <- diff(qrtls)
  err_winz <- pmax(pmin(sims$err, qrtls[2] + 1.5 * iqr), qrtls[1] - 1.5 * iqr)

  res <- calc_absolute(sims, est, true_param, winz = 1.5)
  expect_equal(res$winsor_pct, mean(sims$err != err_winz))
  expect_equal(res$winsor_pct_mcse, sqrt(res$winsor_pct * (1 - res$winsor_pct) / nrow(sims)))
  expect_equal(res$bias, mean(err_winz))
  expect_equal(res$rmse, sqrt(mean(err_winz^2)))

})
