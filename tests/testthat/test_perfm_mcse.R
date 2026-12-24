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
