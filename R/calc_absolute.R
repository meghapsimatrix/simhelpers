#' @title Calculate absolute performance criteria and MCSE
#'
#' @description Calculates absolute bias, variance, mean squared error (mse) and
#'   root mean squared error (rmse). The function also calculates the associated
#'   Monte Carlo standard errors.
#'
#' @param data data frame or tibble containing the simulation results.
#' @param estimates vector or name of column from \code{data} containing point
#'   estimates.
#' @param true_param vector or name of column from \code{data} containing
#'   corresponding true parameters.
#' @param criteria character or character vector indicating the performance
#'   criteria to be calculated, with possible options \code{"bias"},
#'   \code{"variance"}, \code{"stddev"}, \code{"mse"}, and \code{"rmse"}.
#' @param winz numeric value for winsorization constant. If set to a finite
#'   value, estimates will be winsorized at the constant multiple of the
#'   inter-quartile range below the 25th percentile or above the 75th percentile
#'   of the distribution. For instance, setting \code{winz = 3} will
#'   truncate estimates that fall below P25 - 3 * IQR or above P75 + 3 * IQR.
#'
#' @return A tibble containing the number of simulation iterations, performance
#'   criteria estimate(s) and the associated MCSE.
#'
#'
#' @export
#'
#' @examples
#' calc_absolute(data = t_res, estimates = est, true_param = true_param)
#'
#' @importFrom stats sd


calc_absolute <- function(
  data,
  estimates, true_param,
  criteria = c("bias", "variance", "stddev","mse", "rmse"),
  winz = Inf
) {

  criteria <- match.arg(criteria, choices = c("bias", "variance", "stddev","mse", "rmse"), several.ok = TRUE)

  if (!missing(data)) {
    cl <- match.call()
    true_param <- eval(cl$true_param, envir = data, enclos = parent.frame())
    estimates <- eval(cl$estimates, envir = data, enclos = parent.frame())
  }

  if (length(true_param) != 1L && length(true_param) != length(estimates)) {
    stop("`true_param` must have length 1 or the same length as `estimates`.")
  }

  errors <- estimates - true_param
  errors <- errors[!is.na(errors)]

  if (winz < Inf) errors <- winsorize(errors, winz)

  # calculate sample stats
  K <- length(errors) # number of iterations
  bias <- mean(errors) # mean of errors (bias)
  s_e <- sd(errors) # standard deviation of errors
  g_e <- sum((errors - bias)^3) / (K * s_e^3) # skewness of errors
  k_e <- sum((errors - bias)^4) / (K * s_e^4) # kurtosis of errors

  mse <- mean(errors^2) # calculate mse

  # jacknife
  bias_j <- (K * bias - errors) / (K - 1) # jacknife mean error
  bias_j_sq <- bias_j^2 # jacknife squared bias
  s_sq_e_j <- ((K - 1) * s_e^2 - (errors - bias)^2 * K / (K - 1)) / (K - 2) # jacknife var

  rmse_j <- sqrt(bias_j_sq + s_sq_e_j * (K - 2) / (K - 1)) # jacknife rmse

  # initialize tibble
  dat <- tibble::tibble(K_absolute = K)

  if (winz < Inf) {
    dat$winsor_pct <- attr(errors, "winsor_pct")
    dat$winsor_pct_mcse <- sqrt(dat$winsor_pct * (1 - dat$winsor_pct) / K)
  }

  if ("bias" %in% criteria) {
    dat$bias <- bias
    dat$bias_mcse <- s_e / sqrt(K)
  }

  if ("variance" %in% criteria) {
    dat$var <- s_e^2
    dat$var_mcse <- s_e^2 * sqrt((k_e - 1) / K)
  }

  if ("stddev" %in% criteria) {
    dat$stddev <- s_e
    dat$stddev_mcse <- sqrt(((K - 1)/K) * sum((sqrt(s_sq_e_j) - s_e)^2))
  }

  if ("mse" %in% criteria) {
    dat$mse <- mse
    dat$mse_mcse <- sqrt((1/K) * (s_e^4 * (k_e - 1) + 4 * s_e^3 * g_e * bias + 4 * s_e^2 * bias^2))
  }

  if ("rmse" %in% criteria) {
    rmse <- sqrt(mse)
    dat$rmse <- rmse
    dat$rmse_mcse <- sqrt(((K - 1)/K) * sum((rmse_j - rmse)^2))
  }

  return(dat)

}
