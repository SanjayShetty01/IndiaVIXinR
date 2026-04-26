# vix.R
# Final India VIX calculation from near and next month sigma values


#' Calculate India VIX from near and next month expected variances
#'
#' Interpolates a constant 30-day implied volatility from two expiries
#' per NSE methodology. Removes expiry-specific effects to produce a
#' consistent time series.
#'
#' Formula:
#' VIX = 100 * sqrt( [T1*sigma1^2 * (NT2-N30)/(NT2-NT1) +
#'                    T2*sigma2^2 * (N30-NT1)/(NT2-NT1)] * N365/N30 )
#'
#' @param near_sigma Sigma squared from near month options (calc_sigma_sq output)
#' @param next_sigma Sigma squared from next month options (calc_sigma_sq output)
#' @param NT1 Minutes to near month expiry
#' @param NT2 Minutes to next month expiry
#' @return India VIX value (e.g. 22.01)
calc_india_vix <- function(near_sigma, next_sigma, NT1, NT2) {

  N30   <- 43200   # minutes in 30 days
  N365  <- 525600  # minutes in 365 days

  t1 <- NT1 / N365
  t2 <- NT2 / N365

  # Interpolation weights
  w1 <- (NT2 - N30) / (NT2 - NT1)
  w2 <- (N30 - NT1) / (NT2 - NT1)

  term <- t1 * near_sigma * w1 + t2 * next_sigma * w2

  india_vix <- sqrt(term * (N365 / N30)) * 100

  return(india_vix)
}
