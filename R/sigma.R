# sigma.R
# Expected volatility (sigma squared) calculation per NSE methodology


#' Calculate sigma squared (expected variance) for a single expiry
#'
#' Implements the NSE VIX variance formula:
#' sigma^2 = (2/T) * sum(deltaK/K^2 * exp(RT) * Q(K)) - (1/T) * (F/K0 - 1)^2
#'
#' deltaK for boundary strikes is calculated as the distance to the single
#' adjacent strike, not the standard half-distance formula.
#'
#' @param data Data frame output from mid_quote() with mid_point column
#' @param r Risk-free rate (MIBOR) to expiration
#' @param F NIFTY50 futures price for this expiry
#' @param t Time to expiry in years (minutes to expiry / 525600)
#' @param atm_price ATM strike price (K0 in NSE formula)
#' @return Scalar sigma squared value
calc_sigma_sq <- function(data, r, F, t, atm_price) {

  # deltaK: half distance between adjacent strikes
  data$delta_k <- (dplyr::lead(data$strike) - dplyr::lag(data$strike)) / 2

  # Boundary strikes: use distance to single adjacent strike
  idx_max <- which(data$strike == max(data$strike))
  idx_min <- which(data$strike == min(data$strike))

  data$delta_k[idx_min] <- abs(data$strike[idx_min] - data$strike[idx_min + 1])
  data$delta_k[idx_max] <- abs(data$strike[idx_max] - data$strike[idx_max - 1])

  # Weighted contribution of each strike
  data$delta_k_by_k <- (data$delta_k / data$strike^2) * exp(r * t)

  # Sigma squared components
  summed   <- sum(data$delta_k_by_k * data$mid_point)
  constant <- (1 / t) * ((F / atm_price - 1)^2)

  sigma_sq <- (2 / t) * summed - constant

  return(sigma_sq)
}
