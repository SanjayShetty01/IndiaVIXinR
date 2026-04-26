# mid_quote.R
# Mid-quote estimation with cubic spline interpolation for illiquid strikes


#' Calculate mid-quotes for all strikes with spline fallback for illiquid options
#'
#' For each strike, mid-quote = (bid + ask) / 2.
#' Where bid-ask spread exceeds 30% or is missing, mid-quote is replaced
#' with a natural cubic spline interpolation from neighbouring strikes.
#' This follows NSE methodology to handle illiquid far OTM options.
#'
#' @param data Data frame with columns: call_bid, call_ask, put_bid, put_ask, strike
#' @param atm_price ATM strike price (first strike below futures price F)
#' @return Data frame with additional columns: call_mid, put_mid, mid_point
mid_quote <- function(data, atm_price) {

  # Mid-points
  data$call_mid <- (data$call_ask + data$call_bid) / 2
  data$put_mid  <- (data$put_ask  + data$put_bid)  / 2

  # Bid-ask spreads as percentage of mid-price
  # Spread = (Ask - Bid) / ((Ask + Bid) / 2) * 100
  data$call_spread <- (data$call_ask - data$call_bid) / ((data$call_ask + data$call_bid) / 2) * 100
  data$put_spread  <- (data$put_ask  - data$put_bid)  / ((data$put_ask  + data$put_bid)  / 2) * 100

  # Cubic spline interpolation across all strikes
  # Natural spline preserves smooth convex shape of volatility smile
  data$call_spline <- spline(data$strike, data$call_mid, method = "natural", n = nrow(data))[["y"]]
  data$put_spline  <- spline(data$strike, data$put_mid,  method = "natural", n = nrow(data))[["y"]]

  # Replace mid-quote with spline where spread > 30% or missing
  # Only OTM options are used: calls above ATM, puts below ATM
  data$call_mid <- dplyr::if_else(
    data$strike >= atm_price,
    dplyr::if_else(
      is.na(data$call_spread) | data$call_spread > 30,
      data$call_spline,
      data$call_mid
    ),
    0
  )

  data$put_mid <- dplyr::if_else(
    data$strike <= atm_price,
    dplyr::if_else(
      is.na(data$put_spread) | data$put_spread > 30,
      data$put_spline,
      data$put_mid
    ),
    0
  )

  # Final mid-point: OTM call above ATM, OTM put below ATM
  data$mid_point <- dplyr::if_else(data$call_mid == 0, data$put_mid, data$call_mid)

  # ATM strike: average of call and put mid-quotes
  atm_idx <- which(data$strike == atm_price)
  data$mid_point[atm_idx] <- (data$put_mid[atm_idx] + data$call_mid[atm_idx]) / 2

  return(data)
}
