# utils.R
# Data cleaning and type conversion utilities


#' Select and rename required columns from NSE options chain CSV
#'
#' @param data Raw data frame from NSE options chain CSV
#' @return Data frame with columns: callBid, putBid, strike, callAsk, putAsk
clean_data <- function(data) {
  req_col <- c("BID.PRICE", "STRIKE.PRICE", "ASK.PRICE")

  data <- dplyr::select(data, dplyr::matches(req_col))
  colnames(data) <- c("call_bid", "put_bid", "strike", "call_ask", "put_ask")

  return(data)
}


#' Convert character columns with commas to numeric
#'
#' NSE CSV exports prices as character strings with comma separators.
#' This function parses them to numeric.
#'
#' @param data Data frame with character price columns
#' @return Data frame with numeric price columns
convert_numeric <- function(data) {
  data <- lapply(data, readr::parse_number)
  data <- lapply(data, as.numeric)

  return(as.data.frame(data))
}
