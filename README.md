# IndiaVIX

An implementation of the [NSE India VIX methodology](https://www1.nseindia.com/content/indices/white_paper_IndiaVIX.pdf) from scratch in R.

India VIX is a volatility index based on NIFTY 50 Index Option prices. It measures the market's expectation of volatility over the next 30 calendar days. This repo implements the full NSE calculation methodology, including mid-quote estimation, cubic spline interpolation for illiquid strikes, and two-expiry interpolation, without relying on any external volatility library.

## Verification

Implementation verified against NSE published values:

| Date | This Implementation | NSE Published |
|------|-------------------|---------------|
| June 15, 2022 | 22.01 | 22.1475	 |

> Difference likely attributable to options data snapshot timing, NSE computes VIX continuously using real-time bid/ask; this implementation uses end-of-day downloaded CSV which captures a single snapshot.
> 
## Methodology

The India VIX formula follows the CBOE VIX methodology adapted for Indian markets:

$$\sigma^2 = \frac{2}{T} \sum \frac{\Delta K_i}{K_i^2} e^{RT} Q(K_i) - \frac{1}{T}\left[\frac{F}{K_0} - 1\right]^2$$

Key implementation decisions:

**Mid-quote estimation** : For each strike, the mid-quote is calculated as the average of bid and ask prices. Where bid-ask spread exceeds 30%, the mid-quote is replaced with a cubic spline interpolation from neighbouring strikes. This follows NSE's approach to handle illiquid far OTM options where wide spreads distort the variance calculation.

**Cubic spline interpolation** : Natural cubic spline is used (not linear) to preserve the smooth convex shape of the volatility smile across strikes. Linear interpolation would introduce kinks that bias the sigma estimate.

**Boundary deltaK handling** : For the highest and lowest strikes, deltaK is calculated as the distance to the single adjacent strike rather than the standard half-distance formula. This prevents underweighting of boundary strikes.

**Two-expiry interpolation** : VIX uses near-month and next-month options to interpolate a constant 30-day implied volatility. This removes expiry-specific effects and produces a consistent time series.

**Risk-free rate** : MIBOR is used as the risk-free rate, consistent with NSE methodology. Near-month uses 1-month MIBOR, next-month uses 3-month MIBOR.

## Usage

### Data

Download NIFTY options chain data from [NSE Options Chain](https://www.nseindia.com/option-chain). Select the expiry date and download as CSV. See [`data/README.md`](data/README.md) for required columns and format.

### Running the calculation

```r
# Source all functions
source("R/utils.R")
source("R/mid_quote.R")
source("R/sigma.R")
source("R/vix.R")

# Load near month and next month options data
near_month <- read.csv("data/option-chain-near-month.csv", skip = 1)
next_month <- read.csv("data/option-chain-next-month.csv", skip = 1)

# Set parameters
atm_price_1  <- 15700       # ATM strike for near month
atm_price_2  <- 15700       # ATM strike for next month
F1           <- 15701.0     # NIFTY50 futures price (near month)
F2           <- 15722.0     # NIFTY50 futures price (next month)
r1           <- 0.0451      # 1-month MIBOR
r2           <- 0.0465      # 3-month MIBOR

# Set expiry dates
date_today        <- as.POSIXlt("2022-06-14T15:30:00", format = "%Y-%m-%dT%H:%M:%S")
date_near_expiry  <- as.POSIXlt("2022-06-30T15:30:00", format = "%Y-%m-%dT%H:%M:%S")
date_next_expiry  <- as.POSIXlt("2022-07-28T15:30:00", format = "%Y-%m-%dT%H:%M:%S")

NT1 <- as.double(difftime(date_near_expiry, date_today, units = "min"))
NT2 <- as.double(difftime(date_next_expiry, date_today, units = "min"))

t1 <- NT1 / 525600
t2 <- NT2 / 525600

# Calculate near and next month sigma
near_sigma <- near_month |>
  clean_data() |>
  convert_numeric() |>
  mid_quote(atm_price_1) |>
  calc_sigma_sq(r1, F1, t1, atm_price_1)

next_sigma <- next_month |>
  clean_data() |>
  convert_numeric() |>
  mid_quote(atm_price_2) |>
  calc_sigma_sq(r2, F2, t2, atm_price_2)

# Calculate India VIX
india_vix <- calc_india_vix(near_sigma, next_sigma, NT1, NT2)
sprintf("India VIX: %.2f", india_vix)
```

## Repo Structure

```
IndiaVIX/
├── R/
│   ├── utils.R        # clean_data(), convert_numeric()
│   ├── mid_quote.R    # mid_quote()
│   ├── sigma.R        # calc_sigma_sq()
│   └── vix.R          # calc_india_vix()
├── vignettes/
│   └── IndiaVIX.Rmd   # Full worked example with June 15 2022 data
└── data/
    └── README.md      # Data format and download instructions
```

## References

- [NSE India VIX White Paper](https://www1.nseindia.com/content/indices/white_paper_IndiaVIX.pdf)
- [CBOE VIX Methodology](https://cdn.cboe.com/api/global/us_indices/governance/Volatility_Index_Methodology_Cboe_Volatility_Index.pdf)
- [NSE Options Chain](https://www.nseindia.com/option-chain)
