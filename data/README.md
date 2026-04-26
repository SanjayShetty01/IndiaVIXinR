# Data

Options chain data is downloaded from the [NSE Options Chain](https://www.nseindia.com/option-chain) page.

## How to download

1. Go to [NSE Options Chain](https://www.nseindia.com/option-chain)
2. Select **NIFTY** as the underlying
3. Select the expiry date — download both near month and next month
4. Click **Download** (CSV)
5. Place files in this `data/` folder

## Required columns

The calculation requires these columns from the NSE CSV:

| Column | Description |
|--------|-------------|
| `STRIKE PRICE` | Strike price of the option |
| `BID PRICE` (Call) | Call option bid price |
| `ASK PRICE` (Call) | Call option ask price |
| `BID PRICE` (Put) | Put option bid price |
| `ASK PRICE` (Put) | Put option ask price |

## Notes

- NSE CSV has a header row that needs to be skipped: `read.csv("file.csv", skip = 1)`
- Prices are exported as character strings with comma separators — `convert_numeric()` handles this
- Download data as close to 15:30 IST as possible for most accurate VIX calculation
- The NSE publishes end-of-day India VIX values [here](https://www.nseindia.com/products-services/indices-vix) for verification

## Sample files

Sample data files used in the vignette (June 15, 2022):

- `option-chain-ED-NIFTY-30-Jun-2022.csv` — near month expiry
- `option-chain-ED-NIFTY-28-Jul-2022.csv` — next month expiry

These are not included in the repo due to NSE data licensing. Download your own from NSE directly.
