# companyresearch

Research one public company in depth. Give it a ticker and it builds a long
history of the company's fundamentals from SEC filings, turns that history into
financial health and valuation measures, and presents the result as a one-page
HTML tearsheet.

```r
r <- company_research("T")
render_tearsheet(r)         # writes T.html
```

The package is built on three others:

```
XBRL             parse XBRL instance documents and linkbases
secfilings       fetch company facts, submissions and filings from EDGAR
xbrlstatements   rebuild the latest filed statements (optional)
companyresearch  history, ratios, valuation and the tearsheet <- this package
```

## Installation

```r
# install.packages("remotes")
remotes::install_github("jbennett7/XBRL")
remotes::install_github("jbennett7/secfilings")
remotes::install_github("jbennett7/xbrlstatements")   # optional: latest statements
remotes::install_github("jbennett7/companyresearch")
```

The tearsheet also needs [Quarto](https://quarto.org) and the R packages
`quarto`, `ggplot2`, `scales` and `knitr`.

## Setup

The SEC requires every request to identify the caller with a name and email
address. Set it once, for example in `~/.Renviron`:

```
SEC_USERAGENT="Your Name your.email@example.com"
```

Every function that contacts the SEC reads `SEC_USERAGENT` by default.

## Usage

### One call for everything

```r
library(companyresearch)

r <- company_research("T")
render_tearsheet(r, output_dir = "reports")
```

`company_research()` looks up the CIK, downloads the company's SEC companyfacts
and Yahoo prices, and returns a list:

| Element | Contents |
|---|---|
| `history` | Quarterly, annual and balance-sheet values for each metric |
| `coverage` | How far back each metric goes, and any gaps |
| `notes` | Data-quality notes: missing or stale metrics, gaps, tag switches, ignored values |
| `prices` | Daily closing prices, with a split factor for each date |
| `ratios` | Financial health ratios by period |
| `health` | Each ratio now, a year ago, and its median over the window |
| `fundamentals` | Trailing-twelve-month revenue, operating income, net income, free cash flow |
| `valuation` | Monthly valuation multiples |
| `summary` | Current multiples against their own history |
| `statements` | The latest filed income statement, balance sheet and cash flow (needs xbrlstatements) |

Downloads are cached in `./.cache`; pass `cache` to change it and
`refresh = TRUE` to download again. `years` (default 10) sets the lookback
window for medians, percentiles and chart limits.

### Step by step

Each stage is also available on its own:

```r
h <- company_history("732717")             # CIK, padded or not
history_coverage(h)                        # coverage per metric
coverage_notes(history_coverage(h))        # what's missing or stale

company_ratios(h)                          # health ratios
p  <- get_prices("T")
v  <- company_valuation(h, p)              # monthly multiples
valuation_summary(v)                       # current vs. history
```

### The tearsheet

`render_tearsheet()` writes one HTML page with:

- **Valuation:** P/E, P/S, EV/EBITDA, free cash flow yield and dividend yield,
  each against its own median and range, with monthly charts. Inputs more than
  a year past their period end aren't used, so a multiple stops when a company
  stops reporting what it needs.
- **Fundamentals:** trailing-twelve-month revenue, operating income, net
  income and free cash flow.
- **Financial health:** margins, return on equity and on invested capital,
  leverage, interest coverage, payout and dividend coverage, now against a
  year ago and the median.
- **Latest financial statements:** as filed, in the company's own layout.
- **Data notes and method caveats:** what the data is missing, and how each
  number is calculated.

Extreme values (more than 3 interquartile ranges beyond the middle half) are
drawn at the edge of a chart and marked with ×, so a few unusual months don't
set the scale. The tables always show the actual values.

## Metrics

History comes from the SEC
[companyfacts API](https://www.sec.gov/search-filings/edgar-application-programming-interfaces),
which holds every value a company has tagged in its 10-K and 10-Q filings.
`metric_map()` lists the metrics and the us-gaap tags each can come from, in
priority order:

revenue, operating income, net income, income tax, interest expense,
depreciation and amortization, diluted EPS, diluted shares, operating cash
flow, capital expenditure, dividends paid, cash, short-term investments,
current and noncurrent debt, short-term borrowings, equity, total assets, and
shares outstanding (from the filing cover page).

When a company switches tags, the history continues on the next tag in the
list. Quarters a company didn't report directly are derived from year-to-date
values (Q4 = full year − 9 months). 52/53-week fiscal years are handled,
including retailers whose quarters run 12, 12, 12, and 16 weeks. For a company
the default map misses, pass a modified copy:

```r
m <- metric_map() |>
    dplyr::add_row(metric = "revenue", taxonomy = "us-gaap",
                   tag = "RevenuesNetOfInterestExpense", priority = 4L,
                   period_type = "duration", unit = "USD", additive = TRUE)
r <- company_research("XYZ", map = m)
```

## How the data is treated

The package reports what companies filed. It doesn't correct filer errors; it
flags them:

- **Impossible values are ignored and noted.** A share count of zero or less
  is left out of market value calculations, and the data notes name it.
- **Sign conflicts are marked.** In the latest cash flow statement, a line
  whose label and calculation weight disagree is marked † with a note that its
  sign may be wrong.
- **Coverage is reported.** Metrics that are missing, stopped being reported,
  or have gaps appear in the data notes.

A few choices to be aware of:

- **ROIC** uses the US federal statutory tax rate (35% before 2018, 21% from
  2018), not the company's effective rate, which breaks down when pretax income
  is near zero or distorted by one-off items. ROIC therefore steps up in 2018,
  and is understated for companies with a structurally low tax rate.
- **Net Debt** is total debt minus cash and short-term investments; ROIC's
  invested capital subtracts the same amount. Total debt includes short-term
  borrowings (commercial paper) when the company's current debt is only the
  current portion of long-term debt. Long-term investments aren't counted as
  cash, so a company holding large non-current securities looks less cash-rich
  than some sources show.
- **Equity** falls back to the total including noncontrolling interest when
  that's all a company tags.
- **Valuation** uses the latest reported shares outstanding and net debt as of
  each month-end, so it lags the filings by up to a quarter.
- **Special dividends** are counted with regular dividends; filings don't
  separate them. Dividend yield, payout ratio and dividend coverage spike for a
  year after one, and the 10-year medians include those spikes.

## Limitations

- Only standard us-gaap tags are covered. Company-specific extension tags (for
  example AT&T's `t:` goodwill impairment, for example, or Microsoft's
  depreciation and amortization, which leaves its EBITDA and EV/EBITDA missing.
- Designed for ordinary US operating companies. Banks, insurers and REITs use
  different revenue and debt concepts, and foreign filers (20-F, IFRS) aren't
  covered.
- Companies with several share classes may not report a total share count, so
  valuation can be missing; check `history_coverage()`.
- Prices come from Yahoo, which sometimes writes share-class tickers
  differently from the SEC (`BRK-B` versus `BRK.B`).
- One company at a time; peer comparison and screening are out of scope for
  now (see `SCOPE.md`).

## License

MIT

