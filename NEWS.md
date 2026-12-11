# companyresearch 1.0.0

First release.

* `company_research()` builds everything for one company from its ticker:
  fundamentals history from SEC companyfacts, prices from Yahoo, health ratios,
  monthly valuation multiples and their summaries.
* `render_tearsheet()` writes a one-page HTML tearsheet: valuation,
  fundamentals, financial health, the latest filed statements, data notes and
  method caveats.
* Each stage is exported on its own: `company_history()`, `history_coverage()`,
  `coverage_notes()`, `company_ratios()`, `get_prices()`,
  `company_valuation()`, `valuation_summary()`, `ratio_summary()`, and
  `metric_map()`.
* Filer errors are flagged, not corrected: impossible share counts are ignored
  and noted, and cash flow lines whose sign may be wrong are marked.

# companyresearch 1.0.1

* Total debt now includes short-term borrowings (commercial paper) for
  companies whose current debt is only the current portion of long-term debt
  (e.g. Microsoft).

# companyresearch 1.1.0

* Net debt and ROIC's invested capital now subtract cash and short-term
  investments, not cash alone. The reported total
  (`CashCashEquivalentsAndShortTermInvestments`) is used when tagged; otherwise
  short-term investments are added to cash. Cash-rich companies such as
  Microsoft now show net cash.

# companyresearch 1.1.1

* Quarters of 16 or 17 weeks are now recognized, so 52/53-week retailers (e.g.
  Costco, Kroger) no longer lose their long quarter and the year-to-date
  periods that include it. Previously Costco was missing every fourth quarter.
* Fundamentals chart axis labels are no longer rounded to whole billions ($2.5B
  showed as $3B).
* The tearsheet's method caveats now explain that special dividends are
  included in dividends paid and inflate the dividend measures.

# companyresearch 1.1.2

* Valuation no longer uses a share count, net debt or TTM flow more than a year
  past its period end. Previously a metric the company stopped reporting
  quarterly was carried forward indefinitely (JPM's P/S used 2014 revenue
  through 2026).
* The financial health table leaves out ratios with no value in the 10-year
  window.
