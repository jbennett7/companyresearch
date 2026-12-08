# Raw output of secfilings::get_companyfacts(), one row per reported fact.
# Input for resolve_metrics() tests and for mocking get_companyfacts().
make_facts <- function() {
    tibble::tribble(
        ~taxonomy, ~tag, ~unit, ~start, ~end, ~val, ~accn, ~form, ~filed,
        # same fact under two tags: priority-1 tag must win (listed second on purpose)
        "us-gaap", "InterestExpense", "USD", "2025-01-01", "2025-03-31", 100, "A", "10-Q", "2025-05-01",
        "us-gaap", "InterestExpenseNonoperating", "USD", "2025-01-01", "2025-03-31", 100, "A", "10-Q", "2025-05-01",
        # only the fallback tag reported: priority falls back per period
        "us-gaap", "InterestExpense", "USD", "2024-01-01", "2024-03-31", 90, "B", "10-Q", "2024-05-01",
        # restated in a later 10-K: latest filed wins, first_filed keeps 2025-02-15
        "us-gaap", "Revenues", "USD", "2024-01-01", "2024-12-31", 1000, "C", "10-K", "2025-02-15",
        "us-gaap", "Revenues", "USD", "2024-01-01", "2024-12-31", 1010, "D", "10-K", "2026-02-15",
        "us-gaap", "Revenues", "USD", "2025-01-01", "2025-12-31", 1200, "D", "10-K", "2026-02-15",
        "us-gaap", "RevenueFromContractWithCustomerExcludingAssessedTax", "USD", "2025-01-01", "2025-12-31", 1150, "E", "10-K/A", "2026-04-01",
        "us-gaap", "Assets", "USD", NA_character_, "2024-12-31", 5000, "C", "10-K", "2025-02-15",
        "us-gaap", "Assets", "USD", NA_character_, "2024-12-31", 5000, "D", "10-K", "2026-02-15",
        # unmapped taxonomy, unit and tag: all ignored
        "ifrs-full", "Assets", "USD", NA_character_, "2023-12-31", 4000, "F", "20-F", "2024-03-01",
        "us-gaap", "Revenues", "EUR", "2023-01-01", "2023-12-31", 800, "G", "10-K", "2024-02-15",
        "us-gaap", "GrossProfit", "USD", "2025-01-01", "2025-12-31", 400, "D", "10-K", "2026-02-15"
    ) |>
    dplyr::mutate(
        start = as.Date(start), end = as.Date(end), filed = as.Date(filed),
        fy = NA_integer_, fp = NA_character_, frame = NA_character_
    ) |>
    dplyr::select(taxonomy, tag, unit, start, end, val, accn, fy, fp, form, filed, frame)
}

make_stale_facts <- function() {
    tibble::tribble(
        ~taxonomy, ~tag, ~unit, ~start, ~end, ~val, ~accn, ~form, ~filed,
        "us-gaap", "Revenues", "USD", "2017-01-01", "2017-03-31", 39365, "H", "10-Q", "2017-05-04",
        "us-gaap", "Revenues", "USD", "2017-01-01", "2017-03-31", 38038, "J", "10-K", "2020-02-20",
        "us-gaap", "Revenues", "USD", "2018-01-01", "2018-03-31", 100, "K", "10-Q", "2018-05-03",
        "us-gaap", "Revenues", "USD", "2018-01-01", "2018-03-31", 110, "L", "8-K", "2020-06-08",
        "us-gaap", "Revenues", "USD", "2018-04-01", "2018-06-30", 200, "M", "10-Q", "2018-08-02",
        "us-gaap", "Revenues", "USD", "2018-04-01", "2018-06-30", 210, "N", "8-K", "2020-09-08",
        "us-gaap", "Revenues", "USD", "2015-01-01", "2015-12-31", 1000, "P", "10-K", "2016-02-15",
        "us-gaap", "Revenues", "USD", "2015-01-01", "2015-12-31", 1010, "J", "10-K", "2020-02-20",
        "us-gaap", "Assets", "USD", NA_character_, "2015-12-31", 5000, "J", "10-K", "2020-02-20"
    ) |>
    dplyr::mutate(
        start = as.Date(start), end = as.Date(end), filed = as.Date(filed),
        fy = NA_integer_, fp = NA_character_, frame = NA_character_
    ) |>
    dplyr::select(taxonomy, tag, unit, start, end, val, accn, fy, fp, form, filed, frame)
}

make_resolved <- function() {
    tibble::tribble(
        ~metric, ~tag, ~start, ~end, ~val, ~accn, ~form, ~filed,
        "revenue", "Revenues", "2025-01-01", "2025-03-31", 100, "A", "10-Q", "2025-05-01",
        "revenue", "Revenues", "2025-01-01", "2025-06-30", 212, "B", "10-Q", "2025-08-01",
        "revenue", "Revenues", "2025-04-01", "2025-06-30", 110, "B", "10-Q", "2025-08-01",
        "revenue", "Revenues", "2025-01-01", "2025-09-30", 330, "C", "10-Q", "2025-11-01",
        "revenue", "Revenues", "2025-01-01", "2025-12-31", 460, "D", "10-K", "2026-02-15",
        "revenue", "Revenues", "2023-09-01", "2023-12-31", 40,  "E", "10-K", "2024-02-15",
        "interest_expense", "InterestExpense", "2024-01-01", "2024-03-31", 50, "F", "10-Q", "2024-05-01",
        "interest_expense", "InterestExpense", "2024-01-01", "2024-09-30", 160, "G", "10-Q", "2024-11-01",
        "interest_expense", "InterestExpense", "2024-01-01", "2024-12-31", 220, "H", "10-K", "2025-02-15",
        "eps_diluted", "EarningsPerShareDiluted", "2025-01-01", "2025-03-31", 0.5, "A", "10-Q", "2025-05-01",
        "eps_diluted", "EarningsPerShareDiluted", "2025-01-01", "2025-06-30", 1.1, "B", "10-Q", "2025-08-01",
        "eps_diluted", "EarningsPerShareDiluted", "2025-01-01", "2025-12-31", 2.3, "D", "10-K", "2026-02-15",
        "total_assets", "Assets", NA_character_, "2025-12-31", 5000, "D", "10-K", "2026-02-15"
    ) |>
    dplyr::mutate(
        start = as.Date(start), end = as.Date(end), filed = as.Date(filed),
        first_filed = filed)
}

make_history <- function() {
    tibble::tribble(
        ~metric,                    ~period,    ~start,       ~end,         ~val,  ~filed,       ~tag,                           ~source,    ~first_filed,
        "operating_cash_flow",       "Q",       "2025-01-01", "2025-03-31", 300,   "2025-05-01", "NetCashProvidedByUsedInOperatingActivities",            "reported", "2025-05-01",
        "capex",                     "Q",       "2025-01-01", "2025-03-31", 100,   "2025-05-01", "PaymentsToAcquirePropertyPlantAndEquipment", "reported", "2025-05-01",
        "operating_income",          "Q",       "2025-01-01", "2025-03-31", 200,   "2025-05-01", "OperatingIncomeLoss",              "reported", "2025-05-01",
        "operating_income",          "Q",       "2025-04-01", "2025-06-30", 210,   "2025-08-01", "OperatingIncomeLoss",              "reported", "2025-08-01",
        "depreciation_amortization", "Q",       "2025-01-01", "2025-03-31", 50,    "2025-05-10", "DepreciationDepletionAndAmortization",  "reported", "2025-05-10",
        "operating_cash_flow",       "Q",       "2025-10-01", "2025-12-31", 350,   "2026-02-15", "NetCashProvidedByUsedInOperatingActivities",            "reported", "2026-02-15",
        "capex",                     "Q",       "2025-10-01", "2025-12-31", 120,   "2026-02-15", "PaymentsToAcquirePropertyPlantAndEquipment", "reported", "2026-02-15",
        "operating_cash_flow",       "FY",      "2025-01-01", "2025-12-31", 1200,  "2026-02-15", "NetCashProvidedByUsedInOperatingActivities",            "reported", "2026-02-15",
        "capex",                     "FY",      "2025-01-01", "2025-12-31", 450,   "2026-02-15", "PaymentsToAcquirePropertyPlantAndEquipment", "reported", "2026-02-15",
        "operating_income",          "FY",      "2025-01-01", "2025-12-31", 800,   "2026-02-15", "OperatingIncomeLoss",              "reported", "2026-02-15",
        "depreciation_amortization", "FY",      "2025-01-01", "2025-12-31", 210,   "2026-02-15", "DepreciationDepletionAndAmortization",  "reported", "2026-02-15",
        "capex",                     "Q",       "2025-04-01", "2025-06-30", 110,   "2025-08-01", "PaymentsToAcquirePropertyPlantAndEquipment",    "reported", "2025-08-01",
        "debt_noncurrent",           "instant", NA_character_, "2025-09-30", 880,  "2025-11-01", "LongTermDebtAndCapitalLeaseObligations",   "reported", "2025-11-01",
        "debt_current",              "instant", NA_character_, "2025-12-31", 100,  "2026-02-15", "DebtCurrent",           "reported", "2026-02-15",
        "debt_noncurrent",           "instant", NA_character_, "2025-12-31", 900,  "2026-02-15", "LongTermDebtAndCapitalLeaseObligations",   "reported", "2026-02-15",
        "cash",                      "instant", NA_character_, "2025-12-31", 150,  "2026-02-15", "CashAndCashEquivalentsAtCarryingValue", "reported", "2026-02-15"
    ) |>
    dplyr::mutate(start = as.Date(start), end = as.Date(end),
                  filed = as.Date(filed), first_filed = as.Date(first_filed)) |>
    dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}

make_q4_history <- function() {
    tibble::tribble(
        ~metric, ~period, ~start, ~end, ~val, ~filed, ~tag, ~source, ~first_filed,
        "diluted_shares", "Q", "2024-01-01", "2024-03-31", 10, "2024-05-10", "WeightedAverageNumberOfDilutedSharesOutstanding", "reported", "2024-05-10",
        "diluted_shares", "Q", "2024-04-01", "2024-06-30", 10, "2024-08-10", "WeightedAverageNumberOfDilutedSharesOutstanding", "reported", "2024-08-10",
        "diluted_shares", "Q", "2024-07-01", "2024-09-30", 10, "2024-12-10", "WeightedAverageNumberOfDilutedSharesOutstanding", "reported", "2024-12-10",
        "diluted_shares", "FY", "2024-01-01", "2024-12-31", 10, "2025-02-15", "WeightedAverageNumberOfDilutedSharesOutstanding", "reported", "2025-02-15",
        "diluted_shares", "Q", "2025-01-01", "2025-03-31", 10, "2025-05-10", "WeightedAverageNumberOfDilutedSharesOutstanding", "reported", "2025-05-10",
        "revenue", "Q", "2024-01-01", "2024-03-31", 10, "2024-05-10", "Revenues", "reported", "2024-05-10",
        "revenue", "Q", "2024-04-01", "2024-06-30", 11, "2024-08-10", "Revenues", "reported", "2024-08-10",
        "revenue", "Q", "2024-07-01", "2024-09-30", 21, "2024-12-10", "Revenues", "reported", "2024-12-10",
        "revenue", "FY", "2024-01-01", "2024-12-31", 32, "2025-02-15", "Revenues", "reported", "2025-02-15",
        "revenue", "Q", "2025-01-01", "2025-03-31", 31, "2025-05-10", "Revenues", "reported", "2025-05-10",
        "eps_diluted", "Q", "2024-01-01", "2024-03-31", .5, "2024-05-10", "EarningsPerShareDiluted", "reported", "2024-05-10",
        "eps_diluted", "Q", "2024-04-01", "2024-06-30", .4, "2024-08-10", "EarningsPerShareDiluted", "reported", "2024-08-10",
        "eps_diluted", "Q", "2024-07-01", "2024-09-30", .6, "2024-12-10", "EarningsPerShareDiluted", "reported", "2024-12-10",
        "eps_diluted", "Q", "2024-10-01", "2024-12-31", .6, "2025-02-15", "EarningsPerShareDiluted", "reported", "2025-02-15",
        "eps_diluted", "FY", "2024-01-01", "2024-12-31", .4, "2025-02-15", "EarningsPerShareDiluted", "reported", "2025-02-15",
        "eps_diluted", "Q", "2025-01-01", "2025-03-31", .5, "2025-05-10", "EarningsPerShareDiluted", "reported", "2025-05-10"
    ) |>
    dplyr::mutate(dplyr::across(c(start, end, filed, first_filed), as.Date)) |>
    dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}

make_quarters <- function() {
    tibble::tribble(
        ~metric, ~period, ~start, ~end, ~val, ~filed, ~tag, ~source, ~first_filed,
        "revenue", "Q", "2024-10-01", "2024-12-31", 90, "2025-02-15", "Revenues", "reported", "2025-02-15",
        "revenue", "Q", "2025-01-01", "2025-03-31", 100, "2026-02-15", "Revenues", "reported", "2025-05-01",
        "revenue", "Q", "2025-04-01", "2025-06-30", 110, "2025-08-01", "Revenues", "reported", "2025-08-01",
        "revenue", "Q", "2025-07-01", "2025-09-30", 120, "2025-11-01", "Revenues", "reported", "2025-11-01",
        "revenue", "Q", "2025-10-01", "2025-12-31", 130, "2026-02-15", "Revenues", "reported", "2026-02-15",
        "revenue", "FY", "2025-01-01", "2025-12-31", 460, "2026-02-15", "Revenues", "reported", "2026-02-15",
        "interest_expense", "Q", "2024-01-01", "2024-03-31", 10, "2024-05-01", "InterestExpense", "reported", "2024-05-01",
        "interest_expense", "Q", "2024-04-01", "2024-06-30", 11, "2024-08-01", "InterestExpense", "reported", "2024-08-01",
        "interest_expense", "Q", "2024-10-01", "2024-12-31", 13, "2025-02-15", "InterestExpense", "reported", "2025-02-15",
        "interest_expense", "Q", "2025-01-01", "2025-03-31", 14, "2025-05-01", "InterestExpense", "reported", "2025-05-01",
        "eps_diluted", "Q", "2025-01-01", "2025-03-31", 0.5, "2025-05-01", "EarningsPerShareDiluted", "reported", "2025-05-01",
        "eps_diluted", "Q", "2025-04-01", "2025-06-30", 0.6, "2025-08-01", "EarningsPerShareDiluted", "reported", "2025-11-01",
        "eps_diluted", "Q", "2025-07-01", "2025-09-30", 0.6, "2025-11-01", "EarningsPerShareDiluted", "reported", "2025-11-01",
        "eps_diluted", "Q", "2025-10-01", "2025-12-31", 0.6, "2026-02-15", "EarningsPerShareDiluted", "reported", "2026-02-15",
        "total_assets", "instant", NA_character_, "2025-12-31", 5000, "2026-02-15", "Assets", "reported", "2026-02-15"
    ) |>
    dplyr::mutate(start = as.Date(start), end = as.Date(end),
                  filed = as.Date(filed), first_filed = as.Date(first_filed)) |>
    dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}

make_ratio_history <- function() {
    tibble::tribble(
        ~metric, ~period, ~start, ~end, ~val, ~tag, ~source, ~filed, ~first_filed,
        "revenue", "FY", "2025-01-01", "2025-12-31", 1000, "Revenues", "reported", "2026-02-15", "2026-02-15",
        "operating_income", "FY", "2025-01-01", "2025-12-31", 200, "OperatingIncome", "reported", "2026-02-15", "2026-02-15",
        "net_income", "FY", "2025-01-01", "2025-12-31", 120, "NetIncomeLoss", "reported", "2026-02-15", "2026-02-15",
        "income_tax", "FY", "2025-01-01", "2025-12-31", 30, "IncomeTax", "reported", "2026-02-15", "2026-02-15",
        "interest_expense", "FY", "2025-01-01", "2025-12-31", 40, "InterestExpense", "reported", "2026-02-15", "2026-02-15",
        "depreciation_amortization", "FY", "2025-01-01", "2025-12-31", 50, "DepreciationAndAmortization", "reported", "2026-02-15", "2026-02-15",
        "operating_cash_flow", "FY", "2025-01-01", "2025-12-31", 300, "OperatingCashFlow", "reported", "2026-02-15", "2026-02-15",
        "capex", "FY", "2025-01-01", "2025-12-31", 100, "PaymentsToAcquirePropertyPlantAndEquipment", "reported", "2026-02-15", "2026-02-15",
        "dividends_paid", "FY", "2025-01-01", "2025-12-31", 80, "DividendsPaid", "reported", "2026-02-15", "2026-02-15",
        "cash", "instant", NA_character_, "2025-12-31", 200, "CashAndCashEquivalent", "reported", "2026-02-15", "2026-02-15",
        "equity", "instant", NA_character_, "2025-12-31", 500, "Equity", "reported", "2026-03-01", "2026-02-15",
        "debt_current", "instant", NA_character_, "2025-12-31", 100, "DebtCurrent", "reported", "2026-02-15", "2026-02-15",
        "debt_noncurrent", "instant", NA_character_, "2025-12-31", 400, "DebtNoncurrent", "reported", "2026-02-15", "2026-02-15",
        "revenue", "Q", "2025-10-01", "2025-12-31", 260, "Revenues", "reported", "2026-02-15", "2026-02-15",
        "operating_income", "Q", "2025-10-01", "2025-12-31", 52, "OperatingIncomeLoss", "reported", "2026-02-15", "2026-02-15",
        "net_income", "Q", "2025-10-01", "2025-12-31", 26, "NetIncomeLoss", "reported", "2026-02-15", "2026-02-15",
        "interest_expense", "Q", "2025-10-01", "2025-12-31", 0, "InterestExpense", "reported", "2026-02-15", "2026-02-15"
    ) |>
    dplyr::mutate(start = as.Date(start), end = as.Date(end),
                  filed = as.Date(filed), first_filed = as.Date(first_filed)) |>
    dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}

make_market_history <- function() {
    tibble::tribble(
        ~metric, ~period, ~start, ~end, ~val, ~source, ~tag, ~filed, ~first_filed,
        "shares_outstanding", "instant", NA_character_, "2024-01-20", 100, "reported", "EntityCommonStockSharesOutstanding", "2024-01-25", "2024-01-25",
        "shares_outstanding", "instant", NA_character_, "2024-03-15", 210, "reported", "EntityCommonStockSharesOutstanding", "2024-04-05", "2024-04-05",
        "net_debt", "instant", NA_character_, "2022-12-31", 999, "computed", NA_character_, "2024-02-10", "2024-02-10",
        "net_debt", "instant", NA_character_, "2023-12-31", 500, "computed", NA_character_, "2024-02-10", "2024-02-10",
        "revenue", "FY", "2023-01-01", "2023-12-31", 1e6, "reported", "Revenues", "2024-02-10", "2024-02-10"
    ) |>
    dplyr::mutate(start = as.Date(start), end = as.Date(end),
                  filed = as.Date(filed), first_filed = as.Date(first_filed)) |>
    dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
}

make_zero_shares_history <- function()
    dplyr::bind_rows(make_market_history(), tibble::tibble(
        metric = "shares_outstanding", period = "instant", start = as.Date(NA),
        end = as.Date("2024-02-15"), val = 0, source = "reported",
        tag = "EntityCommonStockSharesOutstanding",
        filed = as.Date("2024-02-20"), first_filed = as.Date("2024-02-20")))

make_company_history <- function() {
    dplyr::bind_rows(make_market_history(),
        tibble::tribble(
        ~metric, ~period, ~start, ~end, ~val, ~source, ~tag, ~filed, ~first_filed,
        "net_income", "Q", "2023-01-01", "2023-03-31", 26, "reported", "NetIncomeLoss", "2023-04-15", "2023-04-15",
        "net_income", "Q", "2023-04-01", "2023-06-30", 30, "reported", "NetIncomeLoss", "2023-08-15", "2023-08-15",
        "net_income", "Q", "2023-07-01", "2023-09-30", 34, "reported", "NetIncomeLoss", "2023-10-15", "2023-10-15",
        "net_income", "Q", "2023-10-01", "2023-12-31", 34, "derived", "NetIncomeLoss", "2024-02-20", "2024-02-20",
        "net_income", "FY", "2023-01-01", "2023-12-31", 1000, "reported", "NetIncomeLoss", "2024-02-20", "2024-02-20",
        "net_income", "Q", "2024-01-01", "2024-03-31", -150, "reported", "NetIncomeLoss", "2024-04-15", "2024-04-15",
        "revenue", "Q", "2023-01-01", "2023-03-31", 34, "reported", "Revenues", "2023-04-15", "2023-04-15",
        "revenue", "Q", "2023-04-01", "2023-06-30", 38, "reported", "Revenues", "2023-08-15", "2023-08-15",
        "revenue", "Q", "2023-07-01", "2023-09-30", 40, "reported", "Revenues", "2023-10-15", "2023-10-15",
        "revenue", "Q", "2023-10-01", "2023-12-31", 40, "derived", "Revenues", "2024-02-20", "2024-02-20",
        "revenue", "Q", "2024-01-01", "2024-03-31", 38, "reported", "Revenues", "2024-04-15", "2024-04-15",
        "operating_income", "Q", "2023-01-01", "2023-03-31", 10, "reported", "OperatingIncome", "2023-04-15", "2023-04-15",
        "operating_income", "Q", "2023-04-01", "2023-06-30", 12, "reported", "OperatingIncome", "2023-08-15", "2023-08-15",
        "operating_income", "Q", "2023-07-01", "2023-09-30", 18, "reported", "OperatingIncome", "2023-10-15", "2023-10-15",
        "operating_income", "Q", "2023-10-01", "2023-12-31", 16, "derived", "OperatingIncome", "2024-02-20", "2024-02-20",
        "operating_income", "Q", "2024-01-01", "2024-03-31", 12, "reported", "OperatingIncome", "2024-04-15", "2024-04-15",
        "depreciation_amortization", "Q", "2023-01-01", "2023-03-31", 2, "reported", "DepreciationAndAmortization", "2023-04-15", "2023-04-15",
        "depreciation_amortization", "Q", "2023-04-01", "2023-06-30", 2, "reported", "DepreciationAndAmortization", "2023-08-15", "2023-08-15",
        "depreciation_amortization", "Q", "2023-07-01", "2023-09-30", 1, "reported", "DepreciationAndAmortization", "2023-10-15", "2023-10-15",
        "depreciation_amortization", "Q", "2023-10-01", "2023-12-31", 1, "derived", "DepreciationAndAmortization", "2024-02-20", "2024-02-20",
        "depreciation_amortization", "Q", "2024-01-01", "2024-03-31", 2, "reported", "DepreciationAndAmortization", "2024-04-15", "2024-04-15",
        "operating_cash_flow", "Q", "2023-01-01", "2023-03-31", 10, "reported", "OperatingCashFlow", "2023-04-15", "2023-04-15",
        "operating_cash_flow", "Q", "2023-04-01", "2023-06-30", 12, "reported", "OperatingCashFlow", "2023-08-15", "2023-08-15",
        "operating_cash_flow", "Q", "2023-07-01", "2023-09-30", 18, "reported", "OperatingCashFlow", "2023-10-15", "2023-10-15",
        "operating_cash_flow", "Q", "2023-10-01", "2023-12-31", 16, "derived", "OperatingCashFlow", "2024-02-20", "2024-02-20",
        "operating_cash_flow", "Q", "2024-01-01", "2024-03-31", 8, "reported", "OperatingCashFlow", "2024-04-15", "2024-04-15",
        "capex", "Q", "2023-01-01", "2023-03-31", 5, "reported", "CapitalExpenditure", "2023-04-15", "2023-04-15",
        "capex", "Q", "2023-04-01", "2023-06-30", 6, "reported", "CapitalExpenditure", "2023-08-15", "2023-08-15",
        "capex", "Q", "2023-07-01", "2023-09-30", 9, "reported", "CapitalExpenditure", "2023-10-15", "2023-10-15",
        "capex", "Q", "2023-10-01", "2023-12-31", 8, "derived", "CapitalExpenditure", "2024-02-20", "2024-02-20",
        "capex", "Q", "2024-01-01", "2024-03-31", 4, "reported", "CapitalExpenditure", "2024-04-15", "2024-04-15",
        "dividends_paid", "Q", "2023-01-01", "2023-03-31", 3, "reported", "Dividends", "2023-04-15", "2023-04-15",
        "dividends_paid", "Q", "2023-04-01", "2023-06-30", 3, "reported", "Dividends", "2023-08-15", "2023-08-15",
        "dividends_paid", "Q", "2023-07-01", "2023-09-30", 3, "reported", "Dividends", "2023-10-15", "2023-10-15",
        "dividends_paid", "Q", "2023-10-01", "2023-12-31", 3, "derived", "Dividends", "2024-02-20", "2024-02-20",
        "dividends_paid", "Q", "2024-01-01", "2024-03-31", 3, "reported", "Dividends", "2024-04-15", "2024-04-15"
        ) |>
        dplyr::mutate(start = as.Date(start), end = as.Date(end),
                  filed = as.Date(filed), first_filed = as.Date(first_filed)) |>
        dplyr::select(metric, period, start, end, val, source, tag, filed, first_filed)
    )
}

# company_valuation() output; current date 2024-06-28; pe tests stats and
# window, ps tests the <= percentile, fcf_yield tests no current value and the
# window edge.
make_valuation <- function() {
    tibble::tribble(
        ~date, ~multiple, ~val, ~end,
        "2013-06-28", "pe",        100,     "2013-03-31",   # outside 10y, inside 20y
        "2024-02-29", "pe",        10,      "2023-12-31",
        "2024-03-28", "pe",        12,      "2023-12-31",
        "2024-04-30", "pe",        14,      "2024-03-31",
        "2024-05-31", "pe",        16,      "2024-03-31",
        "2024-06-28", "pe",        28,      "2024-03-31",   # current
        "2024-02-29", "ps",        3,       "2023-12-31",
        "2024-03-28", "ps",        1,       "2023-12-31",
        "2024-04-30", "ps",        4,       "2024-03-31",
        "2024-05-31", "ps",        5,       "2024-03-31",
        "2024-06-28", "ps",        2,       "2024-03-31",   # current, mid-range
        "2014-06-28", "fcf_yield", 0.02,    "2014-03-31",   # exactly on the 10y edge
        "2024-02-29", "fcf_yield", 0.0127,  "2023-12-31",
        "2024-03-28", "fcf_yield", 0.0117,  "2023-12-31",
        "2024-04-30", "fcf_yield", 0.00989, "2024-03-31",
        "2024-05-31", "fcf_yield", 0.00909, "2024-03-31"    # none at current date
    ) |>
        dplyr::mutate(date = as.Date(date), end = as.Date(end))
}

make_ratios <- function() {
    tibble::tribble(
        ~ratio, ~period, ~end, ~val,
        # dropped by the window when years = 2
        "net_margin", "TTM", "2021-12-31", 0.01,
        # exactly at the years = 2 cutoff, so it must be excluded
        "net_margin", "TTM", "2022-06-30", 0.02,
        # inside the years = 2 window only if the cutoff ignores the Q row
        "net_margin", "TTM", "2022-08-31", 0.025,
        "net_margin", "TTM", "2022-12-31", 0.03,
        # the expected year_ago
        "net_margin", "TTM", "2023-06-30", 0.04,
        "net_margin", "TTM", "2023-12-31", 0.05,
        # current, and the latest TTM/instant end overall
        "net_margin", "TTM", "2024-06-30", 0.06,
        # later end, must be ignored
        "net_margin", "Q",   "2024-09-30", 0.99,
        # must be ignored
        "net_margin", "FY",  "2023-12-31", 0.50,
        "debt_to_equity", "instant", "2023-06-30", 1.0,
        "debt_to_equity", "instant", "2024-06-30", 1.2,
        # stale ratio
        "interest_coverage", "TTM", "2022-03-31", 4.0,
        # stale ratio
        "interest_coverage", "TTM", "2023-03-31", 5.0,
        # only one row, so year_ago is NA
        "roe", "TTM", "2024-06-30", 0.15,
        # 52/53-week year
        "roic", "TTM", "2023-07-01", 0.08,
        # 52/53-week year
        "roic", "TTM", "2024-06-29", 0.09
    ) |>
    dplyr::mutate(
        end = as.Date(end),
        start = dplyr::if_else(period == "instant", as.Date(NA), end - 364),
        filed = end + 30,
        first_filed = filed) |>
    dplyr::relocate(start, .before = end)
}

make_coverage <- function() {
    tibble::tribble(
        ~metric, ~n_q, ~n_fy, ~n_instant, ~n_derived, ~first_end, ~last_end, ~missing_q, ~tags,
        "revenue", 8L, 0L, 0L, 0L, "2022-09-30", "2024-06-30", 0L, "Revenues",
        "capex", 8L, 0L, 0L, 0L, "2022-09-30", "2024-06-30", 0L, "A, B",
        "interest_expense", 4L, 0L, 0L, 0L, "2022-03-31", "2023-06-30", 2L, "C",
        "dividends_paid", 0L, 2L, 0L, 0L, "2023-05-16", "2024-05-16", 0L, "D",
        "inventory", 0L, 0L, 0L, 0L, NA_character_, NA_character_, 0L, NA_character_
    ) |>
    dplyr::mutate(first_end = as.Date(first_end), last_end = as.Date(last_end))
}

make_statements <- function(filing) {
    tbl <- tibble::tibble(display_label = c("Revenues", "  Service revenue", "Net income"),
                          `2025-12-31` = c("100", "80", "(5)"),
                          `2024-12-31` = c("90", "70", "12"))
    cf <- tibble::tibble(display_label = c("Net income", "  Repayments of debt \u2020"),
                         `2025-12-31` = c("(5)", "30"),
                         `2024-12-31` = c("12", "0"))
    list(accn = filing$accn, form = filing$form, filed = filing$filed,
         income = list(period = "FY", table = tbl),
         balance = NULL,
         cash_flow = list(period = "FY", table = cf))
}
