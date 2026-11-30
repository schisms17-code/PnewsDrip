# PnewsDrip

PnewsDrip is an R Shiny dashboard that helps analysts assess emerging market risks by exploring how policy and economic headlines coincide with market movements. The broader project uses natural language processing (NLP) to analyze headlines. This portfolio demo uses synthetic data to illustrate the workflow across 12 risk dimensions and 19 market indicators, with interactive charts, filterable alerts, and CSV exports.
[Read the portfolio report and skills breakdown](PnewsDrip_portfolio_report.qmd)
## Dashboard screenshots

### Overview

![PnewsDrip overview showing headline volume, market coverage, and alerts](screenshots/overview.png)

### News–Market Explorer

![PnewsDrip headline search results and an interactive market chart](screenshots/news-market-explorer.png)

## Run locally

Install the R packages once:

```r
install.packages(c("shiny", "plotly", "dplyr"))
```

In RStudio, open `app.R` and select **Run App**, or run this from the directory that contains the files:

```r
shiny::runApp(".", host = "127.0.0.1", launch.browser = TRUE)
```

## Explore the dashboard

- **Overview** shows headline volume, risk coverage, and concurrent alert combinations.
- **Risk Monitor** shows matched headlines per 100 observed headlines by risk dimension.
- **Market Intelligence** shows simulated prices, returns, rolling volatility, and standardized changes.
- **News–Market Explorer** lets you search and export synthetic headlines and compare headline intensity with same-date market changes.
- **Alert Center** lets you filter and export simulated alert combinations. It counts distinct market-date records separately from combinations.
- **Methodology** describes the chart inputs, missing values, alert rule, and the original project’s ITA caveat.

## Data and interpretation

The demo generates its own headlines, prices, and exposure weights at startup. Tickers are recognizable labels for simulated series. No private records, provider price history, credentials, or local RDS files are required. The demo makes no RSS or market-data requests.

The alert rule combines an increase in matched headline intensity with an absolute market change z-score of at least two against the prior 20 trading observations. The display uses same-observed-date joins and leaves unmatched market values missing. The synthetic calendar uses weekdays. Charts and alerts are descriptive and unsuitable for causal, predictive, or historical intraday analysis.

The original project has a separate offline synthetic session-aware alignment test. That experimental aligner is outside the scope of this dashboard demo.

## Local acceptance check

Open each tab, search for `refinery` in News–Market Explorer, change a market indicator and date filter, and download the filtered headline and alert CSVs. Confirm the Overview shows 19 market indicators and 12 risk dimensions. The Methodology tab should show the ITA caveat.
