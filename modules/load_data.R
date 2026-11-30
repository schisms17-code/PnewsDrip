# Deterministic synthetic inputs for the portfolio edition.
make_demo_data <- function() {
  registry <- data.frame(
    series_id = c("CL=F", "BZ=F", "NG=F", "HO=F", "RB=F", "DCOILWTICO", "DCOILBRENTEU",
                  "GC=F", "SI=F", "HG=F", "ALI=F", "PL=F", "PA=F", "ZC=F", "ZS=F",
                  "ZW=F", "ITA", "XLE", "^VIX"),
    indicator = c("WTI crude futures", "Brent crude futures", "Natural gas futures",
                  "Heating oil futures", "RBOB gasoline futures", "WTI spot", "Brent spot",
                  "Gold futures", "Silver futures", "Copper futures", "Aluminum futures",
                  "Platinum futures", "Palladium futures", "Corn futures", "Soybean futures",
                  "Wheat futures", "Aerospace & defense ETF", "Energy sector ETF", "VIX Index"),
    sector = c(rep("Energy", 7L), rep("Metals", 6L), rep("Agriculture", 3L),
               "Defense", "Equities", "Volatility"),
    stringsAsFactors = FALSE
  )
  registry$unit <- "Synthetic price units"
  registry$unit_verification_status <- "SIMULATED"
  registry$roll_verification_status <- "SIMULATED"

  labels <- c("Energy supply", "Trade policy", "Shipping and logistics",
              "Geopolitical tensions", "Defense procurement", "Monetary policy",
              "Inflation", "Labor markets", "Commodity supply", "Weather disruption",
              "Industrial demand", "Market liquidity")
  risk_profile <- data.frame(risk_id = sprintf("R%02d", seq_along(labels)),
                             risk_dimension = labels, stringsAsFactors = FALSE)
  calendar <- seq(as.Date("2025-08-18"), as.Date("2025-10-05"), by = "day")
  trading <- calendar[!as.POSIXlt(calendar)$wday %in% c(0L, 6L)]
  news_dates <- tail(calendar, 21L)
  checkpoints <- seq_along(trading)
  market <- do.call(rbind, lapply(seq_len(nrow(registry)), function(i) {
    shocks <- 0.004 * sin(checkpoints * (0.6 + i / 40)) +
      0.002 * cos(checkpoints * 1.3 + i)
    shocks[c(24L, 29L, 34L)] <- c(0.023, -0.030, 0.028) * (1 + i / 40)
    value <- (28 + 5 * i) * cumprod(1 + shocks)
    change <- c(NA_real_, 100 * diff(value) / head(value, -1L))
    vol <- z <- rep(NA_real_, length(value))
    for (j in seq.int(22L, length(value))) {
      prior <- change[seq.int(j - 20L, j - 1L)]
      vol[j] <- stats::sd(change[seq.int(j - 19L, j)])
      z[j] <- (change[j] - mean(prior)) / stats::sd(prior)
    }
    data.frame(series_id = registry$series_id[i], date = trading,
      value = value, pct_change = change, volatility_20 = vol, change_zscore = z,
      unit = registry$unit[i], discontinuity_screen = abs(z) >= 4)
  }))

  stories <- c(
    "Refinery outage tightens regional fuel supply",
    "Trade officials outline revised tariff timetable",
    "Freight operators reroute cargo around port delays",
    "Negotiators resume regional security talks",
    "Defense agency releases procurement schedule",
    "Central bank signals a slower policy path",
    "Wholesale prices rise in the latest estimate",
    "Employers report fewer open positions",
    "Mine operator revises quarterly output estimate",
    "Storm interrupts agricultural shipments",
    "Manufacturers report a pickup in new orders",
    "Dealers widen spreads during a volatile session"
  )
  news <- do.call(rbind, lapply(seq_along(news_dates), function(i) {
    j <- seq_along(labels)
    hit <- ((i + 2L * j) %% 5L) <= 1L
    data.frame(observed_day = rep(news_dates[i], sum(hit)),
      risk_id = risk_profile$risk_id[hit], risk_dimension = labels[hit],
      headline = stories[hit], stringsAsFactors = FALSE)
  }))
  total <- tabulate(match(news$observed_day, news_dates), nbins = length(news_dates))
  risk <- do.call(rbind, lapply(seq_len(nrow(risk_profile)), function(i) {
    days <- news$observed_day[news$risk_id == risk_profile$risk_id[i]]
    matched <- tabulate(match(days, news_dates), nbins = length(news_dates))
    intensity <- 100 * matched / total
    delta <- c(NA_real_, diff(intensity))
    data.frame(observed_day = news_dates, risk_id = risk_profile$risk_id[i],
      risk_dimension = labels[i], matched_headlines = matched, total_headlines = total,
      signal_intensity = intensity, signal_acceleration = delta,
      signal_persistence = matched > 0L & c(FALSE, head(matched, -1L) > 0L),
      headline_signal_status = ifelse(is.na(delta), "BASELINE_UNAVAILABLE",
        ifelse(delta > 0, "INCREASING", ifelse(delta < 0, "DECREASING", "UNCHANGED"))))
  }))

  monitoring <- merge(risk, registry[c("series_id", "indicator", "sector")], by = NULL)
  prices <- market[c("series_id", "date", "pct_change", "change_zscore")]
  names(prices)[2L] <- "observed_day"
  monitoring <- merge(monitoring, prices, by = c("series_id", "observed_day"), all.x = TRUE)
  evaluated <- is.finite(monitoring$change_zscore) & is.finite(monitoring$signal_acceleration)
  monitoring$concurrent_alert <- ifelse(evaluated,
    monitoring$signal_acceleration > 0 & abs(monitoring$change_zscore) >= 2, NA)
  monitoring$monitoring_status <- ifelse(!evaluated, "UNAVAILABLE",
    ifelse(monitoring$concurrent_alert, "CONCURRENT_SIGNAL", "NO_ALERT"))
  alerts <- monitoring[monitoring$concurrent_alert %in% TRUE, , drop = FALSE]
  daily <- data.frame(observed_day = news_dates, observed_headlines = total,
    alert_combinations = tabulate(match(alerts$observed_day, news_dates), nbins = length(news_dates)))
  stopifnot(nrow(registry) == 19L, nrow(risk_profile) == 12L, nrow(alerts) > 0L,
    !anyDuplicated(market[c("date", "series_id")]),
    nrow(monitoring) == length(news_dates) * nrow(registry) * nrow(risk_profile),
    sum(daily$observed_headlines) == nrow(news))
  list(market_registry = registry, market_indicators = market,
       risk_profile = risk_profile, risk_indicators = risk, monitoring = monitoring,
       daily_intelligence = daily, alert_candidates = alerts, headlines = news)
}

b <- make_demo_data()
m <- b$market_indicators
r <- b$risk_indicators
mon <- b$monitoring
reg <- b$market_registry
daily <- b$daily_intelligence
alerts <- b$alert_candidates
headlines <- b$headlines
