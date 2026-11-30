# Illustrative exposure weights for the demo.
exlevels <- c("HIGH", "MODERATE", "LOW")
registry <- merge(b$risk_profile, reg[c("series_id", "sector")], by = NULL)
registry$exposure_weight <- 1L + ((match(registry$risk_id, b$risk_profile$risk_id) +
  match(registry$series_id, reg$series_id)) %% 3L)
registry$exposure_level <- c("LOW", "MODERATE", "HIGH")[registry$exposure_weight]
registry$rationale <- "Illustrative demo weight"
registry$rule_origin <- "SYNTHETIC"
ex <- list(indicator = registry)

ex_monitoring <- merge(mon, registry[c("risk_id", "series_id", "exposure_weight",
  "exposure_level", "rationale")], by = c("risk_id", "series_id"), all.x = TRUE)
names(ex_monitoring)[names(ex_monitoring) == "rationale"] <- "exposure_rationale"
ex_monitoring$market_date_id <- paste(ex_monitoring$series_id, ex_monitoring$observed_day, sep = "|")
ex_alerts <- ex_monitoring[ex_monitoring$concurrent_alert %in% TRUE, , drop = FALSE]
ex_alerts <- ex_alerts[order(-ex_alerts$exposure_weight, -abs(ex_alerts$change_zscore),
  -ex_alerts$signal_acceleration, ex_alerts$observed_day, ex_alerts$series_id), , drop = FALSE]
events <- ex_alerts[!duplicated(ex_alerts$market_date_id), c("market_date_id",
  "observed_day", "indicator", "pct_change", "change_zscore"), drop = FALSE]
events$alert_combinations <- events$high_exposure <- events$moderate_exposure <-
  events$low_exposure <- events$highest_exposure_weight <- rep(NA_integer_, nrow(events))
events$risk_ids <- rep(NA_character_, nrow(events))
ai <- list(monitoring = ex_monitoring, alerts = ex_alerts, market_date_events = events)
stopifnot(nrow(ex_alerts) == nrow(alerts), !anyNA(ex_monitoring$exposure_weight))
ex_filter <- function(d,sector,risk,dates,exposure){z<-d[d$observed_day>=dates[1]&d$observed_day<=dates[2],,drop=FALSE];if(sector!='All')z<-z[z$sector==sector,,drop=FALSE];if(risk!='All')z<-z[z$risk_id==risk,,drop=FALSE];if(exposure!='All')z<-z[z$exposure_level==exposure,,drop=FALSE];z}
ex_events <- function(z){if(!nrow(z))return(ai$market_date_events[0,,drop=FALSE]);do.call(rbind,lapply(split(seq_len(nrow(z)),z$market_date_id),function(i){q<-z[i,,drop=FALSE];v<-ai$market_date_events[match(q$market_date_id[1],ai$market_date_events$market_date_id),,drop=FALSE];v$alert_combinations<-nrow(q);v$high_exposure<-sum(q$exposure_weight==3);v$moderate_exposure<-sum(q$exposure_weight==2);v$low_exposure<-sum(q$exposure_weight==1);v$highest_exposure_weight<-max(q$exposure_weight);v$risk_ids<-paste(sort(unique(q$risk_id)),collapse=';');v}))}
ex_coverage <- function(z){do.call(rbind,lapply(exlevels,function(l){q<-z[z$exposure_level==l,,drop=FALSE];n<-sum(!is.na(q$concurrent_alert));k<-sum(q$concurrent_alert %in% TRUE);data.frame(exposure=l,evaluable=n,unavailable=nrow(q)-n,alerts=k,rate_pct=if(n)100*k/n else NA_real_)}))}
