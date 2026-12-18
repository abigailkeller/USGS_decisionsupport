# Helpers for effort data where each row covers one or more trap-days,
# shared by prep_model_data.R (trap-level) and prep_model_data_agg.R
# (aggregated).
#
# The app asks "Does each row in your effort data correspond to one trap-day
# or multiple trap-days?" and passes the answer to the prep scripts as
# "single" or "multiple":
#   - single: each effort row has one date (the date the trap was checked);
#     every trap soaked for 1 day, and a crab matches the effort row on its
#     own date
#   - multiple: each effort row has a date set and a date retrieved; the
#     trap soaked for (date retrieved - date set) days, and a crab matches
#     the effort row whose set-to-retrieved range (inclusive) contains its
#     date. The crab is then counted on that row's date retrieved, which
#     decides its biweek.

# soak days (date retrieved - date set). A trap retrieved before it was set
# is NA (the row is dropped); one set and retrieved on the same day counts
# as 1 day.
soak_days_from_dates <- function(date_set, date_retrieved) {
  soak <- as.numeric(date_retrieved - date_set)
  backwards <- !is.na(soak) & soak < 0
  same_day <- !is.na(soak) & soak == 0
  if (any(backwards)) {
    message(sum(backwards), " effort row(s) with a date retrieved before the ",
            "date set were dropped.")
  }
  if (any(same_day)) {
    message(sum(same_day), " effort row(s) were set and retrieved on the same ",
            "day; each is counted as 1 soak day.")
  }
  soak[backwards] <- NA
  soak[same_day] <- 1
  soak
}

# For each crab, the effort row it was caught in: same key (trap ID and type
# for trap-level data, trap type for aggregated data) and date set <= crab's
# date <= date retrieved. If more than one row qualifies (e.g. a trap
# retrieved and set again on the crab's date), the one retrieved first is
# used, so a crab recorded on a retrieval date goes with the trap retrieved
# that day. NA when no row qualifies.
match_to_deployment <- function(catch_date, catch_key, date_set, date_retrieved,
                                effort_key) {
  out <- rep(NA_integer_, length(catch_date))
  ord <- order(date_retrieved)
  by_key <- split(ord, effort_key[ord])
  for (key in intersect(unique(catch_key), names(by_key))) {
    rows <- which(catch_key == key & !is.na(catch_date))
    cand <- by_key[[key]]
    for (i in rows) {
      ok <- cand[date_set[cand] <= catch_date[i] & date_retrieved[cand] >= catch_date[i]]
      if (length(ok)) out[i] <- ok[1]
    }
  }
  out
}
