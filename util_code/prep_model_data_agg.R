library(tidyverse)

source("util_code/constants.R")
source("util_code/effort_layout.R")

# Prepares catch and effort data that aren't recorded trap by trap, for the
# aggregated models (model_code_*_agg.R). The trap-level version is
# prep_model_data.R.
#
# command-line args: <catch_csv> <effort_csv> <output_dir> <catch_date_format> <effort_date_format> <effort_layout>
#
# Catch CSV columns: date, trap type, crab size (carapace width, mm). One row
# per crab. Its trap type must be fukui, minnow or shrimp (in any
# capitalization); other crabs are dropped. A missing size (blank or NA)
# means the crab was counted but not measured: if only a subsample of a
# date's catch was measured, the measured crabs are taken to be a random
# sample of that catch with respect to size (see
# model_code_multiyear_agg_subset.R).
# Effort CSV columns: date, trap type, number of traps, and optionally soak
# days per trap (default 1). One row per date and trap type; rows for the
# same date and type are added up. A trap's catch rate is proportional to
# its soak time, so effort is used as trap-days (traps x soak days).
# Catch is matched to effort by date and trap type; crabs with no matching
# effort are dropped.
# effort_layout (see effort_layout.R): "single" (default) if each effort row
# is the traps checked on one date, with the columns above; "multiple" if
# each row covers one or more trap-days, as date set, date retrieved, trap
# type and number of traps. Soak days are then date retrieved - date set (so
# effort is traps x (date retrieved - date set) trap-days), and a crab
# belongs to the row of its trap type whose set-to-retrieved range contains
# its date, counted on that row's date retrieved.
# date formats use R's strptime/as.Date tokens (e.g. "%m/%d/%Y", "%Y-%m-%d")
args <- commandArgs(trailingOnly = TRUE)
catch_path <- if (length(args) >= 1) args[1] else "sample_data/draytonharbor_agg_catch.csv"
effort_path <- if (length(args) >= 2) args[2] else "sample_data/draytonharbor_agg_effort.csv"
output_dir <- if (length(args) >= 3) args[3] else "data/model_data_agg"
date_format_catch <- if (length(args) >= 4) args[4] else "%m/%d/%Y"
date_format_effort <- if (length(args) >= 5) args[5] else "%m/%d/%Y"
effort_layout <- if (length(args) >= 6) args[6] else "single"
multiple_days <- effort_layout == "multiple"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# IPM mesh, as in prep_model_data.R
min.size <- 0
max.size <- 110
nsize <- 22
b <- min.size + c(0:nsize) * (max.size - min.size) / nsize
y <- 0.5 * (b[1:nsize] + b[2:(nsize + 1)])
size_colnames <- paste0("s", b[1:nsize], "_", b[2:(nsize + 1)])

trap_types <- c("fukui", "minnow", "shrimp")  # order used in the model

catch <- read.csv(catch_path)
effort <- read.csv(effort_path)
if (ncol(catch) < 3) stop("The catch data need 3 columns: date, trap type and crab size.")
if (ncol(effort) < 3) stop("The effort data need at least 3 columns: date, trap type and number of traps.")
if (multiple_days && ncol(effort) < 4) {
  stop("The effort data need 4 columns: date set, date retrieved, trap type and number of traps.")
}

catch <- catch[, 1:3]
colnames(catch) <- c("date", "trap_type", "crab_size")
if (multiple_days) {
  effort <- data.frame(date_set = as.Date(effort[[1]], date_format_effort),
                       date = as.Date(effort[[2]], date_format_effort),
                       trap_type = effort[[3]], n_traps = effort[[4]])
  effort$soak <- soak_days_from_dates(effort$date_set, effort$date)
} else {
  effort <- data.frame(date = as.Date(effort[[1]], date_format_effort),
                       trap_type = effort[[2]], n_traps = effort[[3]],
                       soak = if (ncol(effort) >= 4) suppressWarnings(as.numeric(effort[[4]])) else 1)
  effort$date_set <- effort$date
}

catch$date <- as.Date(catch$date, date_format_catch)
catch <- catch[!is.na(catch$date), ]
effort <- effort[!is.na(effort$date) & !is.na(effort$date_set), ]

# lower case, no whitespace (as in prep_model_data.R)
clean_type <- function(v) gsub("[[:space:]]", "", tolower(ifelse(is.na(v), "", v)))
catch$trap_type <- clean_type(catch$trap_type)
effort$trap_type <- clean_type(effort$trap_type)
# only Fukui, minnow and shrimp traps (as in prep_model_data.R)
other_type <- !catch$trap_type %in% trap_types
if (any(other_type)) {
  message(sum(other_type), " crab(s) with a trap type other than fukui, ",
          "minnow or shrimp were dropped.")
  catch <- catch[!other_type, ]
}
effort <- effort[effort$trap_type %in% trap_types, ]

# effort: trap-days per date and type
effort$n_traps <- suppressWarnings(as.numeric(effort$n_traps))
bad <- is.na(effort$n_traps) | effort$n_traps < 0 | is.na(effort$soak) | effort$soak <= 0
if (any(bad)) {
  message(sum(bad), " effort row(s) with a missing or invalid number of traps ",
          "or soak days were dropped.")
  effort <- effort[!bad, ]
}
effort$trap_days <- effort$n_traps * effort$soak
# rows with no traps set aren't effort (crabs on those dates are dropped below)
effort <- effort[effort$trap_days > 0, ]

# multiple trap-days per row: each crab belongs to the row of its trap type
# whose set-to-retrieved range contains its date, and is counted on that
# row's date retrieved; crabs with no such row are dropped
if (multiple_days) {
  deployment <- match_to_deployment(catch$date, catch$trap_type, effort$date_set,
                                    effort$date, effort$trap_type)
  if (any(is.na(deployment))) {
    message(sum(is.na(deployment)), " crab(s) with no effort row of their trap ",
            "type covering their date were dropped.")
  }
  catch <- catch[!is.na(deployment), ]
  catch$date <- effort$date[deployment[!is.na(deployment)]]
}

# a missing size means the crab was counted but not measured
catch$crab_size <- suppressWarnings(as.numeric(catch$crab_size))

add_time <- function(d) {
  d$julian_day <- as.POSIXlt(d$date)$yday
  d$year <- as.integer(format(d$date, "%Y"))
  d <- d[d$julian_day >= min(biweek) & d$julian_day <= max(biweek), ]
  d$biweek <- findInterval(d$julian_day, biweek)
  d
}
catch <- add_time(catch)
effort <- add_time(effort)

# match crabs to effort by date and trap type
matched <- paste(catch$date, catch$trap_type) %in%
  paste(effort$date, effort$trap_type)
if (any(!matched)) {
  message(sum(!matched), " crab(s) with no effort on the same date and trap ",
          "type were dropped.")
  catch <- catch[matched, ]
}

# sampled biweeks: any trap-days in the biweek
effort_bw <- effort %>%
  group_by(year, biweek, trap_type) %>%
  summarise(trap_days = sum(trap_days), .groups = "drop") %>%
  filter(trap_days > 0)

n_occ <- length(biweek)
years <- sort(unique(effort_bw$year))
n_year <- length(years)
if (n_year == 0) stop("No effort within the trapping season.")
D <- biweek / 365
D <- D - min(D)

pairs <- unique(effort_bw[, c("biweek", "year")])
pairs$yidx <- match(pairs$year, years)
pairs <- pairs[order(pairs$yidx, pairs$biweek), ]
occ_t <- as.integer(pairs$biweek)
occ_y <- as.integer(pairs$yidx)
n_pair <- nrow(pairs)
pair_key <- paste(occ_t, years[occ_y])

# ---- effort: trap-days [pair, type] ----
trap_days <- matrix(0, n_pair, 3, dimnames = list(NULL, trap_types))
trap_days[cbind(match(paste(effort_bw$biweek, effort_bw$year), pair_key),
                match(effort_bw$trap_type, trap_types))] <- effort_bw$trap_days

# ---- catch ----
catch$pair <- match(paste(catch$biweek, catch$year), pair_key)
stopifnot(!any(is.na(catch$pair)))
catch$size_k <- findInterval(catch$crab_size, b, left.open = FALSE)
# sizes outside the mesh (below 0 or 110 mm and up) are in no size class, as
# in prep_model_data.R
catch <- catch[is.na(catch$crab_size) |
                 (catch$crab_size >= min.size & catch$crab_size < max.size), ]

# crabs counted but not measured: total [occasion, year] and by type
# [pair, type]
nosize <- catch[is.na(catch$crab_size), ]
catch <- catch[!is.na(catch$crab_size), ]
C_T_nosize <- matrix(0L, n_occ, n_year, dimnames = list(NULL, years))
C_type_nosize <- matrix(0L, n_pair, 3, dimnames = list(NULL, trap_types))
for (r in seq_len(nrow(nosize))) {
  j <- nosize$pair[r]
  C_T_nosize[occ_t[j], occ_y[j]] <- C_T_nosize[occ_t[j], occ_y[j]] + 1L
  i <- cbind(j, match(nosize$trap_type[r], trap_types))
  C_type_nosize[i] <- C_type_nosize[i] + 1L
}

# total catch [occasion, year, size]
C_T <- array(0L, dim = c(n_occ, n_year, nsize),
             dimnames = list(NULL, years, size_colnames))
for (r in seq_len(nrow(catch))) {
  j <- catch$pair[r]
  C_T[occ_t[j], occ_y[j], catch$size_k[r]] <- C_T[occ_t[j], occ_y[j], catch$size_k[r]] + 1L
}

# catch by type [pair, type, size]
C_type <- array(0L, dim = c(n_pair, 3, nsize),
                dimnames = list(NULL, trap_types, size_colnames))
for (r in seq_len(nrow(catch))) {
  i <- cbind(catch$pair[r], match(catch$trap_type[r], trap_types), catch$size_k[r])
  C_type[i] <- C_type[i] + 1L
}

message(n_pair, " sampled biweeks in ", n_year, " year(s); ", sum(C_T),
        " crabs measured; ", round(sum(trap_days)), " trap-days.")
if (sum(C_T_nosize) > 0) {
  message(sum(C_T_nosize), " crabs counted without sizes.")
}

saveRDS(TRUE, file.path(output_dir, "aggregated.rds"))
saveRDS(C_T, file.path(output_dir, "ncap.rds"))
saveRDS(C_type, file.path(output_dir, "ncap_by_type.rds"))
saveRDS(trap_days, file.path(output_dir, "trap_days.rds"))
# crabs counted but not measured
saveRDS(C_T_nosize, file.path(output_dir, "ncap_nosize.rds"))
saveRDS(C_type_nosize, file.path(output_dir, "ncap_nosize_by_type.rds"))
saveRDS(n_occ, file.path(output_dir, "n_occ.rds"))
saveRDS(n_year, file.path(output_dir, "n_year.rds"))
saveRDS(years, file.path(output_dir, "years.rds"))
saveRDS(n_pair, file.path(output_dir, "n_pair.rds"))
saveRDS(occ_t, file.path(output_dir, "occ_t.rds"))
saveRDS(occ_y, file.path(output_dir, "occ_y.rds"))
saveRDS(D, file.path(output_dir, "D.rds"))
saveRDS(y, file.path(output_dir, "x.rds"))
saveRDS(b, file.path(output_dir, "b.rds"))
