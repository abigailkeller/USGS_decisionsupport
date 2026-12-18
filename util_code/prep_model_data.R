library(tidyverse)

source("util_code/constants.R")
source("util_code/effort_layout.R")

# command-line args: <catch_csv> <effort_csv> <output_dir> <catch_date_format> <effort_date_format> <effort_layout>
#
# Catch CSV columns: date, trap type, trap ID, crab size (carapace width,
# mm). A missing size means the crab was counted but not measured.
# Effort CSV columns: date, trap type, trap ID, and optionally a fourth
# column saying whether that trap's crabs were measured (yes/no, true/false
# or 1/0). Measurement is per trap: every crab in a trap was measured, or
# none was. Without the column, a trap counts as measured unless any of its
# crabs is missing a size.
# effort_layout (see effort_layout.R): "single" (default) if each effort row
# is one trap-day, with the columns above (soak days 1); "multiple" if each
# row covers one or more trap-days, with a date set column first (date set,
# date retrieved, trap type, trap ID, ...). A crab then belongs to the row
# for its trap whose set-to-retrieved range contains its date, and the trap's
# soak days are date retrieved - date set.
# date formats use R's strptime/as.Date tokens (e.g. "%m/%d/%Y", "%Y-%m-%d")
# falls back to the bundled sample data when run with no args (unchanged
# standalone behavior)
args <- commandArgs(trailingOnly = TRUE)
catch_path <- if (length(args) >= 1) args[1] else "sample_data/draytonharbor_catch.csv"
effort_path <- if (length(args) >= 2) args[2] else "sample_data/draytonharbor_effort.csv"
output_dir <- if (length(args) >= 3) args[3] else "data/model_data"
date_format_catch <- if (length(args) >= 4) args[4] else "%m/%d/%Y"
date_format_effort <- if (length(args) >= 5) args[5] else "%m/%d/%Y"
effort_layout <- if (length(args) >= 6) args[6] else "single"
multiple_days <- effort_layout == "multiple"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
# trap-level data: clear any aggregated-data marker left in this folder by
# prep_model_data_agg.R, so build_model_inputs.R reads these files
unlink(file.path(output_dir, "aggregated.rds"))

# create parameters for IPM mesh
min.size <- 0
max.size <- 110
nsize <- 22 # number of cells in the discretized kernel
b <- min.size + c(0:nsize) * (max.size - min.size) / nsize 
y <- 0.5 * (b[1:nsize] + b[2:(nsize + 1)]) # mesh points (midpoints of the cells)

# get size column names
size_colnames <- rep(NA, length(b) - 1)
for(i in 1:(length(b) - 1)){
  size_colnames[i] <- paste0("s", b[i], "_", b[i + 1])
}

# read in sample data
catch <- read.csv(catch_path)
effort <- read.csv(effort_path)
# multiple trap-days per row: the first column is the date set; the rest are
# as for one trap-day per row
if (multiple_days) {
  effort_date_set <- as.Date(effort[[1]], date_format_effort)
  effort <- effort[, -1, drop = FALSE]
}

# convert date
catch$Date <- as.Date(catch$Date, date_format_catch)
effort$Date <- as.Date(effort$Date, date_format_effort)

# soak days: 1 per row, or date retrieved - date set
if (multiple_days) {
  effort_soak <- soak_days_from_dates(effort_date_set, effort$Date)
} else {
  effort_date_set <- effort$Date
  effort_soak <- rep(1, nrow(effort))
}

# remove rows without date (or, with multiple trap-days, with an invalid
# date set)
keep <- !is.na(effort$Date) & !is.na(effort_soak)
effort <- effort[keep, ]
effort_soak <- effort_soak[keep]
effort_date_set <- effort_date_set[keep]
catch <- catch[!is.na(catch$Date), ]

# get relevant columns and rename
colnames(catch) <- c("date", "trap_type", "trap_id", "crab_size")
# optional 4th effort column: were this trap's crabs measured?
parse_measured <- function(v) {
  v <- tolower(trimws(as.character(v)))
  out <- rep(NA, length(v))
  out[v %in% c("yes", "y", "true", "t", "1")] <- TRUE
  out[v %in% c("no", "n", "false", "f", "0")] <- FALSE
  out
}
effort_measured <- if (ncol(effort) >= 4) parse_measured(effort[[4]]) else rep(NA, nrow(effort))
effort <- effort[, 1:3]
colnames(effort) <- c("date", "trap_type", "trap_id")
# not stated: decided below from whether its crabs have sizes
effort$measured_stated <- effort_measured
effort$soak <- effort_soak
effort$date_set <- effort_date_set

# convert to lower case and remove whitespace, so trap IDs and types match
# regardless of capitalization or spacing (the app's data checks compare them
# the same way; see runQualityChecks in script.js). Each crab is then joined
# to its trap by trap ID, trap type and date.
catch <- catch %>% 
  mutate(across(c(trap_type, trap_id), tolower)) %>% 
  mutate(across(c(trap_type, trap_id),  ~ gsub("[[:space:]]", "", .x)))
effort <- effort %>% 
  mutate(across(c(trap_type, trap_id), tolower)) %>% 
  mutate(across(c(trap_type, trap_id),  ~ gsub("[[:space:]]", "", .x)))

# keep only fukui, minnow, shrimp
catch <- catch[catch$trap_type %in% c("minnow", "fukui", "shrimp"), ]
effort <- effort[effort$trap_type %in% c("minnow", "fukui", "shrimp"), ]

# multiple trap-days per row: each crab belongs to the row for its trap (ID
# and type) whose set-to-retrieved range contains its date, and is counted
# on that row's date retrieved, so the join below (by trap, type and date)
# finds it. Crabs with no such row aren't joined to any trap, as with one
# trap-day per row.
if (multiple_days) {
  deployment <- match_to_deployment(catch$date, paste(catch$trap_id, catch$trap_type),
                                    effort$date_set, effort$date,
                                    paste(effort$trap_id, effort$trap_type))
  if (any(is.na(deployment))) {
    message(sum(is.na(deployment)), " crab(s) with no effort row for their ",
            "trap covering their date were dropped.")
  }
  catch <- catch[!is.na(deployment), ]
  catch$date <- effort$date[deployment[!is.na(deployment)]]
}

# add Julian day
effort$julian_day <- as.POSIXlt(effort$date, format = date_format_effort)$yday
catch$julian_day <- as.POSIXlt(catch$date, format = date_format_effort)$yday

# subset effort to be within the biweek bounds
effort <- effort[c(effort$julian_day >= min(biweek[1]) & 
                     effort$julian_day <= max(biweek)), ]
catch <- catch[c(catch$julian_day >= min(biweek[1]) & 
                   catch$julian_day <= max(biweek)), ]

# add year
effort$year <- as.integer(format(as.Date(effort$date, 
                                         format = date_format_effort), "%Y"))
catch$year <- as.integer(format(as.Date(catch$date, 
                                        format = date_format_catch), "%Y"))

# add biweekly index
effort$biweek <- findInterval(as.numeric(effort$julian_day), biweek)

# add dummy variables for trap type and create trap_ID column
effort <- effort %>%
  mutate(shrimp = ifelse(trap_type == "shrimp", 1, 0),
         fukui = ifelse(trap_type == "fukui", 1, 0),
         minnow = ifelse(trap_type == "minnow", 1, 0)) %>%
  unite("ID", c("trap_id", "julian_day", "year"),
        sep = "_", remove = FALSE)


# add unique trap id for biweekly index/year
effort_unique <- effort %>%
  group_by(biweek, year) %>%
  tally()

# remove effort data from biweek/year combinations with only one trap (a
# single trap can't identify a capture probability for that occasion/year)
one_trap <- effort_unique[effort_unique$n == 1, c("biweek", "year")]
if (nrow(one_trap) > 0) {
  effort_key <- paste(effort$biweek, effort$year)
  one_trap_key <- paste(one_trap$biweek, one_trap$year)
  effort <- effort[!effort_key %in% one_trap_key, ]
  effort_unique <- effort_unique[effort_unique$n != 1, ]
}

# create new empty dataframe
effort2 <- as.data.frame(matrix(NA, nrow = 0, ncol = ncol(effort) + 1))
colnames(effort2) <- c(colnames(effort), "trap_int")

# create new effort df with trap integer for each trap in each biweekly index of trapping
for (i in 1:nrow(effort_unique)) {
  bw <- as.numeric(effort_unique[i, "biweek"])
  yr <- as.numeric(effort_unique[i, "year"])
  
  # subset of original effort data for this biweek/year
  subset <- effort[effort$biweek == bw & effort$year == yr, ]
  
  # sequential index within this combination
  subset <- subset %>% mutate(trap_int = 1:nrow(subset))
  
  effort2 <- rbind(effort2, subset)
}

# convert catch size to numeric; a missing size (NA) means the crab was
# counted but not measured
catch$crab_size <- suppressWarnings(as.numeric(catch$crab_size))

# add size ID to catch data (unmeasured crabs are in no size class)
for (i in 1:(length(b) - 1)){
  catch[[size_colnames[i]]] <- ifelse(!is.na(catch$crab_size) &
                                        catch$crab_size >= b[i] &
                                        catch$crab_size < b[i + 1], 1, 0)
}
catch$n_nosize <- as.integer(is.na(catch$crab_size))

# add trap ID to catch data
catch_total <- catch %>%
  unite("ID", c("trap_id", "julian_day", "year"),
        sep = "_", remove = FALSE) %>%
  group_by(ID, julian_day, trap_type) %>%
  summarise_at(c(size_colnames, "n_nosize"), sum)

# add catch to effort data (traps that caught nothing get 0s)
effort2 <- left_join(effort2, catch_total,
                     by = c("ID", "trap_type", "julian_day"))
count_cols <- c(size_colnames, "n_nosize")
effort2[count_cols][is.na(effort2[count_cols])] <- 0

# ---- measured or not, per trap ----
# Measured unless the effort data say it wasn't, or any of its crabs is
# missing a size. An unmeasured trap's crabs are all counted without size
# (any sizes it does have are set aside), since measurement is per trap.
n_sized <- rowSums(effort2[size_colnames])
mixed <- effort2$n_nosize > 0 & n_sized > 0
if (any(mixed)) {
  message(sum(mixed), " trap(s) have some crabs with sizes and some without; ",
          "all their crabs are counted as unmeasured.")
}
stated_yes <- !is.na(effort2$measured_stated) & effort2$measured_stated
if (any(stated_yes & effort2$n_nosize > 0)) {
  message(sum(stated_yes & effort2$n_nosize > 0), " trap(s) marked as measured ",
          "have crabs without sizes; they are counted as unmeasured.")
}
effort2$measured <- ifelse(is.na(effort2$measured_stated), TRUE,
                           effort2$measured_stated) & effort2$n_nosize == 0
unmeasured <- !effort2$measured
effort2$n_nosize[unmeasured] <- effort2$n_nosize[unmeasured] + n_sized[unmeasured]
effort2[unmeasured, size_colnames] <- 0

# global occasion axis: every biweek sampled in ANY year
n_occ <- length(biweek)
years <- sort(unique(effort2$year))
n_year <- length(years)

effort2$occ <- effort2$biweek 
effort2$yidx <- match(effort2$year, years)

stopifnot(all(effort2$occ >= 1), all(effort2$occ <= n_occ))

# D - fraction of year
D <- biweek / 365
D <- D - min(D)
stopifnot(length(D) == n_occ)

# which (t, y) pairs were actually sampled
pairs <- unique(effort2[, c("occ", "yidx")])
pairs <- pairs[order(pairs$yidx, pairs$occ), ]
occ_t <- as.integer(pairs$occ)
occ_y <- as.integer(pairs$yidx)
n_pair <- nrow(pairs)

# map every row of effort2 to its pair index
effort2$pair <- match(paste(effort2$occ, effort2$yidx),
                      paste(occ_t, occ_y))
stopifnot(!any(is.na(effort2$pair)))

# renumber traps within each pair
effort2 <- effort2 %>%
  arrange(pair) %>%
  mutate(trap_j = row_number(), .by = pair)

# get constants
totalo <- as.integer(tabulate(effort2$pair, nbins = n_pair))
ntrap  <- max(totalo)
nsizes <- length(size_colnames)

stopifnot(min(totalo) > 1, sum(totalo) == nrow(effort2))

# ---- trap-type indicators and soak days: [pair, trap] ----
make_index <- function(col) {
  out <- matrix(0, nrow = n_pair, ncol = ntrap)
  out[cbind(effort2$pair, effort2$trap_j)] <- effort2[[col]]
  out
}
m_index <- make_index("minnow")
f_index <- make_index("fukui")
s_index <- make_index("shrimp")

# soak days per trap (1 with one trap-day per effort row); empty slots
# (no trap) stay 1 and are never used
soak_days <- matrix(1, nrow = n_pair, ncol = ntrap)
soak_days[cbind(effort2$pair, effort2$trap_j)] <- effort2$soak

# ---- catch: [pair, trap, size] ----
C <- array(0, dim = c(n_pair, ntrap, nsizes),
           dimnames = list(NULL, NULL, size_colnames))
idx <- cbind(effort2$pair, effort2$trap_j)
for (k in seq_len(nsizes)) {
  C[cbind(idx, k)] <- effort2[[size_colnames[k]]]
}

# ---- measured status and unmeasured catch: [pair, trap] ----
meas_index <- matrix(1, nrow = n_pair, ncol = ntrap)
meas_index[idx] <- as.integer(effort2$measured)
C_nosize <- matrix(0, nrow = n_pair, ncol = ntrap)
C_nosize[idx] <- effort2$n_nosize

# ---- total catch: measured, by size (C_T); unmeasured, total (C_T_nosize)
C_T <- array(0L, dim = c(n_occ, n_year, nsizes),
             dimnames = list(NULL, years, size_colnames))
C_T_nosize <- matrix(0L, nrow = n_occ, ncol = n_year,
                     dimnames = list(NULL, years))

for (j in 1:n_pair) {
  C_T[occ_t[j], occ_y[j], ] <- apply(C[j, 1:totalo[j], , drop = FALSE], 3, sum)
  C_T_nosize[occ_t[j], occ_y[j]] <- sum(C_nosize[j, 1:totalo[j]])
}

if (any(unmeasured)) {
  message(sum(unmeasured), " of ", length(unmeasured), " traps were not measured (",
          sum(C_T_nosize), " crabs counted without sizes; ", sum(C_T),
          " crabs measured).")
}

# save model data
saveRDS(C, file.path(output_dir, "counts.rds"))
saveRDS(C_T, file.path(output_dir, "ncap.rds"))
saveRDS(m_index, file.path(output_dir, "m_index.rds"))
saveRDS(f_index, file.path(output_dir, "f_index.rds"))
saveRDS(s_index, file.path(output_dir, "s_index.rds"))
saveRDS(n_occ, file.path(output_dir, "n_occ.rds"))
saveRDS(n_year, file.path(output_dir, "n_year.rds"))
saveRDS(years, file.path(output_dir, "years.rds"))
saveRDS(n_pair, file.path(output_dir, "n_pair.rds"))
saveRDS(occ_t, file.path(output_dir, "occ_t.rds"))
saveRDS(occ_y, file.path(output_dir, "occ_y.rds"))
saveRDS(totalo, file.path(output_dir, "totalo.rds"))
saveRDS(D, file.path(output_dir, "D.rds"))
saveRDS(soak_days, file.path(output_dir, "soak_days.rds"))
saveRDS(y, file.path(output_dir, "x.rds"))
saveRDS(b, file.path(output_dir, "b.rds"))
# traps whose crabs were counted but not measured
saveRDS(meas_index, file.path(output_dir, "measured_index.rds"))
saveRDS(C_nosize, file.path(output_dir, "counts_nosize.rds"))
saveRDS(C_T_nosize, file.path(output_dir, "ncap_nosize.rds"))
