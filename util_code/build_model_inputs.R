# Reads the prepped model-data structures from `data_dir` (written by
# prep_model_data.R) and builds the nimble `constants`/`data`/`inits`
# arguments shared by both run_model.R (MCMC) and simulate_dynamics.R
# (posterior-predictive simulation), and picks which model code file to use. Keeping this in one place means both
# scripts build the exact same model from the exact same inputs.
# Groups the traps within each occasion (pair) j that have identical catch
# rates -- same trap type and soak time -- and summarizes their catches as
# C_hist[j, k, g, c], the number of traps in group g that caught c crabs of
# size class k. The models' grouped trap-level likelihood uses these in place
# of per-trap catches, which gives the same likelihood with far less work
# when there are many traps per occasion.
# Traps whose crabs were counted but not measured (meas_index 0) form their
# own groups; their catches (C_nosize, any size) are summarized as
# C_hist_nosize[j, g, c].
group_traps <- function(C, totalo, f_index, s_index, m_index, soak_days,
                        meas_index = NULL, C_nosize = NULL) {
  n_pair <- length(totalo)
  n_size <- dim(C)[3]
  if (is.null(meas_index)) meas_index <- matrix(1, n_pair, dim(C)[2])
  if (is.null(C_nosize)) C_nosize <- matrix(0, n_pair, dim(C)[2])
  keys <- lapply(seq_len(n_pair), function(j) {
    i <- seq_len(totalo[j])
    paste(f_index[j, i], s_index[j, i], m_index[j, i], soak_days[j, i],
          meas_index[j, i])
  })
  n_grp <- vapply(keys, function(key) length(unique(key)), integer(1))
  # every occasion gets the same number of groups, padded with empty groups
  # (no traps), and at least 2 so a single group isn't dropped to a vector
  # when the model is run uncompiled
  max_grp <- max(2, n_grp)
  max_count <- max(1, C, C_nosize)

  grp_n <- grp_f <- grp_s <- grp_m <- grp_soak <- grp_meas <-
    matrix(0, n_pair, max_grp)
  C_hist <- array(0, c(n_pair, n_size, max_grp, max_count))
  C_hist_nosize <- array(0, c(n_pair, max_grp, max_count))
  for (j in seq_len(n_pair)) {
    i <- seq_len(totalo[j])
    g <- match(keys[[j]], unique(keys[[j]]))
    first <- !duplicated(g)
    grp_n[j, 1:n_grp[j]] <- tabulate(g, n_grp[j])
    grp_f[j, g[first]] <- f_index[j, i[first]]
    grp_s[j, g[first]] <- s_index[j, i[first]]
    grp_m[j, g[first]] <- m_index[j, i[first]]
    grp_soak[j, g[first]] <- soak_days[j, i[first]]
    grp_meas[j, g[first]] <- meas_index[j, i[first]]
    for (k in seq_len(n_size)) {
      catch <- C[j, i, k]
      for (r in which(catch > 0)) {
        C_hist[j, k, g[r], catch[r]] <- C_hist[j, k, g[r], catch[r]] + 1
      }
    }
    catch <- C_nosize[j, i]
    for (r in which(catch > 0)) {
      C_hist_nosize[j, g[r], catch[r]] <- C_hist_nosize[j, g[r], catch[r]] + 1
    }
  }

  list(max_grp = max_grp, grp_n = grp_n, grp_f = grp_f, grp_s = grp_s,
       grp_m = grp_m, grp_soak = grp_soak, grp_meas = grp_meas,
       C_hist = C_hist, C_hist_nosize = C_hist_nosize,
       max_count = max_count)
}

build_model_inputs <- function(data_dir) {
  # data not recorded trap by trap, prepared by prep_model_data_agg.R:
  # effort is trap-days per trap type and biweek, and catch is per biweek
  # split by trap type; fit with the "_agg" model versions
  aggregated <- file.exists(file.path(data_dir, "aggregated.rds"))
  C_T <- readRDS(file.path(data_dir, "ncap.rds"))

  n_occ <- readRDS(file.path(data_dir, "n_occ.rds"))
  n_year <- readRDS(file.path(data_dir, "n_year.rds"))
  n_pair <- readRDS(file.path(data_dir, "n_pair.rds"))
  occ_t <- readRDS(file.path(data_dir, "occ_t.rds"))
  occ_y <- readRDS(file.path(data_dir, "occ_y.rds"))
  D <- readRDS(file.path(data_dir, "D.rds"))
  b <- readRDS(file.path(data_dir, "b.rds"))
  x <- readRDS(file.path(data_dir, "x.rds"))

  # data structures to introduce recruits into the model at t = 2 and t = 6
  recruit_intro1 <- recruit_intro2 <- rep(0, length(D))
  recruit_intro1[2] <- 1
  recruit_intro2[6] <- 1

  if (aggregated) {
    # trap-days [biweek, type] and catch by type [biweek, type, size];
    # types are Fukui, minnow, shrimp
    trap_days <- readRDS(file.path(data_dir, "trap_days.rds"))
    C_by_type <- readRDS(file.path(data_dir, "ncap_by_type.rds"))
    # one group of traps per type, given as trap-days with a soak time of 1
    # (a trap's catch rate is proportional to its soak time); a type that
    # wasn't set has 0 trap-days and contributes nothing
    type_matrix <- function(v) matrix(v, n_pair, 3, byrow = TRUE)
    grp <- list(max_grp = 3, grp_n = unname(trap_days),
                grp_f = type_matrix(c(1, 0, 0)),
                grp_m = type_matrix(c(0, 1, 0)),
                grp_s = type_matrix(c(0, 0, 1)),
                grp_soak = type_matrix(1))
    # trap-days per biweek, used in place of the number of traps below
    totalo <- rowSums(trap_days)

    # crabs counted but not measured (a subsample of the catch measured):
    # totals [occasion, year] and by type [biweek, type] (absent for data
    # prepared before this existed, which had every crab measured)
    nosize_path <- file.path(data_dir, "ncap_nosize.rds")
    C_T_nosize <- if (file.exists(nosize_path)) readRDS(nosize_path) else
      matrix(0L, n_occ, n_year)
    C_type_nosize <- if (file.exists(nosize_path)) {
      readRDS(file.path(data_dir, "ncap_nosize_by_type.rds"))
    } else matrix(0L, n_pair, 3)
    has_unmeasured <- sum(C_T_nosize) > 0
  } else {
    C <- readRDS(file.path(data_dir, "counts.rds"))
    totalo <- readRDS(file.path(data_dir, "totalo.rds"))
    soak_days <- readRDS(file.path(data_dir, "soak_days.rds"))
    m_index <- readRDS(file.path(data_dir, "m_index.rds"))
    f_index <- readRDS(file.path(data_dir, "f_index.rds"))
    s_index <- readRDS(file.path(data_dir, "s_index.rds"))

    # traps whose crabs were counted but not measured (written by
    # prep_model_data.R; absent for data prepared before this existed, which
    # had every trap measured)
    read_optional <- function(name, default) {
      path <- file.path(data_dir, name)
      if (file.exists(path)) readRDS(path) else default
    }
    meas_index <- read_optional("measured_index.rds", matrix(1, n_pair, dim(C)[2]))
    C_nosize <- read_optional("counts_nosize.rds", matrix(0, n_pair, dim(C)[2]))
    C_T_nosize <- read_optional("ncap_nosize.rds", matrix(0L, n_occ, n_year))
    # only real traps count (rows are padded to the largest occasion)
    real_trap <- outer(seq_len(n_pair), seq_len(dim(C)[2]),
                       function(j, i) i <= totalo[j])
    has_unmeasured <- any(meas_index[real_trap] == 0)

    grp <- group_traps(C, totalo, f_index, s_index, m_index, soak_days,
                       meas_index, C_nosize)
  }

  constants <- list(
    n_year = n_year,
    n_occ = n_occ,
    n_pair = n_pair,
    occ_t = occ_t,
    occ_y = occ_y,
    n_size = length(x),
    upper = b[2:length(b)],
    lower = b[1:length(x)],
    max_grp = grp$max_grp,
    grp_n = grp$grp_n,
    grp_f = grp$grp_f,
    grp_s = grp$grp_s,
    grp_m = grp$grp_m,
    grp_soak = grp$grp_soak,
    x = x,
    D = D,
    recruit_intro1 = recruit_intro1,
    recruit_intro2 = recruit_intro2,
    pi = pi
  )

  # the one-year model has no year dimension (occasion x size)
  data <- list(C_T = if (n_year > 1) C_T else C_T[, 1, ])

  if (aggregated) {
    # biweeks with any catch (type_pair; biweeks without catch have nothing
    # to split across trap types), and their catch by type
    # (C_type[u, type, size]). Padded with an unused 0, see start_idx below
    type_pair <- which(apply(C_by_type, 1, sum) > 0)
    constants$n_type_pair <- length(type_pair)
    constants$type_pair <- c(type_pair, 0L)
    if (length(type_pair) > 0) {
      data$C_type <- unname(C_by_type[type_pair, , , drop = FALSE])
    }
  } else {
    # trap-level catches: traps in each group that caught each count
    constants$max_count <- grp$max_count
    data$C_hist <- grp$C_hist
  }

  # crude capture probability from the fixed selectivity parameters, used
  # only to seed reasonable initial abundances (not part of the model itself)
  haz_one <- function(xx) {
    0.0001784 / (1 + exp(-0.4977 * (xx - 35.34))) +      # fukui
      0.003937  / (1 + exp(-0.3437 * (xx - 46.41))) +      # shrimp
      0.0003912 * exp(-(xx - 45.12) ^ 2 / (2 * 6.449 ^ 2)) # minnow
  }
  traps_per_year <- tapply(totalo, occ_y, sum)
  p_year <- sapply(traps_per_year, function(nt) 1 - exp(-nt * haz_one(x)))
  catch_year <- apply(C_T, c(2, 3), sum)
  # crabs counted without sizes are assumed to have the measured crabs' size
  # mix (only for these starting values)
  if (has_unmeasured) {
    measured_year <- rowSums(catch_year)
    nosize_year <- colSums(C_T_nosize)
    catch_year <- catch_year * (measured_year + nosize_year) / pmax(measured_year, 1)
  }
  # the capture probability is floored at 0.01 so that a few crabs in size
  # classes the traps almost never catch (e.g. 3 crabs under 10 mm) can't
  # push the starting abundance to millions; the result is capped below the
  # abundance priors' upper bound (lambda_max, 1,000,000 in the model code)
  # so the starting values are always possible under the priors
  lambda_max <- 1e6
  lambda_floor <- sapply(seq_len(n_year), function(yy) {
    needed <- catch_year[yy, ] / pmax(p_year[, yy], 0.01)
    min(sum(needed, na.rm = TRUE) * 3, 0.5 * lambda_max)
  })

  # Which model to fit:
  # - one year of data: model_code_oneyear.R
  # - multiple years including at least two consecutive years:
  #   model_code_multiyear.R, which links consecutive years through
  #   overwinter mortality and shares a hyperprior on recruit abundance
  # - multiple years with no two consecutive (e.g. 2011, 2013, 2015):
  #   nothing can inform overwinter mortality, so each year is fit as in the
  #   one-year model (model_code_independentyears.R)
  years <- readRDS(file.path(data_dir, "years.rds"))
  consecutive <- diff(years) == 1
  model_type <- if (n_year == 1) {
    "oneyear"
  } else if (any(consecutive)) {
    "multiyear"
  } else {
    "independent"
  }
  multiyear <- model_type == "multiyear"
  model_code_path <- switch(model_type,
    oneyear = "util_code/model_code_oneyear.R",
    multiyear = "util_code/model_code_multiyear.R",
    independent = "util_code/model_code_independentyears.R")

  # data not recorded trap by trap: each model type has an "_agg" version
  # (e.g. model_code_multiyear_agg.R)
  if (aggregated) model_code_path <- sub("\\.R$", "_agg.R", model_code_path)

  # Some traps' crabs counted but not measured: each model type has a
  # "_subset" version that uses those catches (e.g.
  # model_code_multiyear_subset.R)
  # (model_code_multiyear_agg_subset.R etc. for aggregated data)
  if (has_unmeasured) {
    model_code_path <- sub("\\.R$", "_subset.R", model_code_path)
    if (!file.exists(model_code_path)) {
      stop("Data where only some crabs were measured can't be fit yet with ",
           "aggregated data from ", if (n_year == 1) "a single year" else
           "years with no two consecutive", ".")
    }
    if (aggregated) {
      # a fraction of each type's catch was measured: split its trap-days
      # into measured and unmeasured effort in that proportion (see
      # model_code_multiyear_agg_subset.R). Types with no catch count as
      # measured.
      n_meas_type <- apply(C_by_type, c(1, 2), sum)
      n_all_type <- n_meas_type + C_type_nosize
      frac_meas <- ifelse(n_all_type > 0, n_meas_type / pmax(n_all_type, 1), 1)
      grp_n_meas <- unname(trap_days * frac_meas)
    } else {
      grp_n_meas <- grp$grp_n * grp$grp_meas
    }
    constants$grp_n_meas <- grp_n_meas
    constants$grp_n_nosize <- grp$grp_n - grp_n_meas

    # occasions with any unmeasured catch, whose sizes (C_U) are estimated;
    # C_U is 0 everywhere else (padded with an unused 0, see below)
    u_pair <- which(C_T_nosize[cbind(occ_t, occ_y)] > 0)
    constants$n_u <- length(u_pair)
    constants$u_pair <- c(u_pair, 0L)

    C_U <- array(0, dim(C_T))
    for (j in u_pair) C_U[occ_t[j], occ_y[j], ] <- NA
    data$C_U <- C_U
    data$C_T_nosize <- C_T_nosize
    if (aggregated) {
      # measured catch by type only on biweeks with any measured catch
      # (type_pair, set above); unmeasured totals by type on u_pair
      if (length(u_pair) > 0) {
        data$C_type_nosize <- unname(C_type_nosize[u_pair, , drop = FALSE])
      }
    } else {
      data$C_hist_nosize <- grp$C_hist_nosize
    }
    if (length(u_pair) > 0) data$removal_ok <- rep(1, length(u_pair))

    # starting sizes for the unmeasured catch: split each occasion's total
    # in proportion to that occasion's measured catch (or the year's, or all
    # years', when it has none), rounding so the parts add up exactly
    allocate <- function(total, weights) {
      if (sum(weights) <= 0) weights <- rep(1, length(weights))
      raw <- total * weights / sum(weights)
      out <- floor(raw)
      extra <- total - sum(out)
      if (extra > 0) {
        top <- order(raw - out, decreasing = TRUE)[seq_len(extra)]
        out[top] <- out[top] + 1
      }
      out
    }
    # 0 (the data value) everywhere else, so the starting values never put
    # missing values into C_U's known zeros
    C_U_init <- array(0, dim(C_T))
    for (j in u_pair) {
      t <- occ_t[j]; yy <- occ_y[j]
      weights <- C_T[t, yy, ]
      if (sum(weights) == 0) weights <- colSums(C_T[, yy, , drop = TRUE])
      if (sum(weights) == 0) weights <- apply(C_T, 3, sum)
      C_U_init[t, yy, ] <- allocate(C_T_nosize[t, yy], weights)
    }

    # the one-year model has no year dimension (occasion x size, and
    # occasion for the unmeasured totals)
    if (model_type == "oneyear") {
      data$C_U <- data$C_U[, 1, ]
      data$C_T_nosize <- data$C_T_nosize[, 1]
      C_U_init <- C_U_init[, 1, ]
    }
  }

  # traps whose crabs are counted by size on each occasion (for observed
  # catch per trap by size): all traps, or only the measured ones (or
  # trap-days, for aggregated data)
  size_traps <- if (has_unmeasured) rowSums(constants$grp_n_meas) else totalo

  # the multi-year model projects adults from one year into the next
  # through an overwinter growth kernel with no natural mortality applied
  # (overwinter mortality is modelled separately), so needs a vector of ones
  if (multiyear) constants$ones <- rep(1, length(x))

  # gaps between years: each run of consecutive years ("block") starts with
  # estimated adults (start_idx), years that directly follow an observed
  # year are projected from its overwinter survivors (link_idx), and only
  # winters followed by an observed year, plus the winter after the last
  # year, are modelled (winter_year). Indices are positions in `years`.
  if (multiyear) {
    start_idx <- c(1L, which(!consecutive) + 1L)
    link_idx <- which(consecutive) + 1L
    winter_year <- sort(unique(c(link_idx - 1L, n_year)))
    # index vectors are padded with an unused 0: nimble treats a length-1
    # constant as a scalar, which breaks indexing like start_idx[k]; the
    # n_* counts keep loops to the real entries
    constants$n_start <- length(start_idx)
    constants$start_idx <- c(start_idx, 0L)
    constants$n_link <- length(link_idx)
    constants$link_idx <- c(link_idx, 0L)
    constants$n_winter <- length(winter_year)
    constants$winter_year <- c(winter_year, 0L)
  }

  # sd of the year-to-year deviation in overwinter mortality (log scale),
  # fixed for the multi-year model. Estimating it from few winters can give
  # values that let a rare winter kill almost every crab; 0.3 keeps rare
  # harsh winters survivable at sites with a harsh typical winter
  if (multiyear) constants$sigma_o <- 0.3

  inits <- function() {
    out <- list(
      prop_1 = 0.1,
      h_M_max = 0.0003912,
      h_F_max = 0.0001784,
      h_S_max = 0.003937,
      # first-year adult size distribution, started at the values that
      # were previously fixed in the models
      log_mu_A = 4.018, sigma_A = 0.378,
      lambda_A = pmax(lambda_floor, 1000),
      lambda_R = pmax(lambda_floor, 1000)
    )
    if (multiyear) {
      out$mu_lambda <- mean(out$lambda_R)
      # kept inside its prior, dunif(0, 13.8)
      out$log_sigma_lambda <- min(log(max(sd(out$lambda_R), 1000)), 13)
      # adults are only estimated in the first year of each block of
      # consecutive years; later years are projected through overwinter
      # survival
      out$lambda_A <- out$lambda_A[start_idx]
      # each block's starting adults have their own size distribution
      out$log_mu_A <- rep(out$log_mu_A, length(start_idx))
      out$sigma_A <- rep(out$sigma_A, length(start_idx))
      out$mu_eps <- -2
      out$z_y <- rep(0, n_year)
      out$b_o <- 1
    }
    if (has_unmeasured) out$C_U <- C_U_init
    if (model_type == "independent") {
      # every year has its own parameters, except recruitment timing
      # (prop_1), which is shared
      for (nm in c("h_M_max", "h_F_max", "h_S_max", "log_mu_A",
                   "sigma_A")) {
        out[[nm]] <- rep(out[[nm]], n_year)
      }
    }
    out
  }

  list(
    constants = constants,
    data = data,
    inits = inits,
    multiyear = multiyear,
    model_type = model_type,
    model_code_path = model_code_path,
    has_unmeasured = has_unmeasured,
    aggregated = aggregated,
    n_year = n_year,
    n_occ = n_occ,
    n_pair = n_pair,
    occ_t = occ_t,
    occ_y = occ_y,
    totalo = totalo,
    size_traps = size_traps,
    x = x,
    lambda_floor = lambda_floor
  )
}
