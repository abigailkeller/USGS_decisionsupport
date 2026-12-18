library(nimble)

# Model for multiple years with no two consecutive years (as in
# model_code_independentyears.R) for catch and effort data that aren't recorded
# trap by trap, where only a subsample of each date's catch was measured (no
# carapace width for the rest). Identical to model_code_independentyears_agg.R
# except for the observation model and the removals, which are as in
# model_code_multiyear_agg_subset.R:
#   - if the measured crabs are a random sample of the catch with respect to
#     size, measuring a fraction pi of a trap type's catch is, in
#     expectation, the same as measuring every crab from a fraction pi of its
#     trap-days. So each type's trap-days in each biweek are split into
#     measured (grp_n_meas = trap-days x pi) and unmeasured
#     (grp_n_nosize = trap-days x (1 - pi)) effort, with pi the measured
#     share of that type's catch in that biweek. The two compete for the same
#     crabs
#   - measured catches are modelled by size and trap type as before (C_T,
#     C_type), from the measured effort
#   - unmeasured catches are known only as totals per trap type
#     (C_T_nosize, C_type_nosize); their sizes (C_U) are estimated, and they
#     are removed from the population along with the measured catches
# With every crab measured this gives the same likelihood as
# model_code_independentyears_agg.R.

# Write model code
model_code <- nimbleCode({
  
  # ---- survival and kernel per occasion ----
  for (t in 1:(n_occ - 1)) {
    S[t, 1:n_size] <- survival(alpha, beta, x[1:n_size], D[t], D[t + 1])
    K[t, 1:n_size, 1:n_size] <- get_kernel(xinf, gk, sigma_G, A, ds,
                                           D[t], D[t + 1], n_size, pi,
                                           x[1:n_size], lower[1:n_size],
                                           upper[1:n_size],
                                           S[t, 1:n_size])
  }
  
  # recruitment timing: share of each year's recruits entering in the first
  # pulse, shared by all years
  prop_1 ~ dbeta(1, 1)

  # ---- population dynamics, each year on its own ----
  for (y in 1:n_year) {
    N[1, y, 1:n_size] <- get_init_adult(log_mu_A[y], sigma_A[y],
                                        lower[1:n_size], upper[1:n_size],
                                        lambda_A[y])
    
    for (t in 1:(n_occ - 1)) {
      # removals: measured crabs (C_T) and unmeasured crabs (C_U, whose
      # sizes are estimated); both are 0 on biweeks that weren't sampled
      N[t + 1, y, 1:n_size] <- K[t, 1:n_size, 1:n_size] %*%
        (N[t, y, 1:n_size] - C_T[t, y, 1:n_size] - C_U[t, y, 1:n_size]) +
        recruit_intro1[t] * R_1[y, 1:n_size] +
        recruit_intro2[t] * R_2[y, 1:n_size]
    }
    
    ## size distribution of recruits
    R[y, 1:n_size] <- get_init_recruits(mu_R, sigma_R, lower[1:n_size],
                                        upper[1:n_size],
                                        lambda_R[y], 
                                        n_size)
    
    # spread recruits between pulses
    R_1[y, 1:n_size] <- prop_1 * R[y, 1:n_size]
    R_2[y, 1:n_size] <- (1 - prop_1) * R[y, 1:n_size]
    
    ## annual abundance of recruits and adults
    lambda_R[y] ~ dunif(0, 1000000)
    lambda_A[y] ~ dunif(0, 1000000)
    
    # adult size at the start of the season (lognormal mean and sd)
    # (estimated; priors from the earlier IPM fit)
    log_mu_A[y] ~ dunif(3.25, 4.5)
    sigma_A[y] ~ dunif(0.1, 1)
    
    # maximum catch rates (minnow, fukui, shrimp)
    h_M_max[y] ~ T(dnorm(0.0003912, sd = 0.0000617), 0, )
    h_F_max[y] ~ T(dnorm(0.0001784, sd = 0.000015), 0, )
    h_S_max[y] ~ T(dnorm(0.003937, sd = 0.0004), 0, )
  }

  # project to new year with seasonal growth
  S_overwinter[1:n_size] <- survival(alpha, beta, x[1:n_size], D[n_occ], 1)
  K_overwinter[1:n_size, 1:n_size] <- get_kernel(xinf, gk, sigma_G, A, ds,
                                                 D[n_occ], 1,
                                                 n_size, pi, x[1:n_size],
                                                 lower[1:n_size], upper[1:n_size],
                                                 S_overwinter[1:n_size])

  # get starting abundance for optimization: the last year's survivors
  N_optim[1:n_size] <- K_overwinter[1:n_size, 1:n_size] %*% 
      N[n_occ, n_year, 1:n_size]
  
  
  #####################
  #####################
  # Observation model #
  #####################
  #####################
  
  # ---- observation model: one loop over sampled (t, y) pairs ----
  # each biweek's effort is given per group of traps with the same type and
  # soak time (grp_*), split into measured effort (grp_n_meas) and
  # unmeasured effort (grp_n_nosize); see the top of this file. Every biweek
  # has max_grp groups; unused groups have no traps and contribute nothing
  for (j in 1:n_pair) {
    
    hazard[j, 1:max_grp, 1:n_size] <- calc_hazard(
      max_grp, n_size, h_F_max[occ_y[j]], h_F_k, h_F_0, h_S_max[occ_y[j]],
      h_S_k, h_S_0, h_M_max[occ_y[j]], h_M_A, h_M_sigma, grp_f[j, 1:max_grp],
      grp_s[j, 1:max_grp], grp_m[j, 1:max_grp],
      grp_soak[j, 1:max_grp], x[1:n_size])
    
    # probability that a crab of each size is caught and measured (row 1)
    # or caught and not measured (row 2): competing risks, so the two share
    # the overall capture probability 1 - exp(-total hazard)
    p_split[j, 1:2, 1:n_size] <- calc_prob_split(
      max_grp, n_size, hazard[j, 1:max_grp, 1:n_size],
      grp_n_meas[j, 1:max_grp], grp_n_nosize[j, 1:max_grp])
    
    # measured catch of each size over all trap types
    for (k in 1:n_size) {
      C_T[occ_t[j], occ_y[j], k] ~ dbinom(
        size = round(N[occ_t[j], occ_y[j], k]), prob = p_split[j, 1, k])
    }

    # expected unmeasured catch of each size
    mu_U[j, 1:n_size] <- N[occ_t[j], occ_y[j], 1:n_size] * p_split[j, 2, 1:n_size]

    # total unmeasured catch: a sum over sizes of (approximately) Poisson
    # catches is Poisson
    C_T_nosize[occ_t[j], occ_y[j]] ~ dpois(sum(mu_U[j, 1:n_size]))
  }

  # measured catch by trap type, on every biweek with any measured catch
  # (type_pair): how the measured catch of each size splits across Fukui,
  # minnow and shrimp traps (C_type[u, type, size]; its sum over types is C_T)
  if (n_type_pair > 0) {
    for (u in 1:n_type_pair) {
      # each type's share of the measured catch rate
      type_share[u, 1:3, 1:n_size] <- calc_type_share(
        max_grp, n_size, hazard[type_pair[u], 1:max_grp, 1:n_size],
        grp_n_meas[type_pair[u], 1:max_grp], grp_f[type_pair[u], 1:max_grp],
        grp_m[type_pair[u], 1:max_grp], grp_s[type_pair[u], 1:max_grp])

      for (k in 1:n_size) {
        C_type[u, 1:3, k] ~ ddirchmulti_types(
          alpha = type_share[u, 1:3, k] * n_p_dir,
          size = C_T[occ_t[type_pair[u]], occ_y[type_pair[u]], k])
      }
    }
  }

  # unmeasured catch, on the biweeks with any (u_pair)
  if (n_u > 0) {
    for (u in 1:n_u) {
      # how the unmeasured total splits across trap types
      # (C_type_nosize[u, type]): each type's share of the expected
      # unmeasured catch, over the expected size mix of that catch
      type_share_nosize[u, 1:3] <- calc_type_share_nosize(
        max_grp, n_size, hazard[u_pair[u], 1:max_grp, 1:n_size],
        grp_n_nosize[u_pair[u], 1:max_grp], grp_f[u_pair[u], 1:max_grp],
        grp_m[u_pair[u], 1:max_grp], grp_s[u_pair[u], 1:max_grp],
        mu_U[u_pair[u], 1:n_size])

      C_type_nosize[u, 1:3] ~ ddirchmulti_types(
        alpha = type_share_nosize[u, 1:3] * n_p_dir,
        size = C_T_nosize[occ_t[u_pair[u]], occ_y[u_pair[u]]])

      # sizes of the unmeasured catch. Given the total, Poisson catches by
      # size are multinomial with probabilities proportional to their
      # expected values. C_U is 0 on every other biweek (supplied as data).
      w_U[u, 1:n_size] <- (mu_U[u_pair[u], 1:n_size] + 1e-10) /
        sum(mu_U[u_pair[u], 1:n_size] + 1e-10)

      C_U[occ_t[u_pair[u]], occ_y[u_pair[u]], 1:n_size] ~ dmulti(
        prob = w_U[u, 1:n_size],
        size = C_T_nosize[occ_t[u_pair[u]], occ_y[u_pair[u]]])

      # the crabs removed can't outnumber the crabs present
      removal_ok[u] ~ dconstraint(
        min(N[occ_t[u_pair[u]], occ_y[u_pair[u]], 1:n_size] -
              C_T[occ_t[u_pair[u]], occ_y[u_pair[u]], 1:n_size] -
              C_U[occ_t[u_pair[u]], occ_y[u_pair[u]], 1:n_size]) >= 0)
    }
  }
  ##################
  # Fixed constants #
  ##################
  
  ##
  # growth model
  ##
  
  # growth rate
  gk <- 1.209
  # amplitude of growth oscillations
  A <- 1.538
  # inflection point of growth oscillations
  ds <- 0.2437
  # asymptotic size
  xinf <- 80.5
  # growth error
  sigma_G <- 2.818
  
  ##
  # size selectivity shapes
  ##
  
  # minnow max. size of capture
  h_M_A <- 45.12
  # minnow sigma of gaussian size selectivity curve
  h_M_sigma <- 6.449
  # fukui k of logistic size selectivity curve
  h_F_k <- 0.4977
  # fukui midpoint of logistic size selectivity curve
  h_F_0 <- 35.34
  # shrimp k of logistic size selectivity curve
  h_S_k <- 0.3437
  # shrimp midpoint of logistic size selectivity curve
  h_S_0 <- 46.41
  
  ##
  # IPM - natural mortality
  ##
  
  # size-independent natural mortality, shared across all years
  beta <- 0.00178
  # size-dependent natural mortality, shared across all years
  alpha <- 9.498
  
  ##
  # observation process
  ##
  
  # dirichlet multinomial (overdispersion in count data)
  ro_dir <- 0.03818
  n_p_dir <- (1 - ro_dir) / ro_dir
  
  ##
  # recruit size
  ##
  
  # initial recruit size (mean and sd)
  mu_R <- 0.2156
  sigma_R <- 10.74
  
  
})

# Dirichlet-multinomial split of a catch across trap types (Fukui, minnow,
# shrimp). A type with alpha 0 wasn't set: it can't have caught anything,
# and it's left out of the calculation (lgamma(0) is infinite)
ddirchmulti_types <- nimbleFunction (
  run = function(x = double(1), alpha = double(1), size = double(0),
                 log = integer(0, default = 0)) {
    returnType(double(0))
    # no catch: nothing to split
    if (size == 0) {
      if (log) return(0)
      else return(1)
    }
    sum_alpha <- 0
    logProb <- lgamma(size + 1)
    for (i in 1:length(alpha)) {
      if (alpha[i] > 0) {
        sum_alpha <- sum_alpha + alpha[i]
        logProb <- logProb + lgamma(alpha[i] + x[i]) - lgamma(alpha[i]) -
          lgamma(x[i] + 1)
      } else if (x[i] > 0) {
        # catch in a trap type that wasn't set
        if (log) return(-Inf)
        else return(0)
      }
    }
    logProb <- logProb + lgamma(sum_alpha) - lgamma(sum_alpha + size)
    if (log) return(logProb)
    else return(exp(logProb))
  })
rdirchmulti_types <- nimbleFunction (
  run = function(n = integer(0), alpha = double(1), size = double(0)) {
    returnType(double(1))
    if (n != 1) print("rdirchmulti_types only allows n = 1; using n = 1.")
    out <- numeric(length(alpha))
    if (size == 0) return(out)
    a <- alpha
    for (i in 1:length(alpha)) {
      if (a[i] <= 0) a[i] <- 1e-12
    }
    p <- rdirch(1, a)
    return(rmulti(1, size = size, prob = p))
  })

# each trap type's share (rows: Fukui, minnow, shrimp) of a biweek's total
# catch rate for each size; n_traps[g] traps share hazard[g, ], and each
# group is one trap type (grp_f / grp_m / grp_s)
calc_type_share <- nimbleFunction(
  run = function(n_grp = double(0), n_size = double(0), hazard = double(2),
                 n_traps = double(1), is_f = double(1), is_m = double(1),
                 is_s = double(1)) {
    returnType(double(2))
    out <- matrix(0, nrow = 3, ncol = n_size)
    for (k in 1:n_size) {
      h_f <- sum(n_traps[1:n_grp] * is_f[1:n_grp] * hazard[1:n_grp, k])
      h_m <- sum(n_traps[1:n_grp] * is_m[1:n_grp] * hazard[1:n_grp, k])
      h_s <- sum(n_traps[1:n_grp] * is_s[1:n_grp] * hazard[1:n_grp, k])
      tot <- h_f + h_m + h_s
      if (tot > 0) {
        out[1, k] <- h_f / tot
        out[2, k] <- h_m / tot
        out[3, k] <- h_s / tot
      }
    }
    return(out)
  }
)

# probability that a crab of each size is caught in a measured trap (row 1)
# or an unmeasured trap (row 2). Measured and unmeasured traps compete for
# the same crabs: the overall capture probability is 1 - exp(-H), with H the
# total hazard, and it is split in proportion to each kind's share of H.
calc_prob_split <- nimbleFunction(
  run = function(n_grp = double(0), n_size = double(0), hazard = double(2),
                 n_meas = double(1), n_nosize = double(1)) {
    returnType(double(2))
    out <- array(init = FALSE, dim = c(2, n_size))
    for (k in 1:n_size) {
      h_meas <- sum(n_meas[1:n_grp] * hazard[1:n_grp, k])
      h_nosize <- sum(n_nosize[1:n_grp] * hazard[1:n_grp, k])
      h_tot <- h_meas + h_nosize
      if (h_tot > 0) {
        p_any <- 1 - exp(-h_tot)
        out[1, k] <- p_any * h_meas / h_tot
        out[2, k] <- p_any * h_nosize / h_tot
      } else {
        out[1, k] <- 0
        out[2, k] <- 0
      }
    }
    return(out)
  }
)


# each trap type's share (Fukui, minnow, shrimp) of a biweek's expected
# unmeasured catch: mu[k] is the expected unmeasured catch of size k, split
# across types in proportion to each type's unmeasured catch rate. Each
# group is one trap type (is_f / is_m / is_s)
calc_type_share_nosize <- nimbleFunction(
  run = function(n_grp = double(0), n_size = double(0), hazard = double(2),
                 n_nosize = double(1), is_f = double(1), is_m = double(1),
                 is_s = double(1), mu = double(1)) {
    returnType(double(1))
    out <- rep(0, 3)
    mu_tot <- sum(mu[1:n_size])
    if (mu_tot <= 0) return(out)
    for (k in 1:n_size) {
      h_f <- sum(n_nosize[1:n_grp] * is_f[1:n_grp] * hazard[1:n_grp, k])
      h_m <- sum(n_nosize[1:n_grp] * is_m[1:n_grp] * hazard[1:n_grp, k])
      h_s <- sum(n_nosize[1:n_grp] * is_s[1:n_grp] * hazard[1:n_grp, k])
      tot <- h_f + h_m + h_s
      if (tot > 0) {
        out[1] <- out[1] + (mu[k] / mu_tot) * h_f / tot
        out[2] <- out[2] + (mu[k] / mu_tot) * h_m / tot
        out[3] <- out[3] + (mu[k] / mu_tot) * h_s / tot
      }
    }
    return(out)
  }
)

# size selective hazard rate of trap type minnow - bell-shaped curve
size_sel_norm <- nimbleFunction (
  # input and output types
  run = function(pmax = double(0), xmax = double(0), sigma = double(0),
                 x = double(1))
  {
    returnType(double(1))
    
    vector <- pmax * exp(-(x - xmax) ^ 2 / (2 * sigma ^ 2))
    
    return(vector)
  }
)

# size selective hazard rate of trap type fukui and shrimp - logistic
size_sel_log <- nimbleFunction (
  #input and output types
  run = function(pmax = double(0), k = double(0), midpoint = double(0),
                 x = double(1))
  {
    returnType(double(1))
    
    vector <- pmax / (1 + exp(-k * (x - midpoint)))
    
    return(vector)
  }
)


# calculate trap hazard rate of obs j, based on trap type and soak days
calc_hazard <- nimbleFunction (
  #input and output types
  run = function(nobs = double(0), n_size = double(0), h_F_max = double(0),
                 h_F_k = double(0), h_F_0 = double(0),
                 h_S_max = double(0), h_S_k = double(0),
                 h_S_0 = double(0), h_M_max = double(0),
                 h_M_A = double(0), h_M_sigma = double(0),
                 obs_ref_f = double(1), obs_ref_s = double(1),
                 obs_ref_m = double(1), soak_days = double(1),
                 x = double(1))
  {
    returnType(double(2))
    
    # create empty array
    array <- array(init = FALSE, dim = c(nobs, n_size))
    # loop through observations
    for (j in 1:nobs) {
      # P(capture)
      array[j, 1:n_size] <- size_sel_log(pmax = h_F_max, k = h_F_k,
                                         midpoint = h_F_0, x = x) *
        obs_ref_f[j] * soak_days[j] +
        size_sel_log(pmax = h_S_max, k = h_S_k, midpoint = h_S_0, x = x) *
        obs_ref_s[j] * soak_days[j] +
        size_sel_norm(pmax = h_M_max, xmax = h_M_A, 
                      sigma = h_M_sigma, x = x) *
        obs_ref_m[j] * soak_days[j]
    }
    
    return(array)
  }
)

# calculate total capture probability
calc_prob <- nimbleFunction (
  #input and output types
  run = function(nobs = double(0), n_size = double(0), hazard = double(2))
  {
    returnType(double(1))
    
    # create empty array
    p <- rep(NA, n_size)
    
    # loop through sizes
    for (k in 1:n_size) {
      tot <- sum(hazard[1:nobs, k])
      # 1 - exp(-P(captured at all))
      p[k] <- 1 - exp(-tot)
    }
    return(p)
  }
)

# calculate total capture probability; n_traps[g] traps share hazard[g, ]
calc_prob_grouped <- nimbleFunction (
  run = function(n_grp = double(0), n_size = double(0), hazard = double(2),
                 n_traps = double(1))
  {
    returnType(double(1))
    
    # create empty array
    p <- rep(NA, n_size)
    
    # loop through sizes
    for (k in 1:n_size) {
      tot <- sum(n_traps[1:n_grp] * hazard[1:n_grp, k])
      # 1 - exp(-P(captured at all))
      p[k] <- 1 - exp(-tot)
    }
    return(p)
  }
)

# function for seasonal growth kernel -- biweekly time step
get_kernel <- nimbleFunction (
  # input and output types
  run = function(xinf = double(0), k = double(0),
                 sigma_G = double(0), A = double(0),
                 ds = double(0), t1 = double(0), t2 = double(0),
                 n_size = double(0), pi = double(0), x = double(1),
                 lower = double(1), upper = double(1), S = double(1))
  {
    returnType(double(2))
    
    # create empty array
    array <- matrix(NA, ncol = n_size, nrow = n_size)
    
    if(!is.na(t2) & t2 == 0) {
      array <- diag(n_size)
    } else {
      # season adjusted params
      S_t <- (A * k / (2 * pi)) * sin(2 * pi * (t2 - ds))
      S_t0 <- (A * k / (2 * pi)) * sin(2 * pi * (t1 - ds))
      
      # p(y"|y)
      for (i in 1:n_size) {
        increment <- (xinf - x[i]) *
          (1 - exp(-k * (t2 - t1) - S_t + S_t0))
        mean <- x[i] + increment
        array[1:n_size, i] <- (pnorm(upper, mean, sd = sigma_G) -
                                 pnorm(lower, mean, sd = sigma_G))
      }
      
      # normalize and apply natural mortality
      for (i in 1:n_size) {
        array[, i] <- array[, i] / sum(array[, i]) * S
      }
    }
    return(array)
  }
)

# initial size distribution of adults - year 1
get_init_adult <- nimbleFunction (
  
  run = function(log_mu_A = double(0), sigma_A = double(0),
                 lower = double(1), upper = double(1),
                 lambda_A = double(0))
  {
    returnType(double(1))
    
    prop_adult <- plnorm(q = upper, meanlog = log_mu_A, sdlog = sigma_A) -
      plnorm(q = lower, meanlog = log_mu_A, sdlog = sigma_A)
    
    # get initial size-structured abundance of adults
    out <- prop_adult * lambda_A
    
    return(out)
  }
)

# annual size distributions of recruit
get_init_recruits <- nimbleFunction (
  
  run = function(mu_R = double(0), sigma_R = double(0),
                 lower = double(1), upper = double(1),
                 lambda_R = double(0),
                 n_size = double(0))
  {
    returnType(double(1))
    
    # moment match from normal to gamma
    var <- sigma_R ^ 2
    shape <- mu_R ^ 2 / var
    rate <- mu_R / var
    prop_recruit <- pgamma(q = upper, shape = shape, rate = rate) -
      pgamma(q = lower, shape = shape, rate = rate)
    
    # get initial size-structured abundance of recruits
    out <- prop_recruit * lambda_R
    
    return(out)
  }
)

# natural (non-winter) survival
survival <- nimbleFunction (
  
  run = function(alpha = double(0), beta = double(0), x = double(1),
                 t1 = double(0), t2 = double(0))
  {
    returnType(double(1))
    
    # number of biweeks
    deltat <- round((t2 - t1) * (52.1429 / 2))
    
    # get survival rate
    out <- exp(-deltat * (beta + alpha / x ^ 2))
    
    return(out)
  }
)

# assign functions to globalenv
assign("ddirchmulti_types", ddirchmulti_types, envir = .GlobalEnv)
assign("rdirchmulti_types", rdirchmulti_types, envir = .GlobalEnv)
assign("calc_type_share", calc_type_share, envir = .GlobalEnv)
assign("calc_prob_split", calc_prob_split, envir = .GlobalEnv)
assign("calc_type_share_nosize", calc_type_share_nosize, envir = .GlobalEnv)
assign("size_sel_norm", size_sel_norm, envir = .GlobalEnv)
assign("size_sel_log", size_sel_log, envir = .GlobalEnv)
assign("calc_hazard", calc_hazard, envir = .GlobalEnv)
assign("calc_prob", calc_prob, envir = .GlobalEnv)
assign("calc_prob_grouped", calc_prob_grouped, envir = .GlobalEnv)
assign("get_kernel", get_kernel, envir = .GlobalEnv)
assign("get_init_adult", get_init_adult, envir = .GlobalEnv)
assign("get_init_recruits", get_init_recruits, envir = .GlobalEnv)
assign("survival", survival, envir = .GlobalEnv)
