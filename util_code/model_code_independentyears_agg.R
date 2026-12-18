library(nimble)

# Model for multiple years with no two consecutive years (as in
# model_code_independentyears.R: every year has its own adults, recruits and
# catch rates, and only recruitment timing is shared), for catch and effort
# data that aren't recorded trap by trap. Identical to
# model_code_independentyears.R except for the observation model, which is
# the one in model_code_multiyear_agg.R:
#   - effort for each sampled biweek (j) is given per group of traps with
#     the same type and soak time (grp_*); since a trap's catch rate is
#     proportional to its soak time, a group can also be given as
#     trap-days (grp_n = trap-days, grp_soak = 1), which is how
#     prep_model_data_agg.R gives it
#   - the catch of each size in each biweek, over all trap types (C_T), is
#     binomial given the crabs present, exactly as in
#     model_code_independentyears.R
#   - the catch of each size is also given by trap type (C_type: Fukui,
#     minnow, shrimp), on every biweek with any catch (type_pair), split
#     across the types Dirichlet-multinomially with each type's share of the
#     catch rate as its expected share
# See model_code_multiyear_agg.R for how this compares with the trap-level
# model.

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
      N[t + 1, y, 1:n_size] <- K[t, 1:n_size, 1:n_size] %*%
        (N[t, y, 1:n_size] - C_T[t, y, 1:n_size]) +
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
  # soak time (grp_*): catch rates are computed per group and summed over
  # its traps. Every biweek has max_grp groups; unused groups have no traps
  # and contribute nothing
  for (j in 1:n_pair) {
    
    hazard[j, 1:max_grp, 1:n_size] <- calc_hazard(
      max_grp, n_size, h_F_max[occ_y[j]], h_F_k, h_F_0, h_S_max[occ_y[j]],
      h_S_k, h_S_0, h_M_max[occ_y[j]], h_M_A, h_M_sigma, grp_f[j, 1:max_grp],
      grp_s[j, 1:max_grp], grp_m[j, 1:max_grp],
      grp_soak[j, 1:max_grp], x[1:n_size])
    
    # probability that a crab of each size is caught in this biweek
    p[j, 1:n_size] <- calc_prob_grouped(max_grp, n_size,
                                        hazard[j, 1:max_grp, 1:n_size],
                                        grp_n[j, 1:max_grp])
    
    # catch of each size over all trap types
    for (k in 1:n_size) {
      C_T[occ_t[j], occ_y[j], k] ~ dbinom(
        size = round(N[occ_t[j], occ_y[j], k]), prob = p[j, k])
    }
  }

  # catch by trap type, on every biweek with any catch (type_pair): how the
  # catch of each size splits across Fukui, minnow and shrimp traps
  # (C_type[u, type, size]; its sum over types is C_T)
  if (n_type_pair > 0) {
    for (u in 1:n_type_pair) {
      # each type's share of the catch rate (types not set have share 0)
      type_share[u, 1:3, 1:n_size] <- calc_type_share(
        max_grp, n_size, hazard[type_pair[u], 1:max_grp, 1:n_size],
        grp_n[type_pair[u], 1:max_grp], grp_f[type_pair[u], 1:max_grp],
        grp_m[type_pair[u], 1:max_grp], grp_s[type_pair[u], 1:max_grp])

      for (k in 1:n_size) {
        C_type[u, 1:3, k] ~ ddirchmulti_types(
          alpha = type_share[u, 1:3, k] * n_p_dir,
          size = C_T[occ_t[type_pair[u]], occ_y[type_pair[u]], k])
      }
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
assign("size_sel_norm", size_sel_norm, envir = .GlobalEnv)
assign("size_sel_log", size_sel_log, envir = .GlobalEnv)
assign("calc_hazard", calc_hazard, envir = .GlobalEnv)
assign("calc_prob", calc_prob, envir = .GlobalEnv)
assign("calc_prob_grouped", calc_prob_grouped, envir = .GlobalEnv)
assign("get_kernel", get_kernel, envir = .GlobalEnv)
assign("get_init_adult", get_init_adult, envir = .GlobalEnv)
assign("get_init_recruits", get_init_recruits, envir = .GlobalEnv)
assign("survival", survival, envir = .GlobalEnv)
