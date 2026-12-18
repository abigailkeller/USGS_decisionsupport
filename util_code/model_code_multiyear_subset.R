library(nimble)

# Multi-year model for data where some traps' crabs were counted but not
# measured (no carapace widths). Identical to model_code_multiyear.R except
# for the observation model and the removals:
#   - traps on each occasion are split into measured and unmeasured groups
#     (grp_meas), which compete for the same crabs: a crab is caught in a
#     measured trap, an unmeasured trap, or not at all
#   - measured catches are modelled by size as before (C_T, C_hist)
#   - unmeasured catches are known only as totals (C_T_nosize, C_hist_nosize);
#     their sizes (C_U) are estimated, and they are removed from the
#     population along with the measured catches
# With every trap measured this gives the same likelihood as
# model_code_multiyear.R.

# Write model code
model_code <- nimbleCode({
  
  # ---- shared across years: survival and kernel per occasion ----
  for (t in 1:(n_occ - 1)) {
    S[t, 1:n_size] <- survival(alpha, beta, x[1:n_size], D[t], D[t + 1])
    K[t, 1:n_size, 1:n_size] <- get_kernel(xinf, gk, sigma_G, A, ds,
                                           D[t], D[t + 1], n_size, pi,
                                           x[1:n_size], lower[1:n_size],
                                           upper[1:n_size],
                                           S[t, 1:n_size])
  }
  
  # adult distribution at the start of the first year of each run of
  # consecutive years ("block"); with gaps in the data, the year after a
  # gap can't be projected from the previous observed year, so its adults
  # are estimated afresh
  for (k in 1:n_start) {
    N[1, start_idx[k], 1:n_size] <- get_init_adult(log_mu_A[k], sigma_A[k],
                                                   lower[1:n_size],
                                                   upper[1:n_size],
                                                   lambda_A[k])
    lambda_A[k] ~ dunif(0, 1000000)
    # each block's starting adults have their own size distribution
    # (lognormal mean and sd; priors from the earlier IPM fit)
    log_mu_A[k] ~ dunif(3.25, 4.5)
    sigma_A[k] ~ dunif(0.1, 1)
  }
  
  # ---- per-year population dynamics, reusing the shared kernels ----
  for (y in 1:n_year) {
    for (t in 1:(n_occ - 1)) {
      # removals: measured crabs (C_T) and unmeasured crabs (C_U, whose
      # sizes are estimated); both are 0 on occasions that weren't sampled
      N[t + 1, y, 1:n_size] <- K[t, 1:n_size, 1:n_size] %*%
        (N[t, y, 1:n_size] - C_T[t, y, 1:n_size] - C_U[t, y, 1:n_size]) +
        recruit_intro1[t] * R_1[y, 1:n_size] +
        recruit_intro2[t] * R_2[y, 1:n_size]
    }
    
    ## annual size distribution of recruits
    R[y, 1:n_size] <- get_init_recruits(mu_R, sigma_R, lower[1:n_size],
                                        upper[1:n_size],
                                        lambda_R[y], 
                                        n_size)
    
  }
  
  ## inter-annual change
  # project to new year with seasonal growth
  K_overwinter[1:n_size, 1:n_size] <- get_kernel(xinf, gk, sigma_G, A, ds,
                                                 D[n_occ], 1,
                                                 n_size, pi, x[1:n_size],
                                                 lower[1:n_size], upper[1:n_size],
                                                 ones[1:n_size])
  # winters are only modelled when they're followed by an observed year
  # (consecutive years) or are the winter after the last year (the
  # forecast used by the optimization); winter_year[w] is the year the
  # w-th modelled winter follows, so arrays below stay indexed by year
  for (w in 1:n_winter) {
    wgrowth_N[winter_year[w], 1:n_size] <- K_overwinter[1:n_size, 1:n_size] %*% 
      N[n_occ, winter_year[w], 1:n_size]
    
    ## size-dependent, density-independent overwinter survival: a shared
    ## baseline with a year-specific deviation on the log scale, so it
    ## stays positive
    S_o[winter_year[w], 1:n_size] <- overwinter_survival(
      x[1:n_size], exp(mu_eps + eps_y[winter_year[w]]), b_o)
    
    ## year-specific overwinter mortality random effect (non-centred:
    ## eps_y = sigma_o * z_y)
    z_y[winter_year[w]] ~ dnorm(0, sd = 1)
    eps_y[winter_year[w]] <- sigma_o * z_y[winter_year[w]]
    
    # overwinter mortality
    N_overwinter[winter_year[w], 1:n_size] <- wgrowth_N[winter_year[w], 1:n_size] *
      S_o[winter_year[w], 1:n_size]
  }

  # a year that directly follows another observed year starts from that
  # year's overwinter survivors
  for (k in 1:n_link) {
    N[1, link_idx[k], 1:n_size] <- N_overwinter[link_idx[k] - 1, 1:n_size]
  }

  # annual adult abundance at the start of each season
  for (y in 1:n_year) {
    N_adult[y] <- sum(N[1, y, 1:n_size])
  }

  # get starting abundance for optimization
  N_optim[1:n_size] <- N_overwinter[n_year, 1:n_size]
  
  ## annual abundance of recruits and adults
  for (m in 1:n_year) {
    lambda_R[m] ~ T(dnorm(mu_lambda, sd = sigma_lambda), 0, )
  }
  
  # spread recruits between pulses
  R_1[1:n_year, 1:n_size] <- prop_1 * R[1:n_year, 1:n_size]
  R_2[1:n_year, 1:n_size] <- (1 - prop_1) * R[1:n_year, 1:n_size]
  prop_1 ~ dbeta(1, 1)
  
  
  #####################
  #####################
  # Observation model #
  #####################
  #####################
  
  # ---- observation model: one loop over sampled (t, y) pairs ----
  # traps of the same type, soak time and measured status within an occasion
  # have identical catch rates, so catch rates and the trap-level likelihood
  # are computed per group of identical traps (grp_*) rather than per trap.
  # Every occasion has max_grp groups; unused groups have no traps and
  # contribute nothing. grp_n_meas / grp_n_nosize are the number of measured
  # / unmeasured traps in each group (one of the two is always 0).
  for (j in 1:n_pair) {

    hazard[j, 1:max_grp, 1:n_size] <- calc_hazard(
      max_grp, n_size, h_F_max, h_F_k, h_F_0, h_S_max, h_S_k, h_S_0,
      h_M_max, h_M_A, h_M_sigma, grp_f[j, 1:max_grp],
      grp_s[j, 1:max_grp], grp_m[j, 1:max_grp],
      grp_soak[j, 1:max_grp], x[1:n_size])

    # probability that a crab of each size is caught in a measured trap
    # (row 1) or an unmeasured trap (row 2): competing risks, so the two
    # share the overall capture probability 1 - exp(-total hazard)
    p_split[j, 1:2, 1:n_size] <- calc_prob_split(
      max_grp, n_size, hazard[j, 1:max_grp, 1:n_size],
      grp_n_meas[j, 1:max_grp], grp_n_nosize[j, 1:max_grp])

    # share of the measured catch of each size in each measured trap
    p_C[j, 1:max_grp, 1:n_size] <- calc_cond_prob_grouped(
      max_grp, n_size, hazard[j, 1:max_grp, 1:n_size],
      grp_n_meas[j, 1:max_grp])

    ##
    # traps where crab size was recorded
    ##
    for (k in 1:n_size) {

      C_T[occ_t[j], occ_y[j], k] ~ dbinom(
        size = round(N[occ_t[j], occ_y[j], k]), prob = p_split[j, 1, k])

      alpha_D[j, 1:max_grp, k] <- p_C[j, 1:max_grp, k] * n_p_dir

      # C_hist[j, k, g, c]: number of measured traps in group g that caught
      # c crabs of size k
      C_hist[j, k, 1:max_grp, 1:max_count] ~ ddirchmulti_grouped(
        alpha = alpha_D[j, 1:max_grp, k], n_traps = grp_n_meas[j, 1:max_grp],
        size = C_T[occ_t[j], occ_y[j], k], max_count = max_count)
    }

    ##
    # traps where crabs were counted but not measured
    ##

    # expected unmeasured catch of each size
    mu_U[j, 1:n_size] <- N[occ_t[j], occ_y[j], 1:n_size] * p_split[j, 2, 1:n_size]

    # total unmeasured catch: a sum over sizes of (approximately) Poisson
    # catches is Poisson
    C_T_nosize[occ_t[j], occ_y[j]] ~ dpois(sum(mu_U[j, 1:n_size]))

    # share of the unmeasured catch in each unmeasured trap, averaged over
    # the expected size mix of that catch
    p_C_nosize[j, 1:max_grp] <- calc_cond_prob_nosize(
      max_grp, n_size, hazard[j, 1:max_grp, 1:n_size],
      grp_n_nosize[j, 1:max_grp], mu_U[j, 1:n_size])

    alpha_D_nosize[j, 1:max_grp] <- p_C_nosize[j, 1:max_grp] * n_p_dir

    # C_hist_nosize[j, g, c]: number of unmeasured traps in group g that
    # caught c crabs (of any size)
    C_hist_nosize[j, 1:max_grp, 1:max_count] ~ ddirchmulti_grouped(
      alpha = alpha_D_nosize[j, 1:max_grp],
      n_traps = grp_n_nosize[j, 1:max_grp],
      size = C_T_nosize[occ_t[j], occ_y[j]], max_count = max_count)
  }

  # sizes of the unmeasured catch, on the occasions with any (u_pair). Given
  # the total, Poisson catches by size are multinomial with probabilities
  # proportional to their expected values. C_U is 0 on every other occasion
  # (supplied as data).
  if (n_u > 0) {
    for (u in 1:n_u) {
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

  #######################
  # Prior distributions #
  #######################
  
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
  # size selectivity parameters
  ##
  
  # minnow max. hazard rate
  h_M_max ~ T(dnorm(0.0003912, sd = 0.0000617), 0, )
  #h_M_max <- 0.0003912
  # minnow max. size of capture
  h_M_A <- 45.12
  # minnow sigma of gaussian size selectivity curve
  h_M_sigma <- 6.449
  # fukui max. hazard rate
  h_F_max ~ T(dnorm(0.0001784, sd = 0.000015), 0, )
  #h_F_max <- 0.0001784
  # fukui k of logistic size selectivity curve
  h_F_k <- 0.4977
  # fukui midpoint of logistic size selectivity curve
  h_F_0 <- 35.34
  # shrimp max. hazard rate
  h_S_max ~ T(dnorm(0.003937, sd = 0.0004), 0, )
  #h_S_max <- 0.003937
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
  # log of instantaneous overwinter mortality for a 50 mm crab in an
  # average winter, shared all years
  mu_eps ~ dunif(-10, 2)
  # sd of the year-specific overwinter mortality random effect, on the log
  # scale, is the constant sigma_o (set in build_model_inputs.R). It's fixed
  # rather than estimated: with few winters its estimate runs to values that
  # allow a rare winter to kill almost every crab
  # size dependence of overwinter mortality, which scales as
  # (x / 50) ^ -b_o: 0 = same for all sizes, larger = concentrated on small
  # crabs
  b_o ~ dunif(0, 4)
  
  ##
  # observation process
  ##
  
  # dirichlet multinomial (overdispersion in count data)
  ro_dir <- 0.03818
  n_p_dir <- (1 - ro_dir) / ro_dir
  
  ##
  # initial population density and annual recruitment
  ##
  
  # initial adult size: estimated per block, with the block-start adults
  # above
  
  # initial recruit size (mean and sd)
  mu_R <- 0.2156
  sigma_R <- 10.74

  # abundance of recruits across years (truncated normal mean and sd)
  mu_lambda ~ dunif(min = 0, max = 1000000)
  # (log-uniform prior on the sd: with few years, a uniform prior's long
  # upper tail is slow to explore)
  log_sigma_lambda ~ dunif(min = 0, max = 13.8)
  sigma_lambda <- exp(log_sigma_lambda)

})

# define dirichlet multinomial mixture
# pdf
ddirchmulti <- nimbleFunction (
  run = function(x = double(1), alpha = double(1), size = double(0),
                 log = integer(0, default = 0)) {
    returnType(double(0))
    logProb <- lgamma(size + 1) - sum(lgamma(x + 1)) + lgamma(sum(alpha)) -
      sum(lgamma(alpha)) + sum(lgamma(alpha + x)) -
      lgamma(sum(alpha) + size)
    if (log) return(logProb)
    else return(exp(logProb))
  })
# distribution number generator
rdirchmulti <- nimbleFunction (
  run = function(n = integer(0), alpha = double(1), size = double(0)) {
    returnType(double(1))
    if (n != 1) print("rdirchmulti only allows n = 1; using n = 1.")
    p <- rdirch(1, alpha)
    return(rmulti(1, size = size, prob = p))
  })

# dirichlet multinomial over traps, computed per group of identical traps.
# x[g, c] is the number of traps in group g that caught c crabs; every trap
# in group g has the same alpha[g]. Equal to ddirchmulti over the individual
# traps, since traps with zero catch contribute lgamma(alpha) to both the
# sum(lgamma(alpha)) and sum(lgamma(alpha + x)) terms, which cancel.
ddirchmulti_grouped <- nimbleFunction (
  run = function(x = double(2), alpha = double(1), n_traps = double(1),
                 size = double(0), max_count = double(0),
                 log = integer(0, default = 0)) {
    returnType(double(0))
    # no catch: every trap caught 0 with probability 1 (also avoids
    # lgamma(0) when no traps of this kind were set)
    if (size == 0) {
      if (log) return(0)
      else return(1)
    }
    sum_alpha <- sum(n_traps * alpha)
    logProb <- lgamma(size + 1) + lgamma(sum_alpha) -
      lgamma(sum_alpha + size)
    for (g in 1:length(alpha)) {
      for (cc in 1:max_count) {
        if (x[g, cc] > 0) {
          logProb <- logProb + x[g, cc] *
            (lgamma(alpha[g] + cc) - lgamma(alpha[g]) - lgamma(cc + 1))
        }
      }
    }
    if (log) return(logProb)
    else return(exp(logProb))
  })
# distribution number generator (trap catches above max_count are recorded
# as max_count)
rdirchmulti_grouped <- nimbleFunction (
  run = function(n = integer(0), alpha = double(1), n_traps = double(1),
                 size = double(0), max_count = double(0)) {
    returnType(double(2))
    if (n != 1) print("rdirchmulti_grouped only allows n = 1; using n = 1.")
    n_grp <- length(alpha)
    trap_alpha <- numeric(sum(n_traps))
    trap_grp <- numeric(sum(n_traps))
    i <- 1
    for (g in 1:n_grp) {
      if (n_traps[g] > 0) {
        for (r in 1:n_traps[g]) {
          trap_alpha[i] <- alpha[g]
          trap_grp[i] <- g
          i <- i + 1
        }
      }
    }
    p <- rdirch(1, trap_alpha)
    y <- rmulti(1, size = size, prob = p)
    out <- matrix(0, nrow = n_grp, ncol = max_count)
    for (i in 1:length(y)) {
      if (y[i] > 0) {
        cc <- min(y[i], max_count)
        out[trap_grp[i], cc] <- out[trap_grp[i], cc] + 1
      }
    }
    return(out)
  })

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

# calculate conditional probability of capture
calc_cond_prob <- nimbleFunction(
  run = function(nobs = double(0), n_size = double(0), hazard = double(2)) {
    returnType(double(2))
    
    # create empty array
    array <- array(init = FALSE, dim = c(nobs, n_size))
    
    for (k in 1:n_size) {
      tot <- sum(hazard[1:nobs, k])
      for (j in 1:nobs) array[j, k] <- hazard[j, k] / tot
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

# calculate conditional probability of capture in each trap of a group,
# given capture at all; n_traps[g] traps share hazard[g, ]
calc_cond_prob_grouped <- nimbleFunction(
  run = function(n_grp = double(0), n_size = double(0), hazard = double(2),
                 n_traps = double(1)) {
    returnType(double(2))
    
    # create empty array
    array <- array(init = FALSE, dim = c(n_grp, n_size))
    
    for (k in 1:n_size) {
      tot <- sum(n_traps[1:n_grp] * hazard[1:n_grp, k])
      for (g in 1:n_grp) {
        # traps not in n_traps (e.g. unmeasured ones) get no share
        if (tot > 0 & n_traps[g] > 0) array[g, k] <- hazard[g, k] / tot
        else array[g, k] <- 0
      }
    }
    return(array)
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

# share of the unmeasured catch that lands in each trap of each unmeasured
# group: for each size, a trap's share of the unmeasured traps' hazard,
# averaged over sizes weighted by the expected unmeasured catch of each size
# (mu). Shares sum to 1 over all unmeasured traps (n_nosize).
calc_cond_prob_nosize <- nimbleFunction(
  run = function(n_grp = double(0), n_size = double(0), hazard = double(2),
                 n_nosize = double(1), mu = double(1)) {
    returnType(double(1))
    out <- rep(0, n_grp)
    mu_tot <- sum(mu[1:n_size])
    if (mu_tot <= 0) return(out)
    for (k in 1:n_size) {
      h_nosize <- sum(n_nosize[1:n_grp] * hazard[1:n_grp, k])
      if (h_nosize > 0) {
        for (g in 1:n_grp) {
          if (n_nosize[g] > 0) {
            out[g] <- out[g] + (mu[k] / mu_tot) * hazard[g, k] / h_nosize
          }
        }
      }
    }
    return(out)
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

# size-dependent, density-independent overwinter survival
overwinter_survival <- nimbleFunction (
  
  run = function(x = double(1), eps = double(0), b_o = double(0))
  {
    returnType(double(1))
    
    # get probability of survival; eps is the instantaneous overwinter
    # mortality for a 50 mm crab, which scales with size as (x / 50) ^ -b_o
    out <- exp(-eps * (x / 50) ^ (-b_o))
    
    return(out)
  }
)

# assign functions to globalenv
assign("ddirchmulti", ddirchmulti, envir = .GlobalEnv)
assign("rdirchmulti", rdirchmulti, envir = .GlobalEnv)
assign("ddirchmulti_grouped", ddirchmulti_grouped, envir = .GlobalEnv)
assign("rdirchmulti_grouped", rdirchmulti_grouped, envir = .GlobalEnv)
assign("size_sel_norm", size_sel_norm, envir = .GlobalEnv)
assign("size_sel_log", size_sel_log, envir = .GlobalEnv)
assign("calc_hazard", calc_hazard, envir = .GlobalEnv)
assign("calc_cond_prob", calc_cond_prob, envir = .GlobalEnv)
assign("calc_prob", calc_prob, envir = .GlobalEnv)
assign("calc_prob_grouped", calc_prob_grouped, envir = .GlobalEnv)
assign("calc_cond_prob_grouped", calc_cond_prob_grouped, envir = .GlobalEnv)
assign("get_kernel", get_kernel, envir = .GlobalEnv)
assign("get_init_adult", get_init_adult, envir = .GlobalEnv)
assign("get_init_recruits", get_init_recruits, envir = .GlobalEnv)
assign("survival", survival, envir = .GlobalEnv)
assign("overwinter_survival", overwinter_survival, envir = .GlobalEnv)
assign("calc_prob_split", calc_prob_split, envir = .GlobalEnv)
assign("calc_cond_prob_nosize", calc_cond_prob_nosize, envir = .GlobalEnv)
