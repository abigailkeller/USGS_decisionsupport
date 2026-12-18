POSTERIOR SUMMARY — README
===========================

This download contains a summary of the posterior samples from the
population model fitted in the "Estimate regime" step, using multiple years
of data.

posterior_summary.csv
----------------------
One row per parameter, summarizing its posterior distribution across all
MCMC chains and post-burn-in iterations:

  mean    posterior mean
  sd      posterior standard deviation
  2.5%    lower bound of the 95% credible interval
  97.5%   upper bound of the 95% credible interval

Rows included:
  N_adult[y]    estimated adult abundance at the start of the season in year y
                (in the first year of each run of consecutive years it is
                estimated directly; in later years it is the crabs that
                survived the previous winter)
  lambda_R[y]   estimated recruit abundance (lambda) in year y
  mu_lambda     Mean annual abundance of recruits across years
  sigma_lambda  Standard deviation of annual abundance of recruits across years
  mu_eps        Log of the density-independent overwinter mortality rate for
                a 50 mm crab; density-independent overwinter survival of a
                50 mm crab in an average winter is exp(-exp(mu_eps))
  b_o           Size dependence of density-independent overwinter
                mortality, which scales as (carapace width / 50) ^ -b_o
                (0 = same for all sizes; larger = concentrated on small crabs)
  log_mu_A[k]   Log of the median carapace width (mm) of adults in the first
                year of the k-th run of consecutive years in your data (a
                single log_mu_A[1] if there are no gaps between years;
                lognormal size distribution)
  sigma_A[k]    Log-scale standard deviation of that adult size distribution
  eps_y[y]      Year-specific deviation in density-independent overwinter
                mortality for the winter following year y, on the log scale
                (positive = harsher winter; e.g. 0.2 means about 22% more
                density-independent mortality than an average winter); only
                included for winters followed by another year of data, since
                those are the only winters the data can inform (a winter
                before a gap in the data, or after the last year, is not
                estimated). Year-to-year deviations have a standard
                deviation fixed at 0.3
  prop_1        proportion of recruits entering in the first pulse on Julian day 91 (April)
  prop_2        proportion of recruits entering in the second pulse on Julian day 152 (June)

Year indices (y) correspond to the years present in your uploaded data, in
the order they were processed (year 1 = earliest year). If there are gaps
between years (e.g. 2011 and 2013-2016), the indices count only the years
present (2011 = year 1, 2013 = year 2, and so on).

How long the model was run
--------------------------
The model is sampled with 4 MCMC chains, checking every 10,000 iterations
whether it has converged: every estimate must have a split R-hat below 1.05
(the chains, and the two halves of each chain, agree) and an effective
sample size of at least 400. Sampling stops at the first check that passes,
or after 300,000 iterations. The first half of each chain is discarded as
burn-in. The app says whether the run converged; if it did not, treat the
estimates with caution.
