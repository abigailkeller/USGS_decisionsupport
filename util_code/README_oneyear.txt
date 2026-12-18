POSTERIOR SUMMARY — README
===========================

This download contains a summary of the posterior samples from the
population model fitted in the "Estimate regime" step, using one year of
data.

posterior_summary.csv
----------------------
One row per parameter, summarizing its posterior distribution across all
MCMC chains and post-burn-in iterations:

  mean    posterior mean
  sd      posterior standard deviation
  2.5%    lower bound of the 95% credible interval
  97.5%   upper bound of the 95% credible interval

Rows included:
  lambda_A      estimated adult abundance (lambda) at the start of the season
  lambda_R      estimated recruit abundance (lambda) in the season
  log_mu_A      Log of the median carapace width (mm) of adults at the start
                of the season (lognormal size distribution)
  sigma_A       Log-scale standard deviation of the adult size distribution
                at the start of the season
  prop_1        proportion of recruits entering in the first pulse on Julian day 91 (April)
  prop_2        proportion of recruits entering in the second pulse on Julian day 152 (June)

How long the model was run
--------------------------
The model is sampled with 4 MCMC chains, checking every 10,000 iterations
whether it has converged: every estimate must have a split R-hat below 1.05
(the chains, and the two halves of each chain, agree) and an effective
sample size of at least 400. Sampling stops at the first check that passes,
or after 300,000 iterations. The first half of each chain is discarded as
burn-in. The app says whether the run converged; if it did not, treat the
estimates with caution.
