# Intentions de votes pour la présidentielle française 2027
# Flavien Ganter

# Created on June 27, 2026
# Last modified on June 27, 2026




# PRELIMINARIES ------------------------------------------------------------------------------------

# Clear working space
rm(list = ls())

# Set working directory
options(mc.cores = parallel::detectCores())
Sys.setlocale("LC_TIME", "fr_FR.UTF-8")

# Packages
library(tidyverse)
library(tidylog)
library(cmdstanr)
library(readxl)
library(HDInterval)
library(zoo)

## Commands & Functions ----

  # Commands
  "%nin%" <- Negate("%in%")
  logit <- function(x) log(x/(1-x))
  
  # Rounding
  round2 <- function(x) {
    diff <- c(abs(x-trunc(x)), abs(x-trunc(x)-.5), abs(x-trunc(x)-1))
    if (length(which(min(diff) == diff)) == 1) {
      c(trunc(x), trunc(x)+.5, trunc(x)+1)[which(min(diff) == diff)]
    } else {
      c(trunc(x), trunc(x)+.5, trunc(x)+1)[which(min(diff) == diff)[2]]
    }
  }
  
  # Function to center and standardize continuous and categorical variables
  # (helpful for Bayesian prior, see Gelman et al. 2008)
  scale_cont <- function(variable) (variable - mean(variable)) / (2 * sd(variable))
  scale_factor <- function(variable) {
    scale_dummy <- function(dummy) ifelse(dummy == 1, 1 - mean(dummy == 1), - mean(dummy == 1))
    L <- length(unique(variable))
  
    if (L == 2) {
      out_variable <- scale_dummy(variable)
    } else {
      out_variable <- vector(mode = "list", length = L-1)
      for (l in 1:(L-1)) {
        dummy <- ifelse(variable == unique(variable)[l], 1, 0)
        out_variable[[l]] <- scale_dummy(dummy)
      }
    }
    return(out_variable)
  }
  
  # Function to select the waves of a rolling poll: successive waves share most of
  # their respondents, so only waves with no fieldwork day in common are kept,
  # starting from the most recent one. The selection relies on fieldwork dates, not
  # on a fixed step (weekends, missing days, windows of unequal length)
  select_rolling <- function(id, start, end) {
    waves <- unique(data.frame(id, start, end))
    waves <- waves[order(waves$end, waves$start, decreasing = TRUE), ]
    keep  <- waves$id[1]
    first <- waves$start[1]
    for (w in seq_len(nrow(waves))[-1]) {
      if (waves$end[w] < first) {
        keep  <- c(keep, waves$id[w])
        first <- waves$start[w]
      }
    }
    keep
  }

  # Function to extract draws
  get_draws <- function(candidate) {
    spline_draws <- readRDS(paste0("model_output/model_aggregator_", candidate, ".rds"))
    spline_draws <- as.data.frame(spline_draws) %>% select(-.chain, -.iteration, -.draw)
    colnames(spline_draws) <- paste0("prob[", 1:ncol(spline_draws), ",", candidate, "]")
    return(spline_draws)
  }
  

  
# SHAPE DATA --------------------------------------------------------------------------------------------

## Candidates and scenario dummies ----

  # Modeled candidates (column -> candidate ID)
  candidate_ids <- c(
    c_arthd = 1, c_melch = 2, c_roussl = 3, c_tondl = 4, c_glcks = 5,
    c_philp = 6, c_rtll = 7, c_nda = 8, c_bardella = 9, c_mlp = 9,
    c_zemmr = 10, c_attl = 11, c_lisnard = 12, c_villpn = 13, c_riner = 14
  )
  n_candidates <- 14

  # Candidates whose model is estimated (Tondelier, 4, is not running: her model
  # is no longer estimated)
  est_candidates <- setdiff(1:n_candidates, 4)

  # Scenario dummies (relative to the scenario in which all dummies are 0: Le Pen,
  # Philippe without Attal, Glucksmann, Roussel, Tondelier, Retailleau,
  # Zemmour, no Ruffin / Lisnard / Villepin / Riner)
  scen_dummies <- c("d_attal_only", "d_attal_plus", "d_hollande", "d_faure", "d_ruffin",
                   "d_no_tondl", "d_no_roussl", "d_no_rtll", "d_lisnard", "d_villepin", "d_riner", "d_mlp",
                   "d_no_centre")

  # Value of each dummy in the reference scenario, by candidate: Le Pen,
  # Lisnard, Villepin and Riner running, Tondelier not running, for all candidates
  # (Attal: Attal instead of Philippe)
  ref_scenario <- function(cand) {
    ref <- setNames(rep(0, length(scen_dummies)), scen_dummies)
    ref["d_no_tondl"] <- 1
    ref["d_mlp"]      <- 1
    ref["d_lisnard"]  <- 1
    ref["d_villepin"] <- 1
    ref["d_riner"]    <- 1
    if (cand == 11) ref["d_attal_only"] <- 1
    ref
  }

data_wide <- read_excel("polls_data_2027.xlsx") %>%

  # Create scenario ID
  mutate(id_scen = 1:n()) %>%

  # Remove irrelevant scenarios
  filter(n_wgt == 1) %>%

  # Remove scenarios that cannot be modeled (elements observed too rarely)
  filter(
    is.na(c_drmnn), is.na(c_lcrn), is.na(c_lemaire),                    # Other bloc central candidates
    is.na(c_royal), is.na(c_guedj), is.na(c_maurel),                     # Other PS candidates
    (!is.na(c_glcks)) + (!is.na(c_hlld)) + (!is.na(c_faure)) == 1,      # Exactly one PS candidate
    !is.na(c_philp) | !is.na(c_attl) | !is.na(c_lisnard),                # Philippe and/or Attal, or Lisnard
    !is.na(c_zemmr), is.na(c_knafo),                                     # Zemmour (not Knafo)
    is.na(c_lagarde), is.na(c_asselineau)                                # Rarely tested candidates
  ) %>%

  # Scenario dummies
  # (Dupont-Aignan / Arthaud absent, Bouamrane, Bonnal, Polony, Bertrand: ignored)
  mutate(
    d_attal_only = 1 * (!is.na(c_attl) & is.na(c_philp)),
    d_attal_plus = 1 * (!is.na(c_attl) & !is.na(c_philp)),
    d_hollande   = 1 * !is.na(c_hlld),
    d_faure      = 1 * !is.na(c_faure),
    d_ruffin     = 1 * !is.na(c_ruffin),
    d_no_tondl   = 1 * is.na(c_tondl),
    d_no_roussl  = 1 * is.na(c_roussl),
    d_no_rtll    = 1 * is.na(c_rtll),
    d_lisnard    = 1 * !is.na(c_lisnard),
    d_villepin   = 1 * !is.na(c_villpn),
    d_riner      = 1 * !is.na(c_riner),
    d_mlp        = 1 * !is.na(c_mlp),
    d_no_centre  = 1 * (is.na(c_philp) & is.na(c_attl)) # Neither Philippe nor Attal (Lisnard running)
  )

# Rolling polls (poll_type "rolling"): keep non-overlapping waves only, by house
rolling_waves <- data_wide %>%
  filter(poll_type == "rolling") %>%
  mutate(
    start = as.Date(paste(year, month_start, day_start, sep = "-")),
    end   = as.Date(paste(year, month_end, day_end, sep = "-"))
  )
for (h in unique(rolling_waves$house)) {
  waves_h <- filter(rolling_waves, house == h)
  dropped <- setdiff(waves_h$id, select_rolling(waves_h$id, waves_h$start, waves_h$end))
  data_wide <- filter(data_wide, id %nin% dropped)
  cat("Rolling", h, "-", n_distinct(waves_h$id) - length(dropped), "waves kept out of",
      n_distinct(waves_h$id), "- dropped ids:", paste(dropped, collapse = ", "), "\n")
}

data <- data_wide %>%

  # Wide to long (modeled candidates only)
  select(-any_of(setdiff(grep("^c_", names(data_wide), value = TRUE), names(candidate_ids)))) %>%
  mutate(across(all_of(names(candidate_ids)), as.character)) %>%
  gather(candidate, share, all_of(names(candidate_ids))) %>%
  
  # Remove rows corresponding to untested candidates
  filter(!is.na(share)) %>% 
    
  # Rounding indicator
  mutate(
    rounding_ind = case_when(
      share == "T_0.5" ~ 6,
      share == "T_1.5" ~ 5,
      share == "T_1" ~ 4,
      rounding == 1 ~ 3,
      rounding == 0.5 ~ 2,
      rounding == 0.1 ~ 1,
      rounding == 0.01 ~ 0
    )
  ) %>% 
  
  # Recode truncated values and switch to share
  mutate(
    vshare_raw = case_when(
      rounding_ind %in% c(4:6) ~ 0,
      TRUE ~ as.numeric(share) / 100
    )
  ) %>%
    
  # Renumber polls (to account for polls that have been removed)
  group_by(id) %>% 
  mutate(id_poll = cur_group_id()) %>% 
  ungroup() %>% 
    
  # Rename and weight total n variable
  mutate(tot_eff = round(n * n_wgt)) %>% 
  
  # Create population-definition covariates
  # (scenario dummies are centered candidate by candidate in the model loop)
  mutate(
    unsure_1 = scale_factor(variable = unsure)[[1]],
    unsure_2 = scale_factor(variable = unsure)[[2]]
  ) %>%

  # Create a candidate ID
  mutate(id_candidate = unname(candidate_ids[candidate])) %>%
  
  # Create a house ID
  group_by(house) %>% 
  mutate(id_house = cur_group_id()) %>% 
  ungroup() %>% 
    
  # Create date IDs
  mutate(
    id_date_start = as.numeric(as.Date(paste(year, month_start, day_start, sep = "-"))) - 20510 + 1,
    id_date_end = as.numeric(as.Date(paste(year, month_end, day_end, sep = "-"))) - 20510 + 1,
    id_date = round(id_date_start + (id_date_end - id_date_start) / 2)
  )
  
  
# Export
saveRDS(data, file = "polls_data_2027.rds")



# MODEL -------------------------------------------------------------------------------------------------

# Compile model (once)
model_code <- cmdstan_model("model_bycand.stan")

# Candidates are estimated in parallel, n_workers at a time (4 chains each); the
# Stan output of each candidate is written to model_output/logs/
n_workers <- max(1, floor(parallel::detectCores() / 4))
dir.create("model_output/logs", showWarnings = FALSE)

# Warm start from the previous estimation of each candidate (shorter warmup);
# set to FALSE to re-estimate every candidate from scratch
warm_start <- TRUE
dir.create("model_output/warmstart", showWarnings = FALSE)

estimate_candidate <- function(i) {

# Keep data for one candidate
data_i <- data %>%
  filter(id_candidate == i) %>%
  arrange(id_scen) %>%
  group_by(id_poll) %>% mutate(id_poll = cur_group_id()) %>% ungroup() %>% 
  group_by(id_house) %>% mutate(id_house = cur_group_id()) %>% ungroup()

# Rounding intervals: the published value is the rounded version of a latent
# share, whose probability is integrated over [lo, hi] in the likelihood
#   lik_type 0: fine rounding (0.01 or 0.1 point), density at the midpoint x width
#   lik_type 1: 0.5 or 1 point rounding, quadrature over the interval
#   lik_type 2: truncated values ("< 1 %", "-"), interval starting at 0
half_w  <- c(0.00005, 0.0005, 0.0025, 0.005)[pmin(data_i$rounding_ind, 3) + 1]
trunc_u <- c(`4` = 0.01, `5` = 0.015, `6` = 0.005)
is_tr   <- data_i$rounding_ind >= 4
lo_i    <- ifelse(is_tr, 0, pmax(0, data_i$vshare_raw - half_w))
hi_i    <- ifelse(is_tr, trunc_u[as.character(data_i$rounding_ind)], data_i$vshare_raw + half_w)
lik_i   <- ifelse(is_tr | lo_i <= 0, 2L, ifelse(data_i$rounding_ind <= 1, 0L, 1L))

# Restrict the random walk to the candidate's observation period: day 1 is the
# first fieldwork day of the first poll testing the candidate, and the last day
# is the end of the most recent poll (all candidates). This changes nothing for
# candidates tested since February 26 (date_offset = 0)
date_offset <- min(data_i$id_date_start) - 1
data_i <- data_i %>%
  mutate(
    id_date     = id_date - date_offset,
    id_date_end = id_date_end - date_offset
  )
D_i <- max(data$id_date_end) - date_offset

# Scenario dummies for this candidate: keep those that vary in the
# candidate's data (e.g. d_attal_only is always 0 for Philippe, always 1 or 0
# with d_attal_plus for Attal), center them, and center the reference scenario
# accordingly
x_ref_raw <- ref_scenario(i)
X_raw     <- as.matrix(data_i[, scen_dummies])
keep      <- apply(X_raw, 2, function(x) length(unique(x)) > 1)
if (i == 11) keep["d_attal_only"] <- FALSE # collinear with d_attal_plus in Attal's data
X_raw     <- X_raw[, keep, drop = FALSE]
X_means   <- colMeans(X_raw)
X_scen    <- sweep(X_raw, 2, X_means)
x_ref     <- x_ref_raw[colnames(X_raw)] - X_means
dummies_i <- paste(colnames(X_scen), collapse = ", ")

# Time-varying scenario effects (Lisnard, Attal): the effect of these dummies
# changes linearly over time, gamma being the effect on the most recent day and
# delta its change per 30 days. Before the first poll in which the dummy equals 1
# for this candidate, the effect is held at its value on that day
time_dummies <- intersect(c("d_lisnard", "d_attal_only", "d_attal_plus"), colnames(X_scen))
s_day <- function(d, k) pmax(d - D_i, min(data_i$id_date[X_raw[, k] == 1]) - D_i) / 30
XT_i  <- sapply(time_dummies, function(k) X_scen[, k] * s_day(data_i$id_date, k))
XT_ref <- sapply(time_dummies, function(k) x_ref[k] * s_day(1:D_i, k))
XT_i   <- matrix(XT_i, nrow = nrow(X_scen))
XT_ref <- matrix(XT_ref, nrow = D_i)

# Random walk: one node every week (day 1, 8, 15, ...), the last node falling
# on or after the most recent day; daily values are linearly interpolated
# between two nodes
W_i   <- ceiling((D_i - 1) / 7) + 1
nodes <- 1 + 7 * (0:(W_i - 1))
S_i   <- sapply(1:D_i, function(d) pmax(0, 1 - abs(d - nodes) / 7))

# Gather data to feed the model
data_model <- list(
  N               = nrow(data_i),
  id_cand         = i,
  tot_eff         = data_i$tot_eff,
  lo              = unname(lo_i),
  hi              = unname(hi_i),
  lik_type        = as.integer(lik_i),
  id_date         = data_i$id_date,
  id_poll         = data_i$id_poll,
  P               = length(unique(data_i$id_poll)),
  id_house        = data_i$id_house,
  F               = length(unique(data_i$id_house)),
  U               = as.matrix(data_i[, c("unsure_1", "unsure_2")]),
  K               = ncol(X_scen),
  X               = X_scen,
  x_ref           = as.vector(x_ref),
  K_t             = length(time_dummies),
  XT              = XT_i,
  XT_ref          = XT_ref,
  W               = W_i,
  D               = D_i,
  S               = matrix(S_i, nrow = W_i),
  sigma_scale     = 0.1 # Half-normal prior on the weekly innovations (logit scale)
)

# Keys identifying polls, houses and scenario dummies across updates (the
# within-candidate indices change when polls are added)
poll_keys  <- data_i %>%
  distinct(id_poll, house, poll_type, year, month_start, day_start, month_end, day_end) %>%
  arrange(id_poll) %>%
  transmute(key = paste(house, poll_type, year, month_start, day_start, month_end, day_end)) %>%
  pull(key)
house_keys <- data_i %>% distinct(id_house, house) %>% arrange(id_house) %>% pull(house)
gamma_keys <- colnames(X_scen)
delta_keys <- time_dummies
remap <- function(old_vals, old_keys, new_keys, fill) {
  v <- if (is.null(old_vals)) rep(NA_real_, length(new_keys)) else unname(old_vals)[match(new_keys, old_keys)]
  v[is.na(v)] <- fill
  v
}
extend <- function(old_vals, n, fill) c(old_vals, rep(fill, n - length(old_vals)))[1:n]

# Warm start: if the previous estimation of this candidate is available (same
# first day), its last draws, adapted step size and inverse metric are used to
# start the chains, so that a short warmup suffices; new weeks, polls, houses or
# scenario dummies start at 0 (inverse metric: median of their block).
# Otherwise (first estimation, warm_start = FALSE), cold start: the candidate's
# average level, a flat trajectory and a small volatility (Stan's default
# initialization can leave chains stuck in implausible regions)
warm_file <- paste0("model_output/warmstart/candidate_", i, ".rds")
warm <- if (warm_start && file.exists(warm_file)) readRDS(warm_file) else NULL
if (!is.null(warm) && (warm$date_offset != date_offset || warm$W > W_i)) warm <- NULL
if (!is.null(warm)) {
  med <- function(x, default = 1) if (length(x) > 0) median(x) else default
  im  <- warm$inv_metric
  inv_metric_i <- c(
    im$alpha_1,
    extend(im$z, W_i - 1, med(im$z)),
    im$sigma,
    remap(im$mu, warm$poll_keys, poll_keys, med(im$mu)),
    remap(im$lambda, warm$house_keys, house_keys, med(im$lambda)),
    im$beta, im$nu,
    remap(im$gamma, warm$gamma_keys, gamma_keys, med(im$gamma)),
    remap(im$delta, warm$delta_keys, delta_keys, med(im$gamma)),
    im$tau_mu, im$tau_lambda
  )
  init_i <- lapply(warm$last_draws, function(ld) list(
    alpha_1    = ld$alpha_1,
    z          = extend(ld$z, W_i - 1, 0),
    sigma      = ld$sigma,
    mu         = remap(ld$mu, warm$poll_keys, poll_keys, 0),
    lambda     = remap(ld$lambda, warm$house_keys, house_keys, 0),
    tau_mu     = ld$tau_mu,
    tau_lambda = ld$tau_lambda,
    beta       = ld$beta,
    nu         = ld$nu,
    gamma      = remap(ld$gamma, warm$gamma_keys, gamma_keys, 0),
    delta      = remap(ld$delta, warm$delta_keys, delta_keys, 0)
  ))
} else {
  init_level <- qlogis(min(max(mean(data_i$vshare_raw), 0.005), 0.6))
  init_i <- function() list(
    alpha_1    = init_level + rnorm(1, 0, 0.1),
    z          = rnorm(W_i - 1, 0, 0.1),
    sigma      = runif(1, 0.02, 0.08),
    mu         = rnorm(data_model$P, 0, 0.1),
    lambda     = rnorm(data_model$F, 0, 0.1),
    tau_mu     = runif(1, 0.05, 0.2),
    tau_lambda = runif(1, 0.05, 0.2),
    beta       = rnorm(2, 0, 0.1),
    nu         = rnorm(2, 0, 0.01),
    gamma      = rnorm(data_model$K, 0, 0.1),
    delta      = rnorm(data_model$K_t, 0, 0.01)
  )
}

# Estimate model (Stan output to the candidate's log file)
set.seed(94837 + i)
log_file <- paste0("model_output/logs/candidate_", i, ".log")
cat("Candidate", i, "- started", format(Sys.time(), "%H:%M"),
    ifelse(is.null(warm), "(cold start)", "(warm start)"),
    "- scenario dummies:", dummies_i, "\n")
sink(log_file); on.exit(sink(), add = TRUE)
out_dir <- file.path(tempdir(), paste0("candidate_", i))
dir.create(out_dir, showWarnings = FALSE)
estimated_model <- model_code$sample(
  output_dir      = out_dir,
  data            = data_model,
  init            = init_i,
  seed            = 94837,
  chains          = 4,
  parallel_chains = 4,
  iter_warmup     = if (is.null(warm)) 1000 else 300,
  iter_sampling   = 1000,
  step_size       = if (is.null(warm)) NULL else warm$step_size,
  inv_metric      = if (is.null(warm)) NULL else inv_metric_i,
  adapt_delta     = .99,
  max_treedepth   = 15,
  refresh         = 500,
  save_warmup     = FALSE
)

# Get posterior draws
model_draws <- estimated_model$draws(variables = "prob", format = "draws_df")
saveRDS(model_draws, file = paste0("model_output/model_aggregator_", i, ".rds"))

# Save the state needed for a warm start at the next update: last draw of each
# chain, adapted step size and inverse metric (averaged over chains), split by
# parameter block (in the order of the parameters block of the Stan model)
sizes  <- c(alpha_1 = 1, z = W_i - 1, sigma = 1, mu = data_model$P, lambda = data_model$F,
            beta = 2, nu = 2, gamma = data_model$K, delta = data_model$K_t, tau_mu = 1, tau_lambda = 1)
blocks <- rep(names(sizes), sizes)
im_avg <- Reduce(`+`, estimated_model$inv_metric(matrix = FALSE)) / 4
stopifnot(length(im_avg) == sum(sizes))
pars    <- names(sizes)[sizes > 0]
dd      <- estimated_model$draws(variables = pars, format = "draws_df")
last    <- sapply(sort(unique(dd$.chain)), function(ch) max(which(dd$.chain == ch)))
dm      <- posterior::as_draws_matrix(dd)
last_draws <- lapply(last, function(r) {
  v <- setNames(as.numeric(dm[r, ]), colnames(dm))
  setNames(lapply(names(sizes), function(p)
    unname(as.numeric(v[grepl(paste0("^", p, "(\\[|$)"), names(v))]))), names(sizes))
})
saveRDS(list(
  date_offset = date_offset, W = W_i,
  poll_keys = poll_keys, house_keys = house_keys, gamma_keys = gamma_keys, delta_keys = delta_keys,
  step_size   = mean(estimated_model$metadata()$step_size_adaptation),
  inv_metric  = split(unname(im_avg), factor(blocks, levels = names(sizes))),
  last_draws  = last_draws
), file = warm_file)

# Summary of sampler diagnostics
diag_i <- estimated_model$diagnostic_summary(quiet = TRUE)
sink()
on.exit()
cat("Candidate", i, "- done", format(Sys.time(), "%H:%M"),
    "- divergences:", sum(diag_i$num_divergent),
    "- max treedepth hits:", sum(diag_i$num_max_treedepth),
    "- min E-BFMI:", round(min(diag_i$ebfmi), 2), "\n")
invisible(i)

}

# Estimate all candidates (the slowest first, to balance the load)
est_order <- est_candidates[order(table(factor(data$id_candidate, levels = est_candidates)), decreasing = TRUE)]
res <- parallel::mclapply(est_order, function(i) try(estimate_candidate(i)),
                          mc.cores = n_workers, mc.preschedule = FALSE)
failed <- est_order[sapply(res, inherits, "try-error")]
if (length(failed) > 0) stop("Estimation failed for candidate(s): ", paste(failed, collapse = ", "),
                             "\n", paste(unlist(res[sapply(res, inherits, "try-error")]), collapse = "\n"))



# GENERATE GRAPHS ---------------------------------------------------------------------------------------


## Get estimates ----

spline_draws <- bind_cols(lapply(est_candidates, function(c) get_draws(candidate = c)))



## Evolution plot ----

### Prepare table for plot

# Calculate statistics of interest
plot_spline_estimates <- apply(
  spline_draws, 2, 
  function(x) c(
    hdi(x), 
    hdi(x, .9), 
    hdi(x, .8), 
    hdi(x, .5), 
    median(x)
  )
) %>%
  t() %>% 
  as.data.frame()

# Rename names and columns
names(plot_spline_estimates) <- c("lower95", 
                                  "upper95", 
                                  "lower90", 
                                  "upper90", 
                                  "lower80", 
                                  "upper80", 
                                  "lower50", 
                                  "upper50", 
                                  "median")
plot_spline_estimates$coef <- row.names(plot_spline_estimates)

# Name estimates: identify the date and candidate associated with each estimate
candidate_names <- c(
  "1" = "Nathalie Arthaud", "2" = "Jean-Luc Mélenchon", "3" = "Fabien Roussel",
  "4" = "Marine Tondelier", "5" = "Raphaël Glucksmann", "6" = "Édouard Philippe",
  "7" = "Bruno Retailleau", "8" = "Nicolas Dupont-Aignan", "9" = "Marine Le Pen",
  "10" = "Éric Zemmour", "11" = "Gabriel Attal", "12" = "David Lisnard",
  "13" = "Dominique de Villepin", "14" = "Teddy Riner"
)
candidate_labels <- c(
  "1" = "Arthaud", "2" = "Mélenchon", "3" = "Roussel", "4" = "Tondelier",
  "5" = "Glucksmann", "6" = "Philippe", "7" = "Retailleau", "8" = "Dupont-Aignan",
  "9" = "Le Pen", "10" = "Zemmour", "11" = "Attal", "12" = "Lisnard",
  "13" = "Villepin", "14" = "Riner"
)

# First date at which each candidate was tested (day 1 of the candidate's spline)
first_date <- data %>% 
  group_by(id_candidate) %>% 
  summarise(first_date = as.Date(min(id_date_start) - 1, origin = as.Date("2026-02-26")))

plot_spline_estimates <- plot_spline_estimates %>%
  mutate(
    id_candidate = as.numeric(sub(".*,([0-9]+)\\]$", "\\1", coef)),
    day = as.numeric(sub("^prob\\[([0-9]+),.*", "\\1", coef)),
    label_candidate = as.factor(candidate_labels[as.character(id_candidate)]),
    candidate = as.factor(candidate_names[as.character(id_candidate)])
  ) %>% 
  left_join(first_date, by = "id_candidate") %>% 
  mutate(date = first_date + (day - 1)) # The spline starts at the candidate's first poll



## Graph settings ----

# Fonts: ITC Franklin Gothic, declared under the same family names for both devices:
#   - systemfonts/ragg (PNG files), with tabular figures
#   - quartz (PDF files): CoreText gives proper letter spacing, unlike cairo_pdf at small sizes
#   "franklin":    plain = Book, bold = Demi
#   "franklinmed": plain = Medium, bold = Heavy
font_book <- "franklin"
font_med  <- "franklinmed"
local({
  f <- systemfonts::system_fonts()
  path <- function(style) {
    x <- f[f$family == "ITC Franklin Gothic Std" & f$style == style, ][1, ]
    list(x$path, x$index)
  }
  tab <- systemfonts::font_feature(numbers = c("lining", "tabular"))
  systemfonts::register_font(font_book, plain = path("Book"), bold = path("Demi"), features = tab)
  systemfonts::register_font(font_med,  plain = path("Medium"), bold = path("Heavy"), features = tab)
  systemfonts::register_font("Franklin Demi (measure)", plain = path("Demi"))  # to measure bold labels
})
quartzFonts(
  franklin    = c("ITCFranklinGothicStd-Book", "ITCFranklinGothicStd-Demi",
                  "ITCFranklinGothicStd-BookIt", "ITCFranklinGothicStd-DemiIt"),
  franklinmed = c("ITCFranklinGothicStd-Med", "ITCFranklinGothicStd-Hvy",
                  "ITCFranklinGothicStd-MedIt", "ITCFranklinGothicStd-HvyIt")
)

# Dates
last_date     <- max(plot_spline_estimates$date)
election_date <- as.Date("2027-04-18")
update_date   <- trimws(format(Sys.Date(), "%e %B %Y"))
last_date_lab <- trimws(format(last_date, "%e %B %Y"))

# French number format
fr_pct <- function(x, digits = 1) paste0(formatC(x, format = "f", digits = digits, decimal.mark = ","), " %")

# Party colours
party_colors <- c(
  "Nathalie Arthaud"      = "#8E1F2F",
  "Jean-Luc Mélenchon"    = "#CF3A4B",
  "Fabien Roussel"        = "#C2185B",
  "Marine Tondelier"      = "#2E9A5A",
  "Raphaël Glucksmann"    = "#E07B39",
  "Édouard Philippe"      = "#3D85C6",
  "Gabriel Attal"         = "#E0A91F",
  "David Lisnard"         = "#7FA0C4",
  "Bruno Retailleau"      = "#1F4E8C",
  "Nicolas Dupont-Aignan" = "#5C5C5C",
  "Marine Le Pen"         = "#1B2A4A",
  "Éric Zemmour"          = "#7A5230",
  "Dominique de Villepin" = "#7B5EA7",
  "Teddy Riner"           = "#2A9D9A"
)

# Mix a colour with white (p = share of the original colour)
tint <- function(col, p) {
  rgb_col <- grDevices::col2rgb(col) / 255
  out <- p * rgb_col + (1 - p) * 1
  grDevices::rgb(out[1, ], out[2, ], out[3, ])
}

# Darker version of a party colour, legible as text
text_color <- function(col) {
  rgb_col <- grDevices::col2rgb(col) / 255
  l <- 0.2126 * rgb_col[1, ] + 0.7152 * rgb_col[2, ] + 0.0722 * rgb_col[3, ]
  k <- ifelse(l > .45, .62, ifelse(l > .3, .85, 1))
  grDevices::rgb(rgb_col[1, ] * k, rgb_col[2, ] * k, rgb_col[3, ] * k)
}

# Ink colours
ink_1    <- "#111111"
ink_2    <- "#555555"
ink_3    <- "#8C8C8C"
grid_col <- "#E4E4E4"
base_col <- "#3A3A3A"

# Source note
source_text <- paste0(
  "Source : enquêtes Cluster17, Elabe, Harris Interactive, Ifop, Ipsos-BVA, Odoxa, OpinionWay, Verian et YouGov ",
  "réalisées depuis février 2026 (rapports d'enquête publiés sur le site de la Commission des sondages), agrégées ",
  "à l'aide d'un modèle bayésien tenant compte des principales caractéristiques des enquêtes. Estimations pour ",
  "un scénario où Édouard Philippe, Bruno Retailleau, David Lisnard, Dominique de Villepin et Teddy Riner sont ",
  "candidats, et Marine Tondelier ne l'est pas. Gabriel Attal : scénario où il est candidat à la place d'Édouard Philippe. ",
  "Dernière mise à jour : ", update_date, "."
)

# Latest estimates, highest first
latest <- plot_spline_estimates %>%
  filter(date == last_date) %>%
  mutate(across(c(median, starts_with("lower"), starts_with("upper")), ~ .x * 100)) %>%
  arrange(desc(median)) %>%
  mutate(
    short = candidate_labels[as.character(id_candidate)],
    value = fr_pct(median)
  )
cand_order <- as.character(latest$candidate)

# Month labels, with the year on the first month and on January
month_labels <- function(x) {
  x <- as.Date(x)
  lab <- sub("\\.$", "", format(x, "%b"))
  first <- !is.na(x) & seq_along(x) == min(which(!is.na(x)))
  add_year <- !is.na(x) & (format(x, "%m") == "01" | first)
  ifelse(add_year, paste0(lab, "\n", format(x, "%Y")), lab)
}

# Spread label positions vertically so that they are at least `gap` apart
spread_labels <- function(y, gap, lo = -Inf, hi = Inf) {
  o <- order(y); z <- y[o]
  for (iter in 1:200) {
    moved <- FALSE
    for (i in seq_along(z)[-1]) {
      d <- z[i] - z[i - 1]
      if (d < gap) { shift <- (gap - d) / 2; z[i] <- z[i] + shift; z[i - 1] <- z[i - 1] - shift; moved <- TRUE }
    }
    z <- pmin(pmax(z, lo), hi)
    if (!moved) break
  }
  out <- numeric(length(y)); out[o] <- z; out
}

# Common theme
theme_polls <- function() {
  theme_minimal(base_family = font_book, base_size = 9) +
    theme(
      plot.background    = element_rect(fill = "white", color = NA),
      panel.grid         = element_blank(),
      axis.title         = element_blank(),
      axis.text          = element_text(color = ink_3, size = 7.5),
      plot.title         = element_text(face = "bold", size = 14, color = ink_1, lineheight = 1.05,
                                        margin = margin(b = 4)),
      plot.subtitle      = element_text(size = 9.3, color = ink_2, lineheight = 1.25, margin = margin(b = 12)),
      plot.caption       = element_text(size = 6.4, color = ink_3, hjust = 0, lineheight = 1.3,
                                        margin = margin(t = 12)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      legend.position    = "none",
      plot.margin        = margin(16, 16, 10, 16)
    )
}

# Export as PNG (ragg, 400 dpi) and PDF (quartz, fonts embedded)
save_graph <- function(p, name, width, height) {
  ggsave(paste0(name, ".png"), p, width = width, height = height, dpi = 400,
         device = ragg::agg_png, bg = "white")
  quartz(type = "pdf", file = paste0(name, ".pdf"), width = width, height = height, bg = "white")
  print(p)
  invisible(dev.off())
}

# Plot sizes (inches)
evo_size  <- c(7.5, 5)
inst_size <- c(6.6, 4.4) # same 3:2 aspect ratio as the evolution plot



## Evolution plot: create and export ----

x_min    <- min(plot_spline_estimates$date) - 20  # room for the inline y labels
x_max    <- last_date + 95
x_name   <- last_date + 9
y_breaks <- seq(10, 40, 10)
label_size <- 2.75
value_size <- 2.4

# Label positions: name (bold), then value right after it
days_per_in <- as.numeric(x_max - x_min) / (evo_size[1] - 32 / 72)
name_width  <- systemfonts::string_width(latest$short, family = "Franklin Demi (measure)",
                                         size = label_size * .pt, res = 72) / 72
evo_labels <- latest %>%
  mutate(
    y_lab = spread_labels(median, gap = 1.75, lo = 1.1),
    x_val = x_name + (name_width * 1.06 + .045) * days_per_in,  # small margin for rendering differences
    col   = text_color(party_colors[as.character(candidate)])
  )

poll_plot <- ggplot(plot_spline_estimates, aes(x = date)) +

  # Grid and inline y labels
  geom_hline(yintercept = y_breaks, color = grid_col, linewidth = .25) +
  annotate("text", x = x_min, y = y_breaks + .5, label = ifelse(y_breaks == 40, "40 %", y_breaks),
           family = font_book, size = 2.6, color = ink_3, hjust = 0, vjust = 0) +
  geom_hline(yintercept = 0, color = base_col, linewidth = .35) +

  # Latest poll
  annotate("segment", x = last_date, xend = last_date, y = 0, yend = 41.5, color = "#BDBDBD", linewidth = .25) +
  annotate("text", x = last_date - 3, y = 41.5, label = paste("Dernier sondage :", last_date_lab),
           family = font_book, size = 2.5, color = ink_2, hjust = 1, vjust = 1) +

  # Medians (main candidates drawn last, on top)
  lapply(rev(cand_order), function(cand) {
    geom_line(data = plot_spline_estimates %>% filter(candidate == cand), aes(y = median * 100),
              color = party_colors[cand], linewidth = .7, lineend = "round")
  }) +
  geom_point(data = latest, aes(y = median, fill = candidate), shape = 21, size = 1.6,
             color = "white", stroke = .6) +

  # Labels
  geom_segment(data = evo_labels, aes(x = last_date + 3, xend = x_name - 2, y = median, yend = y_lab),
               color = "#C8C8C8", linewidth = .2) +
  geom_text(data = evo_labels, aes(x = x_name, y = y_lab - .42, label = short, color = I(col)),
            family = font_book, fontface = "bold", size = label_size, hjust = 0, vjust = 0) +
  geom_text(data = evo_labels, aes(x = x_val, y = y_lab - .42, label = value, color = I(col)),
            family = font_book, size = value_size, hjust = 0, vjust = 0) +

  scale_fill_manual(values = party_colors) +
  scale_x_date(breaks = seq(as.Date("2026-03-01"), last_date, by = "1 month"),
               labels = month_labels, expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  coord_cartesian(xlim = c(x_min, x_max), ylim = c(0, 42), clip = "off") +
  labs(
    title = "Intentions de vote au premier tour de la présidentielle 2027",
    subtitle = paste0("Estimation de l'agrégateur (médiane des distributions a posteriori), en % des suffrages exprimés.\n",
                      "Premier tour le ", trimws(format(election_date, "%e %B %Y")), "."),
    caption = str_wrap(source_text, 165)
  ) +
  theme_polls() +
  theme(
    axis.text.y  = element_blank(),
    axis.ticks.x = element_line(color = base_col, linewidth = .25),
    axis.ticks.length.x = unit(2.5, "pt"),
    axis.text.x  = element_text(margin = margin(t = 3), lineheight = 1.1)
  )

save_graph(poll_plot, "polls_france27_evolution", evo_size[1], evo_size[2])



## Current estimate plot: create and export ----

inst <- latest %>% mutate(row = rev(seq_len(n())))
n_c  <- nrow(inst)
x_breaks <- seq(0, 40, 10)

# Key for the four credible intervals, below the x axis, right-aligned on the panel's right edge (x = 42)
key_x <- 42 - 2.4 - 3.1 * (3:0)
key   <- tibble(xmin = key_x, xmax = key_x + 2.4, p = c(.85, .6, .4, .22),
                lab = c("50 %", "80 %", "90 %", "95 %"))
band <- function(lo, hi, p) {
  geom_linerange(aes(xmin = .data[[lo]], xmax = .data[[hi]],
                     color = I(tint(party_colors[as.character(candidate)], p))), linewidth = 2.6)
}

inst_plot <- inst %>%
  ggplot(aes(y = row)) +

  # Grid, baseline and x labels
  annotate("segment", x = x_breaks[-1], xend = x_breaks[-1], y = .5, yend = n_c + .5,
           color = grid_col, linewidth = .25) +
  annotate("segment", x = 0, xend = 0, y = .5, yend = n_c + .5, color = base_col, linewidth = .35) +
  annotate("text", x = x_breaks, y = .3, label = ifelse(x_breaks == 40, "40 %", x_breaks),
           family = font_book, size = 2.6, color = ink_3, vjust = 1) +

  # Credible intervals, medians and values
  band("lower95", "upper95", .22) +
  band("lower90", "upper90", .40) +
  band("lower80", "upper80", .60) +
  band("lower50", "upper50", .85) +
  geom_point(aes(x = median, fill = candidate), shape = 21, size = 2.3, color = "white", stroke = .7) +
  geom_text(aes(x = upper95 + .6, label = value), family = font_book, fontface = "bold", size = 2.85,
            color = ink_1, hjust = 0) +

  # Key
  annotate("rect", xmin = key$xmin, xmax = key$xmax, ymin = -.62, ymax = -.42,
           fill = ink_2, alpha = key$p) +
  annotate("text", x = (key$xmin + key$xmax) / 2, y = -.76, label = key$lab,
           family = font_book, size = 2.2, color = ink_2, vjust = 1) +
  annotate("text", x = key_x[1] - .6, y = -.52, label = "Intervalles de crédibilité",
           family = font_book, size = 2.2, color = ink_2, hjust = 1) +

  scale_fill_manual(values = party_colors) +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(breaks = inst$row, labels = as.character(inst$candidate),
                     expand = expansion(add = c(.95, .55))) +
  coord_cartesian(xlim = c(0, 42), clip = "off") +
  labs(
    title = "Intentions de vote au premier tour de la présidentielle 2027",
    subtitle = paste0("Estimation de l'agrégateur au ", last_date_lab, ", en % des suffrages exprimés."),
    caption = str_wrap(source_text, 140)
  ) +
  theme_polls() +
  theme(
    plot.subtitle = element_text(size = 9.3, color = ink_2, lineheight = 1.25, margin = margin(b = 2)),
    plot.caption  = element_text(size = 6.4, color = ink_3, hjust = 0, lineheight = 1.3, margin = margin(t = 2)),
    axis.text.x = element_blank(),
    axis.text.y = element_text(family = font_med, size = 8.6, color = ink_1, margin = margin(r = 7))
  )

save_graph(inst_plot, "polls_france27_latest", inst_size[1], inst_size[2])



# EXPORT FOR THE WEB PAGE ------------------------------------------------------------------------------

# Daily medians and credible intervals of each candidate (in points), read by the
# interactive page www.flavienganter.com/presidentielle-2027/ (one list per field
# to keep the file small; candidates sorted by their latest median)
dir.create("web", showWarnings = FALSE)
web_pct <- function(x) round(x * 100, 2)   # 0.01 point: smooth lines (the page shows 0.1)
web_candidates <- lapply(latest$id_candidate, function(id) {
  s <- plot_spline_estimates %>% filter(id_candidate == id) %>% arrange(date) %>%
    # HDIs are computed level by level: force them to nest (differences of ~0.01 point)
    mutate(lower50 = pmin(lower50, median),  upper50 = pmax(upper50, median),
           lower80 = pmin(lower80, lower50), upper80 = pmax(upper80, upper50),
           lower90 = pmin(lower90, lower80), upper90 = pmax(upper90, upper80),
           lower95 = pmin(lower95, lower90), upper95 = pmax(upper95, upper90))
  name <- candidate_names[[as.character(id)]]
  list(
    id = id, name = name, short = candidate_labels[[as.character(id)]],
    color = unname(party_colors[name]),
    series = list(
      date = format(s$date, "%Y-%m-%d"), median = web_pct(s$median),
      lo50 = web_pct(s$lower50), hi50 = web_pct(s$upper50),
      lo80 = web_pct(s$lower80), hi80 = web_pct(s$upper80),
      lo90 = web_pct(s$lower90), hi90 = web_pct(s$upper90),
      lo95 = web_pct(s$lower95), hi95 = web_pct(s$upper95)
    )
  )
})
jsonlite::write_json(
  list(
    meta = list(
      last_poll = format(last_date, "%Y-%m-%d"),
      updated   = format(Sys.Date(), "%Y-%m-%d"),
      checked   = format(Sys.Date(), "%Y-%m-%d"), # Last check for new polls (also changed without re-estimating)
      houses    = c("Cluster17", "Elabe", "Harris Interactive", "Ifop", "Ipsos-BVA", "Odoxa",
                    "OpinionWay", "Verian", "YouGov"),
      scenario  = list(
        fr = paste0("Les estimations portent sur un scénario où Édouard Philippe, Bruno Retailleau, David Lisnard, ",
                    "Dominique de Villepin et Teddy Riner sont candidats, et Marine Tondelier ne l’est pas. ",
                    "Les estimations de Gabriel Attal portent sur un scénario où il est candidat à la place d’Édouard Philippe."),
        en = paste0("The estimates are for a scenario in which Édouard Philippe, Bruno Retailleau, David Lisnard, ",
                    "Dominique de Villepin and Teddy Riner run, and Marine Tondelier does not. ",
                    "Gabriel Attal’s estimates are for a scenario in which he runs instead of Édouard Philippe.")
      )
    ),
    candidates = web_candidates
  ),
  "web/estimates.json", auto_unbox = TRUE, digits = NA
)
