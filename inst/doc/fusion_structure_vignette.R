## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----setup--------------------------------------------------------------------
library(fetwfe)

## ----eval = FALSE-------------------------------------------------------------
# fetwfe(..., fusion_structure = "cohort")       # the default
# fetwfe(..., fusion_structure = "event_study")  # fuse across cohorts at each event time

## ----eval = FALSE-------------------------------------------------------------
# # event-time SUMMARY of a default (cohort-penalized) fit:
# eventStudy(fetwfe(..., fusion_structure = "cohort"))
# 
# # cohort SUMMARY of an event-study-penalized fit:
# simultaneousCIs(fetwfe(..., fusion_structure = "event_study"), family = "cohort")

## -----------------------------------------------------------------------------
G <- 6L
T <- 9L
d <- 1L
N <- 400L

# Generate truth that is sparse in the event-study basis directly, with
# fusion_structure = "event_study", at seed 23 (see the note after the plot);
# density 0.25 keeps the truth genuinely sparse in the event-study basis.
coefs <- genCoefs(
  G = G, T = T, d = d, density = 0.25, eff_size = 2, seed = 23,
  fusion_structure = "event_study"
)

# Locate the treatment-effect block tau_{g, t} (cohort-major order).
cohort_times <- getTes(coefs)$cohort_times # each cohort's first treated period
n_k <- T - cohort_times + 1 # number of post-treatment effects per cohort
num_treats <- sum(n_k)
base_cols <- G + (T - 1) + d + d * G + d * (T - 1) # fixed effects + covariate terms
# `fetwfe()` reports these positions as an integer vector, so build `treat_inds`
# as an integer too (the `base_cols` arithmetic above is double-typed) -- this
# keeps the `identical()` cross-check below exact rather than tripping on storage
# mode.
treat_inds <- as.integer(base_cols + seq_len(num_treats)) # the tau block

# Event time (time since treatment) of each tau, in the same order.
event_time <- unlist(lapply(n_k, function(nk) 0:(nk - 1)))

# The true per-cell treatment effects, generated natively (not hand-built).
true_te <- coefs$beta[treat_inds]

sim <- simulateData(coefs, N = N, sig_eps_sq = 1, sig_eps_c_sq = 0.5, seed = 23)

## ----message = FALSE, warning = FALSE-----------------------------------------
fit_cohort <- fetwfeWithSimulatedData(sim)
fit_event <- fetwfeWithSimulatedData(
  sim,
  fusion_structure = "event_study"
)

# The positions we wrote the truth to are exactly the ones fetwfe() reports as
# the treatment effects, so we can compare estimates to the truth cell by cell.
stopifnot(identical(treat_inds, fit_cohort$treat_inds))

## -----------------------------------------------------------------------------
mse <- function(fit) mean((fit$beta_hat[treat_inds] - true_te)^2)
errs <- c(cohort = mse(fit_cohort), event_study = mse(fit_event))
round(errs, 3)

## ----echo = FALSE-------------------------------------------------------------
pct <- round(100 * (1 - errs[["event_study"]] / errs[["cohort"]]))

## ----eval = requireNamespace("ggplot2", quietly = TRUE) && requireNamespace("dplyr", quietly = TRUE), fig.width = 7, fig.height = 4.5----
library(ggplot2)
library(dplyr)

profiles <- dplyr::bind_rows(
  as.data.frame(eventStudy(fit_cohort)) |>
    dplyr::mutate(structure = "cohort (default)"),
  as.data.frame(eventStudy(fit_event)) |>
    dplyr::mutate(structure = "event_study")
)
# True profile per event time: the mean of the natively generated tau at each
# event time (the truth is event-study-sparse, not a clean formula line).
truth <- aggregate(
  estimate ~ event_time,
  data = data.frame(event_time = event_time, estimate = true_te),
  FUN = mean
)

ggplot(profiles, aes(event_time, estimate, color = structure, fill = structure)) +
  geom_ribbon(aes(ymin = ci_low, ymax = ci_high), alpha = 0.15, color = NA) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.6) +
  geom_line(
    data = truth, aes(event_time, estimate),
    color = "black", linetype = "dashed", inherit.aes = FALSE
  ) +
  labs(
    title = "Recovering an event-time treatment-effect profile",
    subtitle = "dashed black = true event-time profile (mean generated tau by event time)",
    x = "event time (periods since treatment)",
    y = "treatment effect",
    color = "fusion_structure", fill = "fusion_structure"
  ) +
  theme_minimal()

## ----message = FALSE, warning = FALSE-----------------------------------------
# first_inds in the same cohort-major order the matrix must follow: cohort 1
# starts at row 1, and each later cohort starts after the previous cohort's
# block (of size n_k).
first_inds <- cumsum(c(1, head(n_k, -1)))
first_inds # the 1-based starting row of each cohort's first effect

# A within-cohort backward-differences D_N: penalize each cohort's first effect
# directly (toward zero) and every later effect toward its within-cohort
# predecessor. (theta_i = beta_i - beta_{i-1} within a cohort; theta = beta at
# each cohort's first effect.) This is one transparent, hand-built example; any
# invertible num_treats x num_treats matrix in this row order is accepted.
D_N <- diag(num_treats)
for (k in seq_along(first_inds)) {
  start <- first_inds[k]
  end <- if (k < length(first_inds)) first_inds[k + 1] - 1 else num_treats
  if (end > start) {
    for (i in (start + 1):end) {
      D_N[i, i - 1] <- -1
    }
  }
}

fit_custom <- fetwfeWithSimulatedData(
  sim,
  fusion_matrix = D_N
)

# A finite, well-formed fit; the custom block was used throughout.
fit_custom$att_hat

## ----warning = TRUE-----------------------------------------------------------
# A near-singular (but invertible) D_N: estimation proceeds, with a heads-up.
near_singular <- diag(num_treats)
near_singular[1, 1] <- 1e-12
fit_warned <- tryCatch(
  fetwfeWithSimulatedData(sim, fusion_matrix = near_singular),
  warning = function(w) conditionMessage(w)
)
# The warning message (estimation still succeeds if you allow the warning):
cat(fit_warned)

