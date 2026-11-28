# ZOIB models (specification v2), one per cohort

# Libraries ---------------------------------------------------------------

library(tidyverse)
library(brms)

set.seed(20261114)

# Data --------------------------------------------------------------------

source(here::here("R", "load_data.R"))

# Unit scale for the beta model; students with both grades only

dat_2025 <- df_long |>
  group_by(student_id) |>
  filter(!anyNA(grade)) |>
  ungroup() |>
  mutate(grade = grade / 10)

dat_2026 <- df_long_2026 |>
  group_by(student_id) |>
  filter(!anyNA(grade)) |>
  ungroup() |>
  mutate(grade = grade / 10)

stopifnot(
  n_distinct(dat_2025$student_id) == 1537, nrow(dat_2025) == 2 * 1537,
  n_distinct(dat_2026$student_id) == 1706, nrow(dat_2026) == 2 * 1706,
  n_distinct(dat_2025$univ) == 13, n_distinct(dat_2026$univ) == 13,
  # the reason coi can be fixed at 1: no observation at the lower boundary
  all(dat_2025$grade > 0), all(dat_2026$grade > 0),
  all(dat_2025$grade <= 1), all(dat_2026$grade <= 1)
)

# Family ------------------------------------------------------------------
# mu: logit; zoi: logit; phi: log; coi: fixed at 1, so its link is not used.

fam_v2 <- zero_one_inflated_beta(
  link     = "logit",
  link_phi = "log",
  link_zoi = "logit",
  link_coi = "logit"
)

# Formula -----------------------------------------------------------------

f_v2 <- bf(
  grade ~ stage + (1 + stage | univ) + (1 | student_id),
  zoi   ~ stage + (1 + stage | univ) + (1 | student_id),
  phi   ~ stage,
  coi   = 1                          # all boundary mass at 1 (grade 10)
)

# Priors ------------------------------------------------------------------
# set_prior("", ...) is the improper flat prior, written out.

priors_v2 <- c(
  # mu (logit scale)
  set_prior("student_t(3, 0, 2.5)", class = "Intercept"),
  set_prior("",                     class = "b"),
  set_prior("student_t(3, 0, 2.5)", class = "sd"),              # univ and student_id, half-t
  set_prior("lkj(1)",               class = "cor"),             # univ: intercept, stage
  # zoi (logit scale)
  set_prior("logistic(0, 1)",       class = "Intercept", dpar = "zoi"),
  set_prior("",                     class = "b",         dpar = "zoi"),
  set_prior("student_t(3, 0, 2.5)", class = "sd",        dpar = "zoi"),
  # phi (log scale)
  set_prior("student_t(3, 0, 2.5)", class = "Intercept", dpar = "phi"),
  set_prior("",                     class = "b",         dpar = "phi")
)

# File names --------------------------------------------------------------
# brms reloads an existing file instead of refitting

file_2025 <- here::here("models", "m_zoib_v2_phistage_2025_d2")
file_2026 <- here::here("models", "m_zoib_v2_phistage_2026_d2")

# Fit ---------------------------------------------------------------------

m_zoib_v2_2025 <- brm(
  formula = f_v2,
  family  = fam_v2,
  prior   = priors_v2,
  data    = dat_2025,
  backend = "cmdstanr",
  chains  = 4, cores = 4,
  threads = threading(8, static = TRUE),   # within-chain threading, as on the cluster
  iter    = 4000, warmup = 2000,
  init    = 0,
  control = list(adapt_delta = 0.99),
  seed    = 2025,
  file    = file_2025
)

m_zoib_v2_2026 <- brm(
  formula = f_v2,
  family  = fam_v2,
  prior   = priors_v2,
  data    = dat_2026,
  backend = "cmdstanr",
  chains  = 4, cores = 4,
  threads = threading(8, static = TRUE),   # within-chain threading, as on the cluster
  iter    = 4000, warmup = 2000,
  init    = 0,
  control = list(adapt_delta = 0.99),
  seed    = 2026,
  file    = file_2026
)
