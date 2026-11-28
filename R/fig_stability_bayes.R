# Cross-cohort stability: Bayesian robust correlations (Figure 3)

# Libraries ---------------------------------------------------------------

library(tidyverse)
library(brms)

set.seed(20261115)

n_boot <- 2000   # bootstrap resamples per university and year (headroom SE)

# Data --------------------------------------------------------------------

source(here::here("R", "load_data.R"))

both <- bind_rows(df_wide |> mutate(year = 2025),
                  df_wide_2026 |> mutate(year = 2026)) |>
  filter(!is.na(Nota1), !is.na(Nota2)) |>
  mutate(uplift = Nota2 - Nota1,
         ten    = as.numeric(Nota2 >= 10 - 1e-8))

# Share of the room left by the written grade that the oral fills (%)
room_filled <- function(written, oral) 100 * (mean(oral) - mean(written)) / (10 - mean(written))

# Bootstrap SE: resample students within the university
room_se <- function(written, oral) {
  n <- length(written)
  sd(replicate(n_boot, {
    i <- sample.int(n, n, replace = TRUE)
    room_filled(written[i], oral[i])
  }))
}

per_univ <- both |>
  group_by(univ, year) |>
  summarise(n       = n(),
            gap     = mean(uplift),
            gap_se  = sd(uplift) / sqrt(n),
            p10     = 100 * mean(ten),
            p10_se  = 100 * sqrt(((sum(ten) + 1) / (n + 2)) * (1 - (sum(ten) + 1) / (n + 2)) / n),
            room    = room_filled(Nota1, Nota2),
            room_se = room_se(Nota1, Nota2),
            .groups = "drop") |>
  pivot_wider(names_from = year, values_from = c(n, gap, gap_se, p10, p10_se, room, room_se)) |>
  filter(!is.na(gap_2025), !is.na(gap_2026))   # the 12 universities present in both years

# SE floor: a university with only 10s has a bootstrap SE of 0
room_se_all   <- c(per_univ$room_se_2025, per_univ$room_se_2026)
room_se_floor <- min(room_se_all[room_se_all > 0.01])

per_univ <- per_univ |>
  mutate(across(c(room_se_2025, room_se_2026), \(se) pmax(se, room_se_floor)))

stopifnot(nrow(per_univ) == 12,
          all(select(per_univ, ends_with("_se_2025"), ends_with("_se_2026")) > 0.01))

# Model -------------------------------------------------------------------

f_cor <- bf(x2025 | mi(se2025) ~ 1) +
  bf(x2026 | mi(se2026) ~ 1) +
  set_rescor(TRUE)

priors_gaussian <- c(
  set_prior("normal(0, 1)", class = "Intercept", resp = "x2025"),
  set_prior("normal(0, 1)", class = "Intercept", resp = "x2026"),
  set_prior("normal(0, 1)", class = "sigma",     resp = "x2025"),   # half-normal (sigma > 0)
  set_prior("normal(0, 1)", class = "sigma",     resp = "x2026"),
  set_prior("lkj(1)",       class = "rescor")
)

priors_student <- c(
  priors_gaussian,
  set_prior("gamma(2, 0.1)", class = "nu")                          # nu >= 1 in brms
)

# Standardise value and SE with the same mean and SD
standardise <- function(target) {
  x25 <- per_univ[[paste0(target, "_2025")]]
  x26 <- per_univ[[paste0(target, "_2026")]]
  tibble(x2025  = (x25 - mean(x25)) / sd(x25),
         x2026  = (x26 - mean(x26)) / sd(x26),
         se2025 = per_univ[[paste0(target, "_se_2025")]] / sd(x25),
         se2026 = per_univ[[paste0(target, "_se_2026")]] / sd(x26))
}

fit_cor <- function(target, family_name) {
  brm(
    formula = f_cor,
    family  = if (family_name == "student") student(link = "identity") else gaussian(link = "identity"),
    prior   = if (family_name == "student") priors_student else priors_gaussian,
    data    = standardise(target),
    backend = "cmdstanr",
    chains  = 4, cores = 4,
    iter    = 4000, warmup = 1000,
    control = list(adapt_delta = 0.99),
    seed    = 2026,
    file    = here::here("models", paste0("stability_r_", target, "_", family_name, "_se",
                                          if (target == "room") "_floor" else "", "_d2"))
  )
}

grid <- expand_grid(target = c("gap", "p10", "room"), family = c("gaussian", "student"))

fits <- map2(grid$target, grid$family, fit_cor)

# Correlations ------------------------------------------------------------

r_draws <- map2(fits, seq_len(nrow(grid)), \(fit, i) {
  as_draws_df(fit) |>
    as_tibble() |>
    transmute(target = grid$target[i], family = grid$family[i], r = rescor__x2025__x2026,
              nu = if ("nu" %in% names(pick(everything()))) nu else NA_real_)
}) |>
  list_rbind()

pearson <- c(gap  = cor(per_univ$gap_2025,  per_univ$gap_2026),
             p10  = cor(per_univ$p10_2025,  per_univ$p10_2026),
             room = cor(per_univ$room_2025, per_univ$room_2026))

correlations <- r_draws |>
  group_by(target, family) |>
  summarise(r_median    = median(r),
            r_lo95      = quantile(r, 0.025),
            r_hi95      = quantile(r, 0.975),
            pr_r_above0 = mean(r > 0),
            nu_median   = median(nu),
            .groups = "drop") |>
  mutate(pearson = pearson[target])

# Sampler check
diagnostics <- map2(fits, seq_len(nrow(grid)), \(fit, i) {
  np <- nuts_params(fit)
  tibble(target = grid$target[i], family = grid$family[i],
         divergences = sum(np$Value[np$Parameter == "divergent__"]),
         max_rhat    = max(rhat(fit), na.rm = TRUE))
}) |>
  list_rbind()

correlations <- correlations |>
  left_join(diagnostics, by = c("target", "family"))

dir.create(here::here("results"), showWarnings = FALSE)
write_csv(correlations, here::here("results", "stability_bayes_correlations.csv"))

# Report ------------------------------------------------------------------

cat("\n== Cross-year correlation, 12 universities (true values, SEs included) ==\n")
cat("posterior median [95% CrI]; pr_r_above0 = posterior probability that r > 0;",
    "pearson = plain Pearson r of the observed values\n\n")
print(correlations |> mutate(across(where(is.double), ~ round(.x, 2))), width = 200)

cat("\n== Per university ==\n\n")
print(per_univ |>
        select(univ, starts_with("n_"), starts_with("gap"), starts_with("p10"), starts_with("room")) |>
        mutate(across(where(is.double), ~ round(.x, 2))),
      width = 250)

cat("\nFile written: results/stability_bayes_correlations.csv\n")
