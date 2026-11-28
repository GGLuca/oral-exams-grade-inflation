# Load the shared data (both cohorts)

library(tidyverse)

grades <- read_csv(here::here("data", "grades_2025_2026.csv"),
                   col_types = cols(cohort  = col_integer(),
                                    univ    = col_character(),
                                    written = col_double(),
                                    oral    = col_double()))

to_wide <- function(year) {
  grades |>
    filter(cohort == year) |>
    transmute(univ, Nota1 = written, Nota2 = oral)
}

to_long <- function(wide) {
  wide |>
    mutate(student_id = row_number()) |>
    pivot_longer(cols = c(Nota1, Nota2),
                 names_to = "stage", values_to = "grade") |>
    mutate(stage = if_else(stage == "Nota2", 1, 0),
           stage = as.factor(stage))
}

df_wide      <- to_wide(2025)
df_wide_2026 <- to_wide(2026)
df_long      <- to_long(df_wide)
df_long_2026 <- to_long(df_wide_2026)

stopifnot(nrow(df_wide) == 1537, nrow(df_wide_2026) == 1706,
          n_distinct(df_wide$univ) == 13, n_distinct(df_wide_2026$univ) == 13)

rm(grades, to_wide, to_long)
