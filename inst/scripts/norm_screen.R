# The screening of the waves and the ages of the norm without kits: kits_norm_screen() and
# kits_norm_ages() (closed form; dplyr for the data).
# Parts: "screen" (1-2, the waves left out), "ages" (3, the ages of the norm).
# The names follow kits_algorithm().

library(dplyr)
library(tidyr)

# ==== inputs ====
# Replace with your own data. D: the score of each person-wave, wave_m: its wave (months), cohort:
# its cohort (or NA), age_m: its age in months. Here: the language WLE of kitm03.
lan <- kits::kitm03$responses |>
  filter(domain == "lan")
X <- lan |>
  pivot_wider(id_cols = visit_id, names_from = item_id, values_from = item_score) |>
  tibble::column_to_rownames("visit_id") |>
  as.matrix()

# The WLE of each person-wave, with its cohort, wave and age
persons <- lan |>
  distinct(visit_id, cohort, wave_m, age_m)
item <- kits::kits_item(X, scale = "lan M03")
scores <- kits::kits_subj(X, item, persons = persons)
D <- pull(scores, theta)
wave_m <- pull(scores, wave_m)
cohort <- pull(scores, cohort)
age_m <- pull(scores, age_m)

# ==== part: screen ====
# 1 The percentage of children at the lowest score of each (cohort x) wave, with D rounded to 3
#   decimals and the percentage to 1 decimal; a wave with cut % or more is left out
cut <- 20
visits <- tibble(D = D, wave_m = wave_m, cohort = cohort)
waves <- visits |>
  mutate(D = round(D, 3)) |>
  filter(is.finite(D), !is.na(wave_m)) |>
  summarise(n = n(), floor_pct = round(100 * mean(D == min(D)), 1), .by = c(cohort, wave_m))
waves <- waves |>
  mutate(normed = floor_pct < cut) |>
  arrange(cohort, wave_m)
waves

# 2 Each person-wave goes into the norm when its (cohort x) wave does
wave_normed <- waves |>
  select(cohort, wave_m, wave_normed = normed)
normed <- visits |>
  left_join(wave_normed, by = c("cohort", "wave_m")) |>
  mutate(normed = is.finite(D) & wave_normed %in% TRUE) |>
  pull(normed)
table(normed)

# ==== part: ages ====
# 3 The ages of the norm: from the 1st percentile of age in the first wave to the 99th in the
#   last wave, both rounded outward to half a month
in_norm <- tibble(age_m = age_m, wave_m = wave_m) |>
  filter(normed, is.finite(age_m))
first_wave <- in_norm |>
  filter(wave_m == min(wave_m)) |>
  pull(age_m)
last_wave <- in_norm |>
  filter(wave_m == max(wave_m)) |>
  pull(age_m)
lo <- floor(quantile(first_wave, 0.01, names = FALSE) / 0.5) * 0.5
hi <- ceiling(quantile(last_wave, 0.99, names = FALSE) / 0.5) * 0.5
ages <- round(seq(lo, hi, by = 0.5), 10)
range(ages)

# ==== compare ====
# The same waves, person-waves and ages as kits_norm_screen() and kits_norm_ages()
screen <- kits::kits_norm_screen(D, wave_m, cohort = cohort, cut = cut)
ages_kits <- kits::kits_norm_ages(age_m[normed], wave_m[normed])
c(
  waves = identical(waves$floor_pct, screen$waves$floor_pct),
  normed = identical(normed, screen$normed),
  ages = identical(ages, ages_kits)
)
