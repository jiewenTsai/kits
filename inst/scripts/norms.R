# The norm of kits_norms() without kits: the shash model by maximum likelihood in RTMB, with the
# polynomial model and bounds of cNORM, minimised by nlminb.
# Parts: "data" (1), "fit" (2-3), "table" (4-5, the parameters and percentiles), "z" (6); after
# the section "compare", the other case, checked with kits: "by" (7, a norm by group).
# Only -log L is written; RTMB gives its gradient and Hessian. The names follow kits_algorithm().

library(RTMB)
library(dplyr)
library(tidyr)
library(purrr)

# ==== inputs ====
# Replace with your own data. D: the scores, age_m: the age in months of each person-wave, ages:
# the ages of the norm (kits_norm_ages()), and the settings of kits_norms(). Here: the language
# WLE of kitm03 (on the lan M03 scale), in the waves that kits_norm_screen() keeps.
lan <- kits::kitm03$responses |>
  filter(domain == "lan")
X <- lan |>
  pivot_wider(id_cols = visit_id, names_from = item_id, values_from = item_score) |>
  tibble::column_to_rownames("visit_id") |>
  as.matrix()

# The WLE of each person-wave, in the waves that kits_norm_screen() keeps
persons <- lan |>
  distinct(visit_id, cohort, wave_m, age_m)
item <- kits::kits_item(X, scale = "lan M03")
scores <- kits::kits_subj(X, item, persons = persons)
screen <- kits::kits_norm_screen(scores)
use <- scores |>
  filter(screen$normed)
D <- pull(use, theta)
age_m <- pull(use, age_m)
ages <- kits::kits_norm_ages(use)

degrees <- c(5, 4, 3, 2)                                        # of mu, sigma, epsilon, delta
pad <- 1
delta_starts <- c(0.5, 1, 1.5, 2)
age_x <- sqrt
pct <- c(3, 5, 10, 15, 25, 50, 75, 85, 90, 95, 97)

# ==== part: data ====
# 1 The data within the ages (plus pad); the table keeps the ages within the data
norm_data <- tibble(D = D, age_m = age_m) |>
  filter(is.finite(D), is.finite(age_m)) |>
  filter(age_m >= min(ages) - pad, age_m <= max(ages) + pad)
ages <- ages[ages >= floor(min(norm_data$age_m)) & ages <= ceiling(max(norm_data$age_m))]
norm_data

# ==== part: fit ====
# 2 Each parameter is a polynomial in x = (age_x(age) - m) / s. The shash log density, with
#   u = (D - mu) / sigma and a = delta asinh(u) + epsilon:
#   log f = log delta - log sigma - log(2 pi) / 2 - log(1 + u^2) / 2 - sinh(a)^2 / 2 + log cosh(a)
m <- mean(age_x(norm_data$age_m))
s <- sd(age_x(norm_data$age_m))
xd <- (age_x(norm_data$age_m) - m) / s
X_of <- function(xd, degree) outer(xd, 0:degree, "^")

# As in cNORM, log sigma and epsilon stay within -10..10 and log delta within -2..2 at every point
clamp <- function(v, bound) (abs(v + bound) - abs(v - bound)) / 2   # pmin(pmax(v, -b), b)
logcosh <- function(a) abs(a) + log1p(exp(-2 * abs(a))) - log(2)
nll <- function(par, norm_data, xd) {
  mu <- drop(X_of(xd, degrees[1]) %*% par$c_mu)
  sigma <- exp(clamp(drop(X_of(xd, degrees[2]) %*% par$c_sigma), 10))
  epsilon <- clamp(drop(X_of(xd, degrees[3]) %*% par$c_epsilon), 10)
  delta <- exp(clamp(drop(X_of(xd, degrees[4]) %*% par$c_delta), 2))
  u <- (norm_data$D - mu) / sigma
  a <- delta * asinh(u) + epsilon
  -sum(log(delta) - log(sigma) - 0.5 * log(2 * pi) - 0.5 * log1p(u^2) - 0.5 * sinh(a)^2 +
         logcosh(a))
}

# 3 One fit per start of delta, by nlminb with the RTMB gradient and Hessian and the same
#   bounds; keep the largest likelihood
lower <- c(
  rep(-Inf, degrees[1] + 1),
  rep(-10, degrees[2] + 1),
  rep(-10, degrees[3] + 1),
  rep(-2, degrees[4] + 1)
)
fit_from <- function(d0, norm_data, xd) {
  start <- list(
    c_mu = c(mean(norm_data$D), rep(0, degrees[1])),
    c_sigma = c(log(sd(norm_data$D)), rep(0, degrees[2])),
    c_epsilon = rep(0, degrees[3] + 1),
    c_delta = c(log(d0), rep(0, degrees[4]))
  )
  obj <- MakeADFun(\(par) nll(par, norm_data, xd), start, silent = TRUE)
  nlminb(obj$par, obj$fn, obj$gr, obj$he, lower = lower, upper = -lower)
}
fits <- map(delta_starts, \(d0) fit_from(d0, norm_data, xd))
best <- fits[[which.min(map_dbl(fits, "objective"))]]
coef_names <- rep(c("c_mu", "c_sigma", "c_epsilon", "c_delta"), degrees + 1)
coef_of <- split(unname(best$par), coef_names)
coef_of

# ==== part: table ====
# 4 mu, sigma, epsilon, delta at each age: the polynomials, kept within the limits of the fit
keep_in <- function(v, bound) pmin(pmax(v, -bound), bound)
norm_table <- function(coef_of, ages, m, s) {
  x <- (age_x(ages) - m) / s
  poly_x <- function(coef) drop(outer(x, seq_along(coef) - 1, "^") %*% coef)
  tibble(
    age_m = ages,
    mu = poly_x(coef_of$c_mu),
    sigma = exp(keep_in(poly_x(coef_of$c_sigma), 10)),
    epsilon = keep_in(poly_x(coef_of$c_epsilon), 10),
    delta = exp(keep_in(poly_x(coef_of$c_delta), 2))
  )
}
norm <- norm_table(coef_of, ages, m, s)

# 5 Percentiles: P_q = mu + sigma sinh((asinh(qnorm(q / 100)) - epsilon) / delta), one column each
percentiles <- pct |>
  set_names(paste0("P", pct)) |>
  map(\(q) with(norm, mu + sigma * sinh((asinh(qnorm(q / 100)) - epsilon) / delta))) |>
  as_tibble()
norm <- norm |>
  bind_cols(percentiles)
norm

# ==== part: z ====
# 6 Same-age z = sinh(delta asinh((D - mu) / sigma) + epsilon), the parameters interpolated
#   between the ages of the table; PR = 100 pnorm(z); ages outside the norm get NA
z_at <- function(D, age_m, norm) {
  at <- function(v) approx(norm$age_m, v, age_m)$y
  sinh(at(norm$delta) * asinh((D - at(norm$mu)) / at(norm$sigma)) + at(norm$epsilon))
}
z <- z_at(D, age_m, norm)
summary(z)

# ==== compare ====
# The same norm as kits_norms() (below 1e-4, the convergence tolerance of kits)
want <- kits::kits_norms(
  D,
  age_m,
  ages = kits::kits_norm_ages(use),
  degrees = degrees,
  pad = pad,
  delta_starts = delta_starts,
  pct = pct
)
z_kits <- kits::kits_norm_z(D, age_m, want)
diffs <- c("mu", "P3", "P50", "P97") |>
  set_names() |>
  map_dbl(\(v) max(abs(norm[[v]] - want[[v]])))
diffs <- c(diffs, z = max(abs(z - z_kits), na.rm = TRUE))
diffs

# ==== part: by ====
# 7 A norm by sex, kits_norms(D, age_m, ages, by = data.frame(sex = sex)): steps 1-4 on the
#   person-waves of each group alone, with the same ages and settings (fit_group()); each
#   person-wave gets its z on the curves of its group (step 6)
visit_sex <- lan |>
  distinct(visit_id, sex)
sex <- use |>
  select(visit_id) |>
  left_join(visit_sex, by = "visit_id") |>
  pull(sex)

# Steps 1-3 on the person-waves of group g
fit_group <- function(g) {
  norm_data <- tibble(D = D, age_m = age_m, sex = sex) |>
    filter(sex == g, is.finite(D), is.finite(age_m)) |>
    filter(age_m >= min(ages) - pad, age_m <= max(ages) + pad)
  m <- mean(age_x(norm_data$age_m))
  s <- sd(age_x(norm_data$age_m))
  xd <- (age_x(norm_data$age_m) - m) / s
  fits_g <- map(delta_starts, \(d0) fit_from(d0, norm_data, xd))
  best_g <- fits_g[[which.min(map_dbl(fits_g, "objective"))]]
  coef_g <- split(unname(best_g$par), coef_names)

  # Step 4 at the ages within the data of the group
  ages_g <- ages[ages >= floor(min(norm_data$age_m)) & ages <= ceiling(max(norm_data$age_m))]
  norm_table(coef_g, ages_g, m, s) |>
    mutate(sex = g, .before = 1)
}

# One norm per group, then the z of each person-wave on the norm of its group
norm_of <- sex |>
  unique() |>
  sort() |>
  set_names() |>
  map(fit_group)
norm_by <- list_rbind(norm_of)
norm_by
z_by <- tibble(D = D, age_m = age_m, sex = sex) |>
  mutate(z = z_at(D, age_m, norm_of[[sex[1]]]), .by = sex) |>
  pull(z)

# With kits: the same norm by sex and the same z (below 1e-4)
want_by <- kits::kits_norms(
  D,
  age_m,
  ages = kits::kits_norm_ages(use),
  degrees = degrees,
  pad = pad,
  delta_starts = delta_starts,
  pct = pct,
  by = data.frame(sex = sex)
)
z_kits <- kits::kits_norm_z(D, age_m, want_by, by = data.frame(sex = sex))
diffs_by <- c("mu", "sigma", "epsilon", "delta") |>
  set_names() |>
  map_dbl(\(v) max(abs(norm_by[[v]] - want_by[[v]])))
diffs_by <- c(diffs_by, z = max(abs(z_by - z_kits), na.rm = TRUE))
diffs_by
