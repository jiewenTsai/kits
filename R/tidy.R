# tidy() 和 glance()（D9 第 1 點）：介面和 tidymodels（broom）對齊，回傳 tibble。
# tidy()：一列一個參數（一題的一步、一個係數）；glance()：一列，整個結果的摘要。
# 只用物件裡已經存好的表，不重新估計；容器的 glance() 只數表的列，不做查詢。
# 欄名：估計值保留 kits 自己的名字（item_id、item_score、beta、beta_se、dif、se）；
# 連結的截距和斜率是 broom 的 term / estimate / std.error；檢定用 statistic、p.value；信賴區間 conf.low、conf.high。

#' @importFrom generics tidy
#' @export
generics::tidy

#' @importFrom generics glance
#' @export
generics::glance

#' Tidy and glance: kits results as tibbles
#'
#' `tidy()` gives one row per parameter of a result, `glance()` one row for the whole result, both as
#' tibbles (the generics of the 'generics' package, as in 'broom'; kits re-exports them, so they work
#' without loading 'broom'). Both read the tables a result already holds: nothing is estimated again.
#' `as.data.frame()` still gives the main table of a result as a data.frame.
#'
#' Column names follow 'broom' where they fit (`term`, `estimate`, `std.error`, `statistic`,
#' `p.value`, `conf.low`, `conf.high`, `logLik`, `AIC`, `BIC`, `df`, `nobs`); otherwise they are the
#' names kits uses (`item_id`, `item_score`, `beta`, `beta_se`, `thr`, `thr_se`, `dif`, `se`).
#' `checks` is the worst status of the diagnostics (`"ok"`, `"note"`, `"warn"`).
#'
#' * **kits_item** (and **kits_omni**, its calibration): `tidy()` is `coef(x)`, one row per item
#'   step: `item_id`, `item_score`, `beta`, `beta_se`, `thr`, `thr_se`. `glance()`: `scale`,
#'   `nobs` (persons), `n_items`, `n_steps`, `n_patterns`, `n_fixed`, `n_left_out`, `logLik`
#'   (conditional), `df` (free step parameters), `convergence`, `max_gradient`, `n_misfit_items`
#'   (items whose fit flag is not `"ok"`), `checks`. For a kits_omni, `glance()` adds the scores:
#'   `theta_mean`, `theta_sd`, `n_zero`, `n_perfect`, `n_misfit_persons`.
#' * **kits_link**: `tidy()`: `term` (`"intercept"`, `"slope"`), `estimate`, `std.error` (the
#'   bootstrap errors, `NA` without draws). `glance()`: `from`, `to`, `kind`, `n_points`,
#'   `n_dropped`, `n_items`, `n_failed`, `cov_intercept_slope`, the settings `cut`, `spread`,
#'   `unit`, `step`, `n_boot`, `seed`, `key`, and `checks`.
#' * **kits_dif**: `tidy()`: one row per item, `item_id`, `dif`, `se`, `statistic` (`dif / se`) and
#'   `p.value` (two-sided, normal). `glance()`: `scale`, `ref`, `focal`, `n_groups`, `nobs`,
#'   `n_items`, `n_steps`, `logLik` and `df` (the model with DIF), the likelihood-ratio test of
#'   Andersen (`lr_statistic`, `lr_df`, `lr_p.value`), the item-pair test (`overall_statistic`,
#'   `overall_df`, `overall_p.value`), `split`, `rule`, `anchor_method`, `n_left_out`,
#'   `n_unobserved`, `checks`.
#' * **kits_drift**: `tidy()`: one row per item, as `x$items` (`item_id`, `max_abs_resid`, `drift`,
#'   `suggest_fix`, `reason`, `reason_id`). `glance()`: `scale`, `intercept`, `slope`, `n_items`,
#'   `n_judged`, `n_drift`, `n_fix`, `n_steps`, `n_steps_judged`, `n_steps_dropped`, `cut`,
#'   `min_n`, `checks`.
#' * **kits_norms**: `tidy()`: the sinh-arcsinh coefficients, one row per group, parameter and
#'   power: `group` (`"all"` without `by`), `parameter` (`"mu"`, `"sigma"`, `"epsilon"`,
#'   `"delta"`), `power` (of the standardised age), `estimate`. The norm table itself is
#'   `as.data.frame(x)`. `glance()`: `scale`, `by`, `n_groups`, `nobs`, `logLik`, `AIC`, `BIC`,
#'   `df`, the degrees `degree_mu`, `degree_sigma`, `degree_epsilon`, `degree_delta`, the ages
#'   fitted `age_from`, `age_to`, and `checks`.
#' * **kits** (the study): `tidy()` is the item bank, one row per item step: `domain`, `cohort`,
#'   `item_id`, `item_score`, `beta`, `beta_se`, `round` (as `as.data.frame(x)`). `glance()`:
#'   `reference`, `wave_unit`, `n_rounds`, `last_round`, `last_status`, `n_flagged_rounds`,
#'   `n_scales`, `n_items` (per scale, added up), `n_steps`, `n_versions`, `n_links`,
#'   `n_link_points`, `n_waves`, `n_pass_steps`, `n_log`, `kits_version` (that made the study).
#'   Counts only; queries that need data (`predict()`, `as.data.frame(x, what = )`) are not part of
#'   it.
#'
#' @param x A kits result: kits_item, kits_link, kits_dif, kits_drift, kits_norms, kits_omni, or a
#'   study from [kits()].
#' @param conf.int For kits_item, kits_link and kits_dif: add `conf.low` and `conf.high` from
#'   `confint(x, level = conf.level)` (kits_item: of `thr`; kits_link: bootstrap quantiles;
#'   kits_dif: of `dif`).
#' @param conf.level The level of the intervals.
#' @param ... Not used.
#' @return A tibble.
#' @name kits_tidy
#' @examples
#' betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
#' X <- kits_sim(seq(-3, 3, length.out = 400), betas, seed = 1)
#' item <- kits_item(X, scale = "demo")
#' tidy(item)
#' glance(item)
#' tidy(item, conf.int = TRUE)
#'
#' st <- kits()
#' glance(st)
NULL

# kits 的表 -> tibble（拿掉 kits 的類別和屬性）
as_tbl <- function(d) {
  d <- as.data.frame(d)
  dplyr::as_tibble(stats::setNames(lapply(names(d), \(n) d[[n]]), names(d)))
}

# confint() 的 lower、upper 接成 conf.low、conf.high
add_conf <- function(out, ci) {
  out$conf.low <- ci$lower
  out$conf.high <- ci$upper
  out
}

# ---- kits_item、kits_omni -----------------------------------------------------------------------------------------

#' @rdname kits_tidy
#' @export
tidy.kits_item <- function(x, conf.int = FALSE, conf.level = 0.95, ...) {
  out <- as_tbl(coef(x))
  if (isTRUE(conf.int)) out <- add_conf(out, as.data.frame(stats::confint(x, level = conf.level)))
  out
}

#' @rdname kits_tidy
#' @export
glance.kits_item <- function(x, ...) {
  o <- item_overview(x)
  ll <- stats::logLik(x)
  fit <- as.data.frame(x$itemfit)
  dplyr::tibble(scale = o$scale, nobs = as.integer(o$n_persons), n_items = o$n_items, n_steps = o$n_steps,
                n_patterns = o$n_patterns, n_fixed = o$n_fixed, n_left_out = o$n_left_out,
                logLik = as.numeric(ll), df = as.integer(attr(ll, "df")),
                convergence = o$convergence, max_gradient = o$max_gradient,
                n_misfit_items = if (is.null(fit$flag)) NA_integer_ else sum(fit$flag != "ok", na.rm = TRUE),
                checks = o$checks)
}

#' @rdname kits_tidy
#' @export
tidy.kits_omni <- function(x, conf.int = FALSE, conf.level = 0.95, ...) {
  tidy.kits_item(x$item, conf.int = conf.int, conf.level = conf.level)
}

#' @rdname kits_tidy
#' @export
glance.kits_omni <- function(x, ...) {
  subj <- as.data.frame(x$subj)
  out <- glance.kits_item(x$item)
  out$theta_mean <- mean(subj$theta)
  out$theta_sd <- stats::sd(subj$theta)
  out$n_zero <- sum(subj$flag == "zero")
  out$n_perfect <- sum(subj$flag == "perfect")
  out$n_misfit_persons <- sum(subj$flag == "misfit")
  out$checks <- worst_status(x$diagnostics)
  out[c(setdiff(names(out), "checks"), "checks")]
}

# ---- kits_link --------------------------------------------------------------------------------------------------

#' @rdname kits_tidy
#' @export
tidy.kits_link <- function(x, conf.int = FALSE, conf.level = 0.95, ...) {
  out <- dplyr::tibble(term = c("intercept", "slope"), estimate = unname(coef(x)),
                       std.error = c(as.numeric(value_or_na(x$intercept_error, NA_real_)),
                                     as.numeric(value_or_na(x$slope_error, NA_real_))))
  if (isTRUE(conf.int)) out <- add_conf(out, as.data.frame(stats::confint(x, level = conf.level)))
  out
}

#' @rdname kits_tidy
#' @export
glance.kits_link <- function(x, ...) {
  o <- link_overview(x)
  keep <- c("from", "to", "kind", "n_points", "n_dropped", "n_items", "n_failed", "cov_intercept_slope",
            "cut", "spread", "unit", "step", "n_boot", "seed", "key", "checks")
  as_tbl(o[keep])
}

# ---- kits_dif ---------------------------------------------------------------------------------------------------

#' @rdname kits_tidy
#' @export
tidy.kits_dif <- function(x, conf.int = FALSE, conf.level = 0.95, ...) {
  d <- as.data.frame(x$items)
  out <- dplyr::tibble(item_id = d$item_id, dif = d$dif, se = d$se, statistic = d$dif / d$se,
                       p.value = 2 * stats::pnorm(-abs(d$dif / d$se)))
  if (isTRUE(conf.int)) out <- add_conf(out, as.data.frame(stats::confint(x, level = conf.level)))
  out
}

#' @rdname kits_tidy
#' @export
glance.kits_dif <- function(x, ...) {
  lr <- x$lrtest
  g <- as.data.frame(lr$groups)
  steps <- as.data.frame(x$steps)
  num <- \(v) as.numeric(value_or_na(v, NA_real_))
  dplyr::tibble(scale = as.character(value_or_na(x$scale, NA_character_)),
                ref = as.character(value_or_na(x$groups$ref, NA_character_)),
                focal = paste(value_or_na(x$groups$focal, NA_character_), collapse = ", "),
                n_groups = nrow(g),
                nobs = as.integer(sum(g$n)),
                n_items = nrow(as.data.frame(x$items)),
                n_steps = nrow(steps),
                logLik = sum(g$logLik),
                df = as.integer(sum(g$n_par)),
                lr_statistic = num(lr$LR), lr_df = num(lr$df), lr_p.value = num(lr$p),
                overall_statistic = num(x$overall$stat), overall_df = num(x$overall$df),
                overall_p.value = num(x$overall$p),
                split = as.character(value_or_na(lr$split, NA_character_)),
                rule = as.character(value_or_na(lr$rule, NA_character_)),
                anchor_method = as.character(value_or_na(x$anchor$method, NA_character_)),
                n_left_out = length(x$left_out),
                n_unobserved = if (is.data.frame(x$unobserved)) nrow(x$unobserved) else length(x$unobserved),
                checks = worst_status(x$diagnostics))
}

# ---- kits_drift -------------------------------------------------------------------------------------------------

#' @rdname kits_tidy
#' @export
tidy.kits_drift <- function(x, ...) as_tbl(x$items)

#' @rdname kits_tidy
#' @export
glance.kits_drift <- function(x, ...) as_tbl(drift_overview(x))

# ---- kits_norms -------------------------------------------------------------------------------------------------

#' @rdname kits_tidy
#' @export
tidy.kits_norms <- function(x, ...) {
  rows <- lapply(names(x$coef), \(g) {
    cf <- x$coef[[g]]
    lapply(c("mu", "sigma", "epsilon", "delta"), \(p) {
      est <- cf[[paste0(p, "_est")]]
      data.frame(group = rep(g, length(est)), parameter = rep(p, length(est)), power = seq_along(est) - 1L,
                 estimate = as.numeric(est), stringsAsFactors = FALSE)
    })
  })
  as_tbl(do.call(rbind, unlist(rows, recursive = FALSE)))
}

#' @rdname kits_tidy
#' @export
glance.kits_norms <- function(x, ...) {
  ll <- stats::logLik(x)
  df <- attr(ll, "df")
  n <- attr(ll, "nobs")
  deg <- as.integer(x$degrees)
  dplyr::tibble(scale = as.character(value_or_na(x$scale, NA_character_)),
                by = if (length(x$by) == 0) NA_character_ else paste(x$by, collapse = ", "),
                n_groups = length(x$coef),
                nobs = as.integer(n),
                logLik = as.numeric(ll),
                AIC = -2 * as.numeric(ll) + 2 * df,
                BIC = -2 * as.numeric(ll) + log(n) * df,
                df = as.integer(df),
                degree_mu = deg[1], degree_sigma = deg[2], degree_epsilon = deg[3], degree_delta = deg[4],
                age_from = as.numeric(value_or_na(x$fitted$from, NA_real_)),
                age_to = as.numeric(value_or_na(x$fitted$to, NA_real_)),
                checks = worst_status(x$diagnostics))
}

# ---- 容器 kits ----------------------------------------------------------------------------------------------------

#' @rdname kits_tidy
#' @export
tidy.kits <- function(x, ...) as_tbl(x$bank)

#' @rdname kits_tidy
#' @export
glance.kits <- function(x, ...) {
  r <- x$rounds
  b <- x$bank
  last <- nrow(r)
  dplyr::tibble(reference = x$design$reference,
                wave_unit = x$design$wave_unit,
                n_rounds = last,
                last_round = if (last == 0) NA_character_ else as.character(r$round[last]),
                last_status = if (last == 0) NA_character_ else as.character(r$status[last]),
                n_flagged_rounds = sum(r$status == "flagged"),
                n_scales = nrow(unique(b[c("domain", "cohort")])),
                n_items = nrow(unique(b[c("domain", "cohort", "item_id")])),
                n_steps = nrow(b),
                n_versions = nrow(x$versions),
                n_links = nrow(x$link_info),
                n_link_points = nrow(x$link_points),
                n_waves = nrow(x$waves),
                n_pass_steps = nrow(x$pass_steps),
                n_log = nrow(x$log),
                kits_version = as.character(value_or_na(x$info$version, NA_character_)))
}
