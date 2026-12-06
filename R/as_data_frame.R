# as.data.frame()（1.0，spec §10 第 8 點）：as.data.frame(x) 是物件的主表（item 的門檻表、link 的 points、drift 的 items）；
# 畫圖的資料是 as.data.frame(x, what = "<圖的名字>")，what 和 autoplot(x, type = ) 用同一組名字。
# 0.34 的一列摘要（item、link、drift、kits_omni）搬到 summary(x)$overview，好用 dplyr::bind_rows() 疊起來比較。
# 數字直接從物件拿（和 print()、summary() 相同）；checks 是診斷裡最嚴重的狀態（warn、note、ok）。

#' The tables of kits results
#'
#' `as.data.frame(x)` gives the main table of a result, as a plain data.frame. With `what`, it gives
#' the data of a plot instead: `what` takes the names of `autoplot(x, type = )`, so that a program can
#' draw the plot itself (the plots are not part of the object spec). The one-row summaries of
#' kits 0.34 (of a calibration, a link, a drift check, a one-shot run) are `summary(x)$overview`:
#' stack them with `dplyr::bind_rows()` to compare, for example, the links of every domain.
#'
#' The main tables:
#' * [kits_item()]: the thresholds (`x$thresholds`, the same as `coef(x)`).
#' * A link ([kits_linking()]): the points (`x$points`).
#' * [kits_dif()]: the items (`x$items`). [kits_drift()]: the items (`x$items`). [kits_norms()]: the
#'   table (`x$table`).
#' * [kits_omni()]: the person scores (`x$subj`). [kits_subj()]: the scores themselves
#'   (`what = "scores"`).
#' * [kits_link_check()], one row per method: `from`, `to`, `method`, `intercept`, `slope`, `basis`,
#'   `max_abs_diff` (the largest |diff| over `theta`), `max_abs_z`, `max_abs_z_both` (NA without
#'   bootstrap draws), `checks`.
#' * A `kits_info` (`attr(x, "info")` or `x$info`), one row: `call`, `version`, `settings` (as text,
#'   `"name = value; ..."`), `n_rows`, `data_md5` (of the responses, or of the values), `persons_md5`, `input`
#'   (the name of the data object, when it was a data.frame or a kits_subj).
#' * [kits_norm_screen()], one row per (cohort x) wave: its `waves` table.
#' * `item$stats` of a [kits_item()] (class `kits_stats`), one row per item pattern: `pattern_id`, `n_items`, `items` (as text), `n`,
#'   `max_raw`.
#'
#' The plot data (`what`):
#' * [kits_item()]: `"category"`: `item_id`, `theta`, `item_score`, `p` (the probability of each
#'   score); `"expected"`: `item_id`, `theta`, `expected`; `"wright"` (needs `scores`): `kind`
#'   (`"threshold"` or `"person"`), `item_id`, `item_score`, `value` (the threshold, or the theta of
#'   a child); `"fit"`: `x$itemfit`; `"observed"` (needs `data`): one row per item, group and bin
#'   of 0.5 logits with at least 10 children: `item_id`, `group`, `step`, `bin`, `theta` (the mean
#'   theta in the bin), `n`, `n_pass`, `pct`. `items`, `theta`, `scores`, `data`, `group`, `step`
#'   and `persons` are those of `autoplot(x, type = )`; every item is kept unless `items` is given.
#' * A link: `"points"` (the same as the main table).
#' * [kits_drift()]: `"scatter"` and `"difference"`: the steps (`x$points`) with `status`
#'   (`"fix"`, `"drift"`, `"other"`, `"not judged"`) and `step` (`"item:score"`).
#' * [kits_dif()]: `"items"` (the main table) and `"steps"`: one row per step and group, with the
#'   beta against the other group (two groups) or the joint calibration (more groups): `group`,
#'   `step`, `x`, `x_se`, `y`, `y_se`, `z`, `flag` (|z| > 1.96).
#'
#' The item table (`as.data.frame(item, what = "table", ...)`; until kits 1.0 `kits_item_table()`):
#' one row per item, with the D of its pass step, the age at which a share of the children pass it,
#' the age at which the norm median reaches its D, its sex DIF and its stem. `item` must be on the
#' scale of the norm (a [kits_item()] converted with [kits_convert()]). The options, in `...`:
#' * `norms`: optional, a [kits_norms()] result for one domain, or by domain (`by = "domain"`);
#'   P10, P50 and P90 are used. Without it the table has `D` and, with `data`, the observed pass
#'   ages, but no place on the growth chart and no `autoplot()`.
#' * `data`: optional responses with ages (a [kits_resp()], or what it takes, with `age_m` and
#'   `wave_m`). For each item, a logistic regression of passing on age gives the age at which a
#'   share `rp` pass (NA when the pass rate of the waves does not cross `rp`).
#' * `dif`: optional, a [kits_dif_combine()] or a [kits_dif()] result; `dif_cut`: with one
#'   [kits_dif()], the size of DIF (logits) beyond which an item favors a group (default 0.3).
#' * `stems`: optional item stems, a data.frame with `item_id` and `stem`, or a character vector
#'   named by item.
#' * `rp`: the response probability of the thresholds and of the ages (default 0.5).
#' * `step`: the pass step (default 1, the milestone step); one whole number, or a vector named by
#'   item, e.g. `c(cogD01 = 3)` for a reversed 0-4 item whose pass is 3 or more.
#'
#' Its columns: `item_id`, `D` (the threshold of the pass step), `step` (only when not 1 for every
#' item), `domain`, `column` (the column of the ladder), `age50` (`age75`, ... for another `rp`;
#' with `data`), `DIF` (`"none"`, `"favors girls"`, `"favors boys"` or `"inconsistent"`), `stem`
#' (the item id when not given), and with `norms` the place on the growth chart: `age_reach`,
#' `below_range`, `above_range`, `empirical`, `x`. The table (class `kits_item_table`) keeps the
#' norm in `attr(, "norm")` and the RP in `attr(, "rp")`; `autoplot()` draws the growth curves or the
#' ladder ([autoplot.kits_item_table()]). With `data`, its diagnostics list the items with perfect
#' separation by age.
#'
#' The raw-score table (`what = "raw_table"`; until kits 1.0 `kits_subj_table()`):
#' * `as.data.frame(item, what = "raw_table")`: the WLE of every raw score of every item pattern
#'   of a calibration, without data: one row per item pattern and raw score (0 to the maximum),
#'   `pattern_id`, `raw`, `theta`, `se`. `design` (in `...`) chooses the item patterns: a
#'   data.frame with `pattern_id` and `item_id` (one row per item of each pattern); by default the
#'   patterns of the calibration. Many patterns in one call are much faster than one call per
#'   pattern.
#' * `as.data.frame(scores, what = "raw_table")` for the scores of [kits_subj()] (converted or not,
#'   filtered or stacked): the table of each wave, one row per raw score of the standard form (the
#'   item pattern answered by most children of the wave), on the scale of the scores: `wave_m`,
#'   `n_items`, `raw`, `theta`, `se` (and `se_link`, `se_total` when the conversions add them),
#'   `n`, `pct`, `cum_pct`, `wave_n` (all children in the wave), `form_pct` (the share of the wave
#'   on the standard form). `attr(, "forms")` lists every item pattern of each wave: `wave_m`,
#'   `form` (1 = the standard form), `type` (`"missing responses"` or `"other items"`), `n`,
#'   `items`. It prints with a note on the children who are not in the table, and keeps a
#'   diagnostics table.
#'
#' The overview (`summary(x)$overview`), one row:
#' * A link: `from`, `to` (the scale labels; several `from` scales are joined with ", "), `kind`
#'   (`"calibration"`, `"anchors"`, or NA for your own points), `intercept`, `slope`,
#'   `intercept_error`, `slope_error`, `cov_intercept_slope` (their covariance over the draws),
#'   `intercept0`, `slope0` (the line before screening),
#'   `n_points`, `n_dropped`, `n_items`, `n_failed` (resamples that could not be computed), `cut`,
#'   `spread`, `unit`, `step` (`"all"` or the step, as text), `n_boot`, `seed`, `key` (the dscore
#'   key of the anchors), `checks`. Values that do not apply are NA.
#' * [kits_drift()]: `scale` (of `ref`), `intercept`, `slope`, `n_items`, `n_judged`,
#'   `n_drift` (judged items with a dropped step), `n_fix` (items suggested for fixing), `n_steps`,
#'   `n_steps_judged`, `n_steps_dropped`, `cut`, `min_n`, `checks`.
#' * [kits_item()]: `scale`, `n_persons`, `n_items`, `n_steps`, `n_patterns`, `n_fixed`
#'   (fixed steps), `n_left_out` (fixed items left out), `neg_loglik`, `convergence`,
#'   `max_gradient`, `checks`.
#' * [kits_omni()]: the columns of [kits_item()], then `theta_mean`, `theta_sd`, `n_zero`, `n_perfect`,
#'   `n_misfit` (persons by `flag`).
#'
#' @param x A kits result (see above).
#' @param row.names,optional Not used (as in [base::as.data.frame()]).
#' @param what The main table (the default), the data of a plot (the `type` of `autoplot(x)`), or
#'   for [kits_item()] and [kits_subj()] the item table (`"table"`) and the raw-score table
#'   (`"raw_table"`).
#' @param ... For [kits_item()] the options of the plot data (`items`, `theta`, `scores`, `data`,
#'   `group`, `step`, `persons`, as in `autoplot(x, type = )`), of the item table (`norms`, `data`,
#'   `dif`, `stems`, `rp`, `dif_cut`, `step`) or of the raw-score table (`design`); otherwise not
#'   used.
#' @return A data.frame.
#' @examples
#' betas <- list(a1 = -2, a2 = -1, a3 = c(-0.5, 0.5), a4 = 0, a5 = c(0.5, 1.5), a6 = 2, a7 = 3)
#' young <- kits_sim(rnorm(500, 0), betas[1:5], seed = 1)
#' old <- kits_sim(rnorm(500, 2), betas[3:7], prefix = "q", seed = 2)
#' item_young <- kits_item(young, scale = "young cohort")
#' item_old <- kits_item(old, scale = "old cohort")
#' link <- kits_linking(item_old, item_young, n_boot = 100)
#' as.data.frame(link)
#'
#' # The data of a plot: the same names as autoplot(x, type = )
#' as.data.frame(item_young, what = "expected", theta = c(-1, 0, 1))
#'
#' # Several links in one table: their overviews
#' library(purrr)
#' link_step1 <- kits_linking(item_old, item_young, step = 1, n_boot = 100)
#' list(link, link_step1) |>
#'   map(\(l) summary(l)$overview) |>
#'   list_rbind()
#'
#' # The calibrations and their provenance
#' list(item_young, item_old) |>
#'   map(\(i) summary(i)$overview) |>
#'   list_rbind()
#' as.data.frame(item_young$info)
#'
#' # The raw-score table of a calibration: every raw score of every item pattern
#' as.data.frame(item_young, what = "raw_table")
#'
#' # The item table on the scale of the anchors (no norm: D only)
#' anchors <- data.frame(item_id = c("a1", "a2", "a3", "a4", "a5"), tau = c(40, 50, 55, 60, 68))
#' d_link <- kits_linking(item_young, anchors)
#' as.data.frame(kits_convert(item_young, d_link), what = "table")
#' @name as.data.frame.kits_results
NULL

# 診斷裡最嚴重的狀態；沒有診斷時 NA
worst_status <- function(diagnostics) {
  if (is.null(diagnostics) || nrow(diagnostics) == 0) {
    return(NA_character_)
  }
  levels <- c("warn", "note", "ok")
  levels[min(match(diagnostics$status, levels))]
}

# 一個值；NULL 或空的時候 NA（例如自己準備的點的 kind）
value_or_na <- function(x, na = NA) {
  if (is.null(x) || length(x) == 0) na else x
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_link <- function(x, row.names = NULL, optional = FALSE, what = "points", ...) {
  match_option(what, "points", "what")
  drop_table_class(as.data.frame(x$points))
}

# 一條連結的一列摘要（summary(link)$overview；0.34 的 as.data.frame(link)）
link_overview <- function(x) {
  st <- x$settings
  data.frame(from = paste(x$from_scale, collapse = ", "),
             to = as.character(x$to_scale),
             kind = value_or_na(st$kind, NA_character_),
             intercept = x$intercept,
             slope = x$slope,
             intercept_error = x$intercept_error,
             slope_error = x$slope_error,
             cov_intercept_slope = if (is.matrix(x$vcov)) x$vcov[1, 2] else NA_real_,
             intercept0 = x$intercept0,
             slope0 = x$slope0,
             n_points = x$n,
             n_dropped = length(x$dropped),
             n_items = value_or_na(x$n_items, NA_integer_),
             n_failed = x$n_failed,
             cut = st$cut,
             spread = value_or_na(st$spread, "sd"),
             unit = value_or_na(st$unit, "step"),
             step = as.character(value_or_na(st$step, NA_character_)),
             n_boot = st$n_boot,
             seed = as.numeric(value_or_na(st$seed, NA_real_)),
             key = value_or_na(st$key, NA_character_),
             checks = worst_status(x$diagnostics))
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_drift <- function(x, row.names = NULL, optional = FALSE, what = c("items", "scatter", "difference"),
                                     ...) {
  what <- match_option(what, c("items", "scatter", "difference"), "what")
  if (what == "items") {
    return(drop_table_class(as.data.frame(x$items)))
  }
  drift_plot_data(x)
}

# 偏移的圖的資料：每個步驟，加上題的狀態（autoplot.kits_drift() 的點）
drift_plot_data <- function(x, shown = x$items$item_id) {
  status <- as.data.frame(x$items) |>
    transmute(item_id, status = case_when(is.na(drift) ~ "not judged", drift ~ "drift",
                                          suggest_fix ~ "fix", .default = "other"))
  as.data.frame(x$points) |>
    filter(item_id %in% shown) |>
    left_join(status, by = "item_id") |>
    mutate(step = paste0(item_id, ":", item_score)) |>
    drop_table_class()
}

# 偏移檢查的一列摘要（summary(drift)$overview；0.34 的 as.data.frame(drift)）
drift_overview <- function(x) {
  items <- as.data.frame(x$items)
  points <- as.data.frame(x$points)
  settings <- x$info$settings
  data.frame(scale = as.character(value_or_na(x$scale, NA_character_)),
             intercept = x$intercept,
             slope = x$slope,
             n_items = nrow(items),
             n_judged = sum(!is.na(items$drift)),
             n_drift = sum(items$drift, na.rm = TRUE),
             n_fix = sum(items$suggest_fix),
             n_steps = nrow(points),
             n_steps_judged = sum(points$judged),
             n_steps_dropped = sum(points$dropped, na.rm = TRUE),
             cut = settings$cut,
             min_n = settings$min_n,
             checks = worst_status(x$diagnostics))
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_link_check <- function(x, row.names = NULL, optional = FALSE, ...) {
  at <- as.data.frame(x$at)
  has_z <- "z" %in% names(at)
  by_method <- at |>
    summarise(max_abs_diff = max(abs(diff)),
              max_abs_z = if (has_z) max(abs(z)) else NA_real_,
              max_abs_z_both = if (has_z) max(abs(z_both)) else NA_real_,
              .by = method)
  as.data.frame(x$methods) |>
    left_join(by_method, by = "method") |>
    mutate(from = paste(x$from_scale, collapse = ", "), to = as.character(x$to_scale), .before = 1) |>
    mutate(checks = worst_status(x$diagnostics))
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_info <- function(x, row.names = NULL, optional = FALSE, ...) {
  data <- x$data
  data.frame(call = value_or_na(x$call, NA_character_),
             version = value_or_na(x$version, NA_character_),
             settings = settings_text(x$settings),
             n_rows = as.numeric(value_or_na(data$n_rows, NA_real_)),
             data_md5 = value_or_na(data$scores_md5, value_or_na(data$values_md5, NA_character_)),
             persons_md5 = value_or_na(data$persons_md5, NA_character_),
             input = value_or_na(x$input$name, NA_character_))
}

# 設定寫成一行字："cut = 2; n_boot = 100; ..."（向量用逗號接起來）
settings_text <- function(settings) {
  if (length(settings) == 0) {
    return(NA_character_)
  }
  values <- map_chr(settings, \(v) if (is.null(v)) "NULL" else paste(format(v), collapse = ", "))
  paste(names(settings), "=", values, collapse = "; ")
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_item <- function(x, row.names = NULL, optional = FALSE,
                                    what = c("thresholds", ITEM_PLOT_TYPES, "table", "raw_table"), ...) {
  what <- match_option(what, c("thresholds", ITEM_PLOT_TYPES, "table", "raw_table"), "what")
  if (what == "thresholds") {
    return(drop_table_class(as.data.frame(x$thresholds)))
  }
  # 1.0：題目表（原 kits_item_table()）和原始分換算表（原 kits_subj_table()）
  if (what == "table") {
    return(kits_item_table(x, ...))
  }
  if (what == "raw_table") {
    return(kits_subj_table(x, ..., call = call_text(sys.call(), "as.data.frame")))
  }
  item_plot_data(x, what, ...)
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_subj <- function(x, row.names = NULL, optional = FALSE, what = c("scores", "raw_table"), ...) {
  what <- match_option(what, c("scores", "raw_table"), "what")
  if (what == "raw_table") {
    return(kits_subj_table(x, ..., call = call_text(sys.call(), "as.data.frame")))
  }
  NextMethod()
}

# 一次校準的一列摘要（summary(item)$overview；0.34 的 as.data.frame(item)）
item_overview <- function(x) {
  thr <- as.data.frame(x$thresholds)
  o <- x$fit$optim
  data.frame(scale = as.character(value_or_na(x$scale, NA_character_)),
             n_persons = x$n_persons,
             n_items = n_distinct(thr$item_id),
             n_steps = nrow(thr),
             n_patterns = n_distinct(x$design$pattern_id),
             n_fixed = sum(thr$beta_se == 0),
             n_left_out = n_distinct(value_or_na(x$left_out, character())),
             neg_loglik = x$fit$est$nll,
             convergence = as.integer(value_or_na(o$convergence, NA_integer_)),
             max_gradient = as.numeric(value_or_na(o$max_gradient, NA_real_)),
             checks = worst_status(x$diagnostics))
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_omni <- function(x, row.names = NULL, optional = FALSE, ...) {
  drop_table_class(as.data.frame(x$subj))
}

# 單次整包的一列摘要（summary(x)$overview；0.34 的 as.data.frame(kits())）
omni_overview <- function(x) {
  subj <- as.data.frame(x$subj)
  item_overview(x$item) |>
    mutate(theta_mean = mean(subj$theta),
           theta_sd = stats::sd(subj$theta),
           n_zero = sum(subj$flag == "zero"),
           n_perfect = sum(subj$flag == "perfect"),
           n_misfit = sum(subj$flag == "misfit"),
           checks = worst_status(x$diagnostics))
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_norm_screen <- function(x, row.names = NULL, optional = FALSE, ...) {
  drop_table_class(x$waves)
}

#' @export
#' @noRd
as.data.frame.kits_norm_fit <- function(x, row.names = NULL, optional = FALSE, ...) {
  m <- x$model
  data.frame(n = nrow(x$data),
             degrees = paste(x$degrees, collapse = ", "),
             neg_loglik = m$value,
             convergence = m$convergence,
             converged = m$converged,
             grad_max = m$grad_max,
             n_at_bound = length(m$at_bound))
}

#' @rdname as.data.frame.kits_results
#' @export
as.data.frame.kits_stats <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$patterns |>
    mutate(n_items = lengths(items), items = map_chr(items, \(its) paste(its, collapse = ", "))) |>
    select(pattern_id, n_items, items, n, max_raw)
}
