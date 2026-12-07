# 診斷表：每個主要結果記下檢查的結果（list 放在 x$diagnostics，data.frame 放在 attr(x, "diagnostics")）。
# 欄位：check、group、value、status（"ok"、"note"、"warn"）、message、id。
# id（0.35.0）：檢查的固定代碼。check 是給人看的文字，可能改；程式要比對時用 id。0.35 放在最後一欄，舊程式照欄名讀不受影響。
# group（1.0）：帶波次、世代（或題本、常模的組）的檢查，把它放在這一欄（字串）；不適用時 NA。一種檢查一個 id（spec §10 第 10 點）。

diag_row <- function(check, value, status, message, group = NA_character_) {
  data.frame(check = check, group = as.character(group), value = as.numeric(value), status = status, message = message,
             id = diag_id(check), stringsAsFactors = FALSE)
}

# check 的文字對到 id：照順序，第一個符合的。有些 check 後面接波次、題本、世代（"reliability, wave 12"），
# 用開頭比對。kits_omni() 的診斷在 check 前加了 "item: "、"subj: "，先拿掉。
DIAG_IDS <- c(
  "^Hessian positive definite$" = "hessian_pd",
  "^coefficients at their limits$" = "coef_at_limits",
  "^common items / items$" = "common_item_share",
  "^(optimizer )?convergence$" = "convergence",
  "^correlation of kept points$" = "points_cor",
  "^diagnostics recomputed$" = "diagnostics_recomputed",
  "^diagnostics$" = "diagnostics_missing",
  "^domain balance of kept points$" = "domain_balance",
  "^domains without kept anchors$" = "domains_no_anchor",
  "^drifted items$" = "drifted_items",
  "^extreme estimates$" = "extreme_estimates",
  "^fixed items left out$" = "fixed_left_out",
  "^groups$" = "groups",
  "^item fit$" = "item_fit",
  "^item parameters from these data$" = "same_data",
  "^item patterns skipped$" = "patterns_skipped",
  "^item patterns tested$" = "patterns_tested",
  "^item patterns$" = "patterns",
  "^items not judged$" = "items_not_judged",
  "^items separated by age$" = "items_by_age",
  "^items left out$" = "items_left_out",
  "^items not compared$" = "items_not_compared",
  "^steps not observed in a group$" = "steps_unobserved",
  "^LR test$" = "lr_test",
  "^overall DIF test$" = "overall_dif_test",
  "^largest \\|dif\\|$" = "largest_dif",
  "^largest \\|step difference\\|$" = "largest_step_diff",
  "^linking error$" = "linking_error",
  "^max delta$" = "max_delta",
  "^max \\|domain line - line\\| at domain means$" = "domain_line_gap",
  "^max \\|gradient\\|$" = "max_gradient",
  "^missing responses$" = "missing",
  "^other items" = "other_items",
  "^person-waves without a group$" = "no_group",
  "^persons used$" = "persons_used",
  "^persons$" = "persons",
  "^points kept$" = "points_kept",
  "^rows without gamma$" = "rows_no_gamma",
  "^same-age groups: assumption$" = "same_age_assumption",
  "^same-age groups: convergence$" = "same_age_convergence",
  "^same-age groups$" = "same_age_groups",
  "^same-age z: SD" = "norm_z_sd",
  "^same-age z: max" = "norm_z_mean",
  "^screening keeps fewer than half$" = "screen_keeps_few",
  "^share dropped$" = "share_dropped",
  "^share of zero" = "share_zero",
  "^share of perfect" = "share_perfect",
  "^share of misfit" = "share_misfit",
  "^slope vs 1$" = "slope_vs_1",
  "^smallest category count$" = "min_category_n",
  "^smallest main item pattern$" = "min_pattern_n",
  "^stacked tables$" = "stacked",
  "^waves left out$" = "waves_left_out",
  "^waves$" = "waves",
  "^reliability, wave" = "reliability_wave",
  "^usable range," = "usable_range",
  "^scale shrinkage," = "scale_shrinkage",
  "^cohorts at wave .* vs linking error$" = "cohorts_vs_link_error",
  "^cohorts at wave .*, SD ratio$" = "cohorts_sd_ratio",
  "^cohorts at wave" = "cohorts_at_wave",
  "^mean below the previous wave," = "mean_falls",
  "^sd_true is 0," = "sd_true_zero",
  "^common items" = "method_common_items",
  "^same-age groups, wave" = "method_same_age",
  "^concurrent CML" = "method_concurrent"
)

diag_id <- function(check) {
  stem <- sub("^(item|subj): ", "", check)
  hit <- vapply(stem, \(s) {
    k <- which(vapply(names(DIAG_IDS), \(re) grepl(re, s), logical(1)))
    if (length(k) == 0) NA_character_ else unname(DIAG_IDS[k[1]])
  }, character(1), USE.NAMES = FALSE)
  hit
}

# 0.35 以前存下來的物件沒有 id，1.0 以前的沒有 group：取診斷時補上（group 放在 check 後面）
with_diag_id <- function(d) {
  if (is.data.frame(d) && "check" %in% names(d) && !"id" %in% names(d)) d$id <- diag_id(d$check)
  if (is.data.frame(d) && "check" %in% names(d) && !"group" %in% names(d)) {
    d$group <- rep(NA_character_, nrow(d))
    at <- match("check", names(d))
    d <- d[c(names(d)[seq_len(at)], "group", setdiff(names(d)[-seq_len(at)], "group"))]
  }
  d
}

# 一個是或否的檢查：bad 時是 status 和 bad_msg，否則 "ok" 和 ok_msg（只算用到的那個訊息）
diag_flag <- function(check, value, bad, status, bad_msg, ok_msg) {
  diag_row(check, value, if (bad) status else "ok", if (bad) bad_msg else ok_msg)
}

diag_table <- function(rows) {
  kits_table(list_rbind(unname(rows)), "kits_diagnostics")
}

# 物件的診斷。kits_subj 疊起來或選過之後沒有診斷：從表裡重算（0 分、滿分、不適配的比例，每個波次的信度）
diagnostics_of <- function(x) {
  d <- if (is.data.frame(x)) attr(x, "diagnostics") else if (is.list(x) && !is.null(names(x))) x$diagnostics
  if (is.null(d) && inherits(x, "kits_subj") && all(c("theta", "se", "flag") %in% names(x)) && nrow(x) > 0) {
    d <- recomputed_subj_diagnostics(x)
  }
  with_diag_id(d)
}

recomputed_subj_diagnostics <- function(x) {
  d <- subj_diagnostics(x)
  first <- diag_row("diagnostics recomputed", nrow(x), "ok",
                    sprintf("for these %d person-waves (the table was stacked or subset)", nrow(x)))
  kits_table(rbind(first, as.data.frame(d)), "kits_diagnostics")
}

plural <- function(n, word) sprintf("%d %s%s", n, word, if (n == 1) "" else "s")

# 印在每個結果最後的一行
checks_line <- function(diag) {
  if (is.null(diag)) {
    return(invisible())
  }
  n_warn <- sum(diag$status == "warn")
  n_note <- sum(diag$status == "note")
  if (n_warn + n_note == 0) {
    cat("Checks: OK\n")
  } else {
    cat(sprintf("Checks: %s (see summary() or kits_check())\n",
                paste(c(if (n_warn > 0) plural(n_warn, "warning"), if (n_note > 0) plural(n_note, "note")), collapse = ", ")))
  }
  invisible()
}

# 印診斷表：一個檢查一行；整張表照 object、status、check、value、message，select() 之後照選的欄；value 印 3 位有效數字，
# message 放最後、不補空白
#' @export
print.kits_diagnostics <- function(x, ...) {
  d <- as.data.frame(x)
  d$id <- NULL   # id 給程式用，不印
  if (ncol(d) == 0 || nrow(d) == 0) {
    return(invisible(x))
  }
  if ("group" %in% names(d) && all(is.na(d$group))) d$group <- NULL   # 沒有組時不印這一欄
  std <- c("object", "status", "check", "group", "value", "message")   # 整張表：照這個順序
  if (all(std[-1] %in% names(d))) d <- d[c(intersect(std, names(d)), setdiff(names(d), std))]
  cols <- map(d, \(v) if (is.numeric(v)) diag_number(v) else ifelse(is.na(v), "", as.character(v)))
  last <- if (names(cols)[length(cols)] == "message") length(cols) else 0
  padded <- imap(cols, \(v, nm) {
    v <- c(nm, v)
    if (match(nm, names(cols)) == last) return(v)
    formatC(v, width = if (is.numeric(d[[nm]])) max(nchar(v)) else -max(nchar(v)))
  })
  lines <- pmap_chr(unname(padded), paste, sep = "  ")   # 一列一個檢查，欄和欄之間兩個空格
  cat(lines, sep = "\n")
  invisible(x)
}

# 診斷表的數字：3 位有效數字，NA 空白
diag_number <- function(v) ifelse(is.na(v), "", formatC(signif(v, 3), format = "g", digits = 3))


#' Diagnostics of one or more results
#'
#' Every main result of kits checks itself when it is made and keeps a diagnostics table
#' (`x$diagnostics` for lists, `attr(x, "diagnostics")` for tables), one row per check; its
#' printout ends with "Checks: OK" or the number of warnings and notes. `kits_check()` collects
#' the tables of several results; an object without diagnostics gets a row saying so (a stacked
#' [kits_subj()] gets its diagnostics recomputed).
#'
#' The checks:
#' * [kits_item()]: convergence, gradient, Hessian, extreme estimates, category counts, item
#'   pattern sizes (note below 400 person-waves) and item fit (infit or outfit outside 0.6 to 1.4).
#' * [kits_subj()]: shares of zero, perfect and misfit scores, and the reliability of each wave.
#' * `as.data.frame(scores, what = "raw_table")`: person-waves who answered items outside the standard form of their wave.
#' * `summary(item, data = )$fit`: whether the item parameters were calibrated on these data.
#' * Links ([kits_linking()]): points kept and dropped, the correlation of the
#'   kept points, the linking error, slope vs 1, the common-item share and the domain balance.
#' * [kits_link_check()]: a check method that differs from the link by more than 2 errors
#'   (or `tol`).
#' * `as.data.frame(item, what = "table")` with `data`: items separated by age.
#' * [kits_norms()]: convergence, gradient, coefficients at their limits, the largest delta, and
#'   the same-age z by age decile.
#' * [kits_norm_screen()]: waves left out. [kits_drift()]: drifted items.
#' * [kits_dif()]: the LR test, the largest step difference, the overall DIF test, the largest |dif|,
#'   items not compared, steps not observed in a group.
#' * `summary(scores, by = c("cohort", "wave_m"))`: scale shrinkage, falling means, and cohorts that differ at a shared wave.
#' * `summary(item, forms = )$precision`: the usable range of each form.
#'
#' Details: `vignette("kits-flow", package = "kits")`, section 6.
#'
#' @section Quality control for a new wave:
#' A short checklist, after Kolen and Brennan (2014; Table 8.8, p. 336, and p. 333):
#' 1. Drift check before fixing: [kits_drift()] against the original calibration (pp. 288-289).
#' 2. Fix to the original calibration: `kits_item(X_new, fixed_params = drift$fix)` (pp. 293-294).
#' 3. Double link: a second route to the target scale ([kits_link_check()]; pp. 295-296).
#' 4. Item pattern n: about 400 person-waves per form (p. 304; the check of [kits_item()]).
#' 5. Common-item share: at least 20% of the items, a content miniature ([kits_linking()]).
#' 6. Consistency with the other cohort at the same age (p. 333; `summary(scores, by = c("cohort", "wave_m"))`).
#' 7. md5 provenance: compare the fingerprints of [kits_info] (p. 333).
#' @references
#' Kolen, M. J., & Brennan, R. L. (2014). *Test equating, scaling, and linking* (3rd ed.). Springer.
#' \doi{10.1007/978-1-4939-0317-7}
#'
#' @param ... Results of kits, named or not (the names label the rows).
#' @param all `FALSE` (the default) keeps only notes and warnings; `TRUE` keeps every check.
#' @return A table (a data.frame), warnings first: `object`, and the diagnostics columns `check`,
#'   `group`, `value`, `status` (`"ok"`, `"note"` or `"warn"`), `message` and `id`. `id` (since 0.35.0)
#'   is a fixed code for the check (for example `"slope_vs_1"`, `"reliability_wave"`): match `id` in
#'   code, since the text of `check` and `message` may change; one kind of check has one id. `group`
#'   (since 1.0) is the wave, cohort, form or norm group a check is about (for example `"12"` for
#'   the reliability at wave 12), `NA` when it is about the whole result. `id` is not printed.
#' @examples
#' betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
#' X <- kits_sim(seq(-3, 3, length.out = 300), betas, seed = 1)
#' item <- kits_item(X)
#' s <- kits_subj(X, item)
#' kits_check(item, s)
#' kits_check(calibration = item, all = TRUE)
#' summary(item)
#' @export
kits_check <- function(..., all = FALSE) {
  objs <- list(...)
  abort_if(length(objs) == 0, "Give one or more results of kits, e.g. kits_check(item, s).")
  exprs <- as.list(substitute(list(...)))[-1]
  nms <- names(objs)
  labels <- map_chr(seq_along(objs), \(i) {
    if (!is.null(nms) && nms[i] != "") nms[i] else object_label(exprs[[i]], i)
  })
  out <- list_rbind(map2(objs, labels, check_rows))
  if (!isTRUE(all)) out <- filter(out, status != "ok")
  out <- arrange(out, match(status, c("warn", "note", "ok")))
  kits_table(out, c("kits_check", "kits_diagnostics"))
}

# kits_check() 的列的名字：物件的名字；不是名字時（例如 do.call() 給的值）寫 "object i"（不帶資料）
object_label <- function(expr, i) {
  if (is.symbol(expr)) as.character(expr) else call_text_or_index(expr, i)
}

call_text_or_index <- function(expr, i) {
  if (is.call(expr)) {
    txt <- call_text(expr)
    if (!grepl("<data>", txt, fixed = TRUE)) return(txt)
  }
  sprintf("object %d", i)
}

# 一個物件的診斷列。沒有診斷時不停下來，給一列說明（這樣其他物件的檢查還在）：
# 疊起來或選過的 kits 表（rbind()、bind_rows()、dplyr 的動詞）給註記；kits_subj 會重算；不是 kits 的結果給警告
check_rows <- function(obj, label) {
  d <- diagnostics_of(obj)
  if (is.null(d)) d <- missing_diagnostics(obj)
  data.frame(object = label, as.data.frame(d))
}

# 沒有診斷的物件的說明列
missing_diagnostics <- function(obj) {
  if (inherits(obj, "kits_table")) {
    return(diag_table(list(diag_row("diagnostics", NA, "note", paste(
      "none kept: the table was stacked (rbind(), bind_rows()) or subset (x[i, ], dplyr verbs), and the diagnostics",
      "described the whole table; check the tables before stacking, e.g. kits_check(sA, sB)")))))
  }
  what <- if (is.object(obj)) class(obj)[1] else if (is.matrix(obj)) "matrix" else typeof(obj)
  diag_table(list(diag_row("diagnostics", NA, "warn",
                           sprintf("not a result of a kits function (a %s), so it has no checks; leave it out", what))))
}

#' @export
print.kits_check <- function(x, ...) {
  if (nrow(x) == 0) {
    cat("Checks: OK (no notes or warnings)\n")
    return(invisible(x))
  }
  NextMethod()
}


#' Summary of a kits result: a short print and the diagnostics
#'
#' Prints a result with its whole diagnostics table. For a link, `theta` adds how much the
#' screening moves the converted values (the line before and after screening at `theta`); for
#' scores converted by [kits_convert()], the summary also shows the links applied, the line they
#' make together and, when every link has draws, the linking error at the mean theta.
#'
#' A calibration does not keep the responses, so the statistics that need them come with `data =`:
#' `summary(item, data = d)` gives the item fit, the item-restscore association and the marginal
#' reliability on `d` (`type` picks which). `summary(item, forms = )` gives the precision of each
#' form across the scale. Each part keeps its own class, so `autoplot(summary(item, data =
#' d)$restscore)` draws it. Until kits 1.0 these came from `kits_itemfit()`,
#' `kits_item_restscore()`, `kits_marginal_rel()` and `kits_precision()`; the numbers are the same.
#' For scores, `summary(s)` also gives the empirical reliability of the scores, from `theta` and
#' `se` alone.
#'
#' Details: tutorial_algorithms/05_checks.html and 06_scale.html; the models tutorial
#' (tutorial_models/kits_models.html), sections 6 and 9.2.
#'
#' @param object A result of kits: [kits_item()], [kits_subj()], [kits_omni()], a link
#'   ([kits_linking()]), [kits_drift()], [kits_norm_screen()], [kits_norms()], [kits_dif()],
#'   [kits_link_check()], or a part of a summary (for example `summary(item, data = d)$fit`).
#' @param digits Decimals to print.
#' @param data For a calibration: responses (as in [kits_subj()]) to compute `type` on, for
#'   example the calibration data or one wave. Default `NULL`: none.
#' @param type With `data`: one or more of `"fit"` (item fit), `"restscore"` (item-restscore
#'   association) and `"reliability"` (marginal reliability). Default: all three; then a
#'   restscore that cannot be computed (no item pattern with `min_n` persons) is skipped with a
#'   note in `skipped` instead of an error.
#' @param forms For a calibration: the forms whose precision to give, as
#'   `as.data.frame(scores, what = "raw_table")` (the standard form of each wave), a named list of
#'   item patterns (character vectors of item ids), or one item pattern. Default `NULL`: none.
#' @param fit_type With `type = "fit"`: `"conditional"` (the default; residuals given the raw
#'   score within the item pattern, so no ability estimate is needed) or `"wle"` (at each
#'   person's WLE; biased downward on short forms).
#' @param min_n With `type = "restscore"`: the smallest number of persons in an item pattern for it
#'   to be tested (skipped patterns get a note in the diagnostics).
#' @param theta For a calibration with `forms`: the grid, on the calibration scale of `object`
#'   (logits). For a link: optional values on the scale the link starts from, for example the
#'   median theta of each wave.
#' @param link With `forms`: optional, a link or a list of links (applied in order) to report the
#'   precision on another scale, for example `list(co, d_link)` for D.
#' @param criterion With `forms`: the largest RMSE of the usable range, on the scale of the
#'   result. `NULL` (the default) means 1 logit of the calibration scale, that is the product of
#'   the slopes of `link`.
#' @param by For scores ([kits_subj()], stacked with `rbind()` when there are several cohorts):
#'   `c("cohort", "wave_m")` or `"wave_m"` gives the statistics of a vertical scale per group, in
#'   `vertical` (see below). Default `NULL`: none.
#' @param extremes With `by`: use the children with a zero or a perfect score (`flag`) in
#'   `sd_true`? `TRUE` (the default) uses every child; `FALSE` leaves them out of both the SD and
#'   the mean error variance.
#' @param ... Not used.
#' @return A `kits_summary` (printed): `object` and `diagnostics`; for a calibration, a link, a
#'   drift check and a one-shot run also `overview`, a one-row data.frame to stack with
#'   `dplyr::bind_rows()` (its columns: [as.data.frame.kits_results]); and
#'   * for a calibration with `data`: `fit` (class `kits_itemfit`), one row per item:
#'     `item_id`, `n` (responses used), `pvalue` (the mean score as a share of the maximum),
#'     `rir` (the item-rest correlation, weighted mean over item patterns), `infit`, `outfit` (mean
#'     squares, expected value 1) and `flag` against 0.6 to 1.4 (Wright & Linacre, 1994):
#'     `"underfit"` (above 1.4), `"overfit"` (below 0.6), `"ok"`. Persons with a zero or a perfect
#'     score are left out (Christensen, Kreiner & Mesbah, 2013). On the calibration data it is
#'     `object$itemfit`. `autoplot()` draws it.
#'   * `restscore` (class `kits_item_restscore`): Kreiner's (2011) test, one row per item and item
#'     pattern with at least `min_n` persons: `item_id`, `pattern_id`, `n`, `gamma_obs` (the
#'     Goodman-Kruskal gamma of item score x rest score), `gamma_exp` (the gamma the PCM implies),
#'     `se` (asymptotic; Goodman & Kruskal, 1972), `z`, `p` and `p_adj` (Benjamini & Hochberg,
#'     1995). `gamma_obs` below `gamma_exp`: the item separates less than the model implies; above:
#'     more (for example local dependence). With large N, look at the size of the difference.
#'     Skipped patterns: `attr(, "skipped")`. `autoplot()` draws it.
#'   * `reliability` (class `kits_marginal_rel`), one row: `n`, `n_items`, `n_patterns`, `mean`,
#'     `sd` (the ability distribution by marginal maximum likelihood with the item parameters
#'     fixed), `marginal` (the marginal reliability: sigma^2 I(theta) / (sigma^2 I(theta) + 1)
#'     averaged over N(mean, sd^2); Green et al., 1984, with sigma^2 in its place), `bechger` (the
#'     reliability of the WLE itself, rho_B; Bechger et al., 2003), `var_wle`, `error_var` ((1 -
#'     rho_B) `var_wle`, the error variance for a single-indicator correction in SEM), `zero`,
#'     `perfect` (shares) and `converged`. Several item patterns are weighted by their persons.
#'     Then the reliability of the raw total score, on the persons who answered every item
#'     (`n_complete`): `alpha` (coefficient alpha) and `omega` (omega total from a one-factor model
#'     by maximum likelihood on the covariance matrix; items treated as continuous).
#'   * for a calibration with `forms`: `precision` (class `kits_precision`), one row per form and
#'     theta: `form`, `theta`, `expected` (E\[theta-hat | theta\] of the WLE, from the raw-score
#'     distribution of the Lord-Wingersky recursion; Thissen et al., 1995), `bias`, `sd`, `rmse`;
#'     `attr(, "ranges")`: per form the usable range where RMSE < `criterion` (`from`, `to`, `min_rmse`,
#'     `at`). `autoplot()` draws the RMSE curves.
#'   * for scores ([kits_subj()]): `reliability`, one row: `n`, `var_theta`, `mean_se2` and
#'     `empirical` = (Var(theta) - mean(se^2)) / Var(theta), over the rows with finite `theta` and
#'     `se` (the empirical reliability of the WLE; no responses needed).
#'   * for a link with `theta`: `screening`, a table with `theta`, `before` (intercept0 + slope0
#'     theta), `after` (intercept + slope theta), `shift`, and with draws `se_link` and
#'     `z` = shift / se_link, on the scale where the link ends (`attr(, "scale")`);
#'   * for converted scores: `conversion`, a list with `chain` (one row per link: `step`, `from`,
#'     `to`, `intercept`, `slope`), the composed `intercept` and `slope`, `from_scale`, `to_scale`,
#'     `theta_mean`, `value_mean` and `se_link` (NA when a link has no draws); one list per
#'     calibration for stacked scores;
#'   * for scores with `by`: `vertical`, a `kits_vertical` table with one row per cohort x wave
#'     (Kolen & Brennan, 2014, pp. 461-469), in the order of cohort and wave: `cohort` (when in
#'     `by` and in the scores), `wave_m`, `n`, `age_med` (median age, when the scores have
#'     `age_m`), `mean`, `sd`, `median`, `P25`, `P75`, `sd_true` (the SD without measurement error;
#'     NA without `se`, or with fewer than 2 children without a zero or perfect score), `growth`,
#'     `effect_size` (Yen, 1986), `p_sup` (P(this wave > the previous wave); NA for the first
#'     wave of a cohort) and `se_link` (the linking error of the mean, when the scores have
#'     `se_link`). `attr(, "cohorts")` compares cohorts at shared waves (`z`, `z_link`,
#'     `sd_ratio`); its `se_link` is the linking error of the difference: when both cohorts'
#'     scores know their chain of links (with resamples), the chains are resampled together, so a
#'     link both cohorts pass through cancels; otherwise the two errors are added as if
#'     independent. `autoplot()` draws it (see [autoplot.kits_vertical()]). Until kits 1.0 this table
#'     came from `kits_vertical()`.
#' @references
#' Bechger, T. M., Maris, G., Verstralen, H. H. F. M., & Béguin, A. A. (2003). Using classical
#' test theory in combination with item response theory. *Applied Psychological Measurement,
#' 27*(5), 319-334. \doi{10.1177/0146621603257518}
#'
#' Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: a practical and
#' powerful approach to multiple testing. *Journal of the Royal Statistical Society B, 57*,
#' 289-300.
#'
#' Christensen, K. B., Kreiner, S., & Mesbah, M. (Eds.). (2013). *Rasch models in health*.
#' ISTE and Wiley.
#'
#' Goodman, L. A., & Kruskal, W. H. (1972). Measures of association for cross classifications,
#' IV: Simplification of asymptotic variances. *Journal of the American Statistical Association,
#' 67*, 415-421.
#'
#' Green, B. F., Bock, R. D., Humphreys, L. G., Linn, R. L., & Reckase, M. D. (1984). Technical
#' guidelines for assessing computerized adaptive tests. *Journal of Educational Measurement,
#' 21*(4), 347-360. \doi{10.1111/j.1745-3984.1984.tb01039.x}
#'
#' Kolen, M. J., & Brennan, R. L. (2014). *Test equating, scaling, and linking* (3rd ed.). Springer.
#' \doi{10.1007/978-1-4939-0317-7}
#'
#' Kreiner, S. (2011). A note on item-restscore association in Rasch models.
#' *Applied Psychological Measurement, 35*, 557-561.
#'
#' Thissen, D., Pommerich, M., Billeaud, K., & Williams, V. S. L. (1995). Item response theory for
#' scores on tests including polytomous items with ordered responses. *Applied Psychological
#' Measurement, 19*(1), 39-49. \doi{10.1177/014662169501900105}
#'
#' Wright, B. D., & Linacre, J. M. (1994). Reasonable mean-square fit values.
#' *Rasch Measurement Transactions, 8*(3), 370.
#'
#' Yen, W. M. (1986). The choice of scale for educational measurement: An IRT perspective.
#' *Journal of Educational Measurement, 23*(4), 299-325. \doi{10.1111/j.1745-3984.1986.tb00252.x}
#' @examples
#' library(dplyr)
#' betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
#' X <- kits_sim(seq(-3, 3, length.out = 300), betas, seed = 1)
#' item <- kits_item(X)
#' summary(item)
#' kits_subj(X, item) |>
#'   summary()
#'
#' # Statistics that need the responses: item fit, item-restscore, marginal reliability
#' item_sum <- summary(item, data = X, min_n = 50)
#' item_sum$fit
#' item_sum$restscore
#' item_sum$reliability
#' library(ggplot2)
#' autoplot(item_sum$restscore)
#'
#' # The precision of two forms across the scale
#' forms <- list(short = c("a1", "a2"), all = c("a1", "a2", "a3", "a4"))
#' summary(item, forms = forms)$precision
#'
#' # Converted scores: the links applied, as one line, and the linking error at the mean
#' item <- kits_item(X, scale = "x")
#' anchors <- tibble(item_id = c("a1", "a2", "a3", "a4"), tau = c(42, 50, 54, 46))
#' d_link <- kits_linking(item, anchors, n_boot = 50)
#' s <- kits_subj(X, item) |>
#'   kits_convert(d_link)
#' s_summary <- summary(s)
#' s_summary
#' s_summary$conversion$se_link
#'
#' # A link: how much the screening moves the converted values
#' link_summary <- summary(d_link, theta = c(-1, 0, 1, 2))
#' link_summary
#' link_summary$screening
#'
#' # A vertical scale: growth, variability and separation by cohort x wave
#' persons <- tibble(visit_id = rownames(X), cohort = "M03", wave_m = rep(c(12, 24), each = 150))
#' s_waves <- kits_subj(X, item, persons = persons)
#' v <- summary(s_waves, by = c("cohort", "wave_m"))$vertical
#' v
#' autoplot(v, type = "median")
#' @name summary.kits_results
NULL

kits_summary <- function(object, digits = 2, ...) {
  need_digits(digits)
  structure(list(object = object, diagnostics = diagnostics_of(object), digits = digits), class = "kits_summary")
}

#' @rdname summary.kits_results
#' @export
summary.kits_item <- function(object, digits = 2, data = NULL, type = c("fit", "restscore", "reliability"),
                              forms = NULL, fit_type = c("conditional", "wle"), min_n = 100,
                              theta = seq(-6, 6, by = 0.1), link = NULL, criterion = NULL, ...) {
  call <- call_text(sys.call(), "summary")
  out <- kits_summary(object, digits)
  out$overview <- item_overview(object)   # 一列的摘要（0.34 的 as.data.frame(item)）
  all_types <- c("fit", "restscore", "reliability")
  type_given <- !missing(type)
  abort_if(!is.character(type) || length(type) == 0 || anyNA(type) || !all(type %in% all_types),
           "`type` must be one or more of \"fit\", \"restscore\", \"reliability\".", class = "kits_error_input")
  if (!is.null(data)) {
    # 1.0：原本的 kits_itemfit()、kits_item_restscore()、kits_marginal_rel()（spec §7.2、§10 第 1、2 點）。
    # 數字和原本的函數相同；info 的呼叫換成這次的 summary()
    if ("fit" %in% type) {
      fit_type <- match_option(fit_type, c("conditional", "wle"), "fit_type")
      out$fit <- with_call(kits_itemfit(data, object, type = fit_type), call)
    }
    if ("restscore" %in% type) {
      need_min_n(min_n)
      rs <- tryCatch(kits_item_restscore(data, object, min_n = min_n),
                     kits_error_data = function(e) if (type_given) stop(e) else e)
      if (inherits(rs, "error")) {
        # 預設的 type（全部）時，人數不夠的 restscore 不讓整個 summary 停下來：記在 skipped
        out$skipped <- c(restscore = conditionMessage(rs))
      } else {
        out$restscore <- with_call(rs, call)
      }
    }
    if ("reliability" %in% type) out$reliability <- with_call(kits_marginal_rel(data, object), call)
  } else if (type_given) {
    kits_abort("`type` needs `data`: summary(item, data = d, type = ...).", class = "kits_error_input")
  }
  if (!is.null(forms)) {
    # 1.0：原本的 kits_precision()
    out$precision <- with_call(kits_precision(object, forms, theta = theta, link = link, criterion = criterion), call)
  }
  out
}

# 結果的 info 換成另一個呼叫（summary() 裡算的部分：記下使用者打的 summary(...)）
with_call <- function(x, call) {
  if (is.data.frame(x)) {
    info <- attr(x, "info")
    if (!is.null(info)) {
      info$call <- call
      attr(x, "info") <- info
    }
  } else if (!is.null(x$info)) {
    x$info$call <- call
  }
  x
}
#' @rdname summary.kits_results
#' @export
summary.kits_table <- function(object, digits = 2, by = NULL, extremes = TRUE, ...) {
  out <- kits_summary(object, digits)
  out$conversion <- conversion_summary(object)   # 換算過的分數：一串連結合成的線（R/line.R）
  if (inherits(object, "kits_subj")) out$reliability <- empirical_rel(object)
  if (!is.null(by)) out$vertical <- summary_by(object, by, extremes, call_text(sys.call(), "summary"))
  out
}

# 分數的實徵信度（summary(subj)$reliability，spec §10 第 1 點；不需要作答）：
#   (Var(theta) - mean(se^2)) / Var(theta)，只用 theta 和 se 都是有限值的列。
# 這是 WLE 的實徵信度（例如 TAM 的 WLE reliability）；要邊際信度（rho_m、Bechger 的 rho_B）用
# summary(item, data = d, type = "reliability")。沒有 theta 或 se 欄，或少於 3 列時 NULL
empirical_rel <- function(x) {
  if (!all(c("theta", "se") %in% names(x))) {
    return(NULL)
  }
  ok <- is.finite(x$theta) & is.finite(x$se)
  if (sum(ok) < 3) {
    return(NULL)
  }
  var_theta <- stats::var(x$theta[ok])
  mean_se2 <- mean(x$se[ok]^2)
  data.frame(n = sum(ok), var_theta = var_theta, mean_se2 = mean_se2,
             empirical = (var_theta - mean_se2) / var_theta)
}

# summary(scores, by = c("cohort", "wave_m"))（1.0，原 kits_vertical()）：每個世代 x 波次的垂直量尺統計。
# by 只能是 wave_m，或 cohort 和 wave_m；只有 wave_m 時不分世代（cohort 欄不用）。
summary_by <- function(x, by, extremes, call) {
  abort_if(!is.character(by) || length(by) == 0 || anyNA(by) || !all(by %in% c("cohort", "wave_m")) ||
             !"wave_m" %in% by || anyDuplicated(by) > 0,
           "`by` must be c(\"cohort\", \"wave_m\") or \"wave_m\".", class = "kits_error_input")
  if (!"cohort" %in% by && "cohort" %in% names(x)) x$cohort <- NULL
  kits_vertical(x, extremes = extremes, call = call)
}
#' @rdname summary.kits_results
#' @export
summary.kits_omni <- function(object, digits = 2, ...) {
  out <- kits_summary(object, digits)
  out$overview <- omni_overview(object)
  out
}
#' @rdname summary.kits_results
#' @export
summary.kits_link <- function(object, digits = 2, theta = NULL, ...) {
  out <- kits_summary(object, digits)
  out$overview <- link_overview(object)   # 一列的摘要（0.34 的 as.data.frame(link)）
  if (!is.null(theta)) out$screening <- screening_shift(object, theta)
  out
}
#' @rdname summary.kits_results
#' @export
summary.kits_drift <- function(object, digits = 2, ...) {
  out <- kits_summary(object, digits)
  out$overview <- drift_overview(object)
  out
}
#' @rdname summary.kits_results
#' @export
summary.kits_norm_screen <- kits_summary

#' @rdname summary.kits_results
#' @param x A `kits_summary`.
#' @export
print.kits_summary <- function(x, ...) {
  obj <- x$object
  if (is.data.frame(obj)) {
    cat(table_header(obj, x$digits), sep = "\n")
  } else if (inherits(obj, "kits_item")) {
    # 題目物件只印頭兩行（步驟表看 print(item)、coef(item)）；檢查結果在最後的 Diagnostics
    if (print_item_head(obj, x$digits, 0, table = FALSE)) cat(itemfit_lines(obj), sep = "\n")
  } else {
    print(obj, digits = x$digits)
  }
  if (!is.null(x$screening)) {
    cat("Screening: the line before (all points) and after, at theta (shift = after - before):\n")
    print(format_table(x$screening, x$digits), row.names = FALSE, right = TRUE)
  }
  if (!is.null(x$conversion)) print_conversion(x$conversion, x$digits)
  if (!is.null(x$reliability) && !inherits(x$reliability, "kits_marginal_rel")) {
    cat(sprintf("Empirical reliability (Var(theta) - mean(se^2)) / Var(theta): %s (n = %d) ($reliability)\n",
                format(round(x$reliability$empirical, x$digits + 1)), x$reliability$n))
  }
  for (part in c("fit", "restscore", "reliability", "precision")) {
    if (!is.null(x[[part]]) && !(part == "reliability" && !inherits(x[[part]], "kits_marginal_rel"))) {
      cat(sprintf("\n$%s:\n", part))
      print(x[[part]], digits = if (part == "restscore") max(x$digits, 3) else x$digits)
    }
  }
  if (!is.null(x$skipped)) {
    cat(sprintf("Skipped %s: %s\n", names(x$skipped), x$skipped), sep = "")
  }
  if (!is.null(x$vertical)) {
    cat("By ", paste(setdiff(c("cohort", "wave_m"), if (!"cohort" %in% names(x$vertical)) "cohort"), collapse = " x "),
        " ($vertical):\n", sep = "")
    print(x$vertical, digits = x$digits)
  }
  if (is.null(x$diagnostics)) {
    cat("No diagnostics recorded.\n")
  } else {
    cat("Diagnostics:\n")
    print(x$diagnostics)
  }
  invisible(x)
}

# 表格的簡短說明（summary() 用；kits_subj 的 print 也用）
table_header <- function(x, digits = 2) {
  if (inherits(x, "kits_subj")) {
    flags <- table(factor(x$flag, levels = c("ok", "misfit", "zero", "perfect")))
    th <- x$theta
    return(c(sprintf("<kits_subj> %d person-waves; scale: %s", nrow(x), scale_label(scale_of(x))),
             if (length(th) > 0) sprintf("  theta mean %s, SD %s, range %s to %s; flags: %s", fmt(mean(th), digits),
                                         fmt(stats::sd(th), digits), fmt(min(th), digits), fmt(max(th), digits),
                                         paste(names(flags), flags, sep = " ", collapse = ", "))))
  }
  if (inherits(x, "kits_norms")) {
    return(sprintf("<kits_norms> ages %s to %s months (%d rows); scale: %s", format(min(x$age_m)), format(max(x$age_m)),
                   nrow(x), scale_label(scale_of(x))))
  }
  if (inherits(x, "kits_itemfit")) {
    return(sprintf("<kits_itemfit> %d items; infit %s to %s, outfit %s to %s", nrow(x), fmt(min(x$infit, na.rm = TRUE), digits),
                   fmt(max(x$infit, na.rm = TRUE), digits), fmt(min(x$outfit, na.rm = TRUE), digits),
                   fmt(max(x$outfit, na.rm = TRUE), digits)))
  }
  if (inherits(x, "kits_subj_table")) {
    return(sprintf("<kits_subj_table> standard form of %d wave(s), %d rows; scale: %s", length(unique(x$wave_m)), nrow(x),
                   scale_label(scale_of(x))))
  }
  if (inherits(x, "kits_vertical")) {
    return(sprintf("<kits_vertical> %d cohort x wave group(s); scale: %s", nrow(x), scale_label(scale_of(x))))
  }
  if (inherits(x, "kits_precision")) {
    return(sprintf("<kits_precision> %d form(s); RMSE criterion %s; scale: %s", length(unique(x$form)),
                   format(signif(attr(x, "criterion"), 3)), scale_label(scale_of(x))))
  }
  sprintf("<%s> %d rows", class(x)[1], nrow(x))
}
