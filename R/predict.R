# 0.35.0：base generic 取代幾個匯出的函數（第三代 kits 的方向：能用 generic 的就不另外匯出；1.0 拿掉舊的匯出）
#   predict(item, theta, type)：kits_expected_score()、kits_information()、kits_pcm_prob()
#   predict(norm, newdata)：kits_norm_z()
#   update(link, cut = )：kits_link_screen() -> kits_link_line() -> kits_link_error() 重跑一次
# 數字和舊的函數相同（同一段程式；舊的函數留在內部）

#' Predictions from a calibration, a norm, and refitting a link
#'
#' Base generics that do what several kits functions did until kits 1.0:
#' * `predict(item, theta, type = "score")`: the expected raw score at each theta (until 1.0
#'   `kits_expected_score(item)(theta)`). `type = "info"`: the test information (until 1.0
#'   `kits_information(item)(theta)`). `type = "prob"`: the category probabilities, a long table
#'   (`item_id`, `theta`, `x`, `prob`; until 1.0 `kits_pcm_prob(item, theta)$prob`).
#' * `predict(norm, newdata)`: the same-age z (or percentile) of each score (until 1.0
#'   `kits_norm_z()`).
#' * `update(link, cut = )`: the link again with other screening settings (`cut`, `spread`,
#'   `unit`) or linking error (`n_boot`, `seed`), from its own points. The same numbers as
#'   [kits_linking()] with those settings. A link keeps the SEs of its points only when it was
#'   screened with `spread = "se"`; to switch to `"se"` from another spread, call [kits_linking()].
#'
#' @param object A [kits_item()] or [kits_omni()] result; a [kits_norms()] result; a link
#'   ([kits_linking()]).
#' @param theta Abilities on the calibration scale of the step parameters (logits).
#' @param type For an item: `"score"` (expected raw score), `"info"` (test information) or `"prob"`
#'   (category probabilities). For a norm: `"z"` or `"pct"` (`100 * pnorm(z)`).
#' @param items Optional item ids (default: all items).
#' @param pattern_id Optional: one item pattern of `item$design` (not with `type = "prob"`).
#' @param newdata A [kits_subj()] result (its `theta` and `age_m`), or a data.frame with `age_m`,
#'   the score column (see `score`) and, for a norm by group, the group columns.
#' @param score The score column of `newdata` (a data.frame); default `"D"`.
#' @param cut,spread,unit,n_boot,seed Settings of the link to change (see [kits_linking()]); the
#'   others stay as they were.
#' @param ... Not used: an argument the function does not have stops with an error (class
#'   `kits_error_input`).
#' @return `predict()` on an item: a numeric vector (one value per theta), or for `type = "prob"` a
#'   table. On a norm: a numeric vector, one value per row of `newdata`. `update()` on a link: a
#'   new link.
#' @examples
#' betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5)
#' X <- kits_sim(seq(-3, 3, length.out = 400), betas, seed = 1)
#' item <- kits_item(X, scale = "A")
#' predict(item, c(-2, 0, 2))
#' predict(item, c(-2, 0, 2), type = "info")
#' head(predict(item, 0, type = "prob"))
#'
#' set.seed(1)
#' age <- runif(800, 3, 24)
#' D <- 20 + 15 * log(age) + rnorm(800, 0, 3)
#' norm <- kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1))
#' predict(norm, data.frame(D = c(40, 50, 66), age_m = c(6, 9, 12)))
#'
#' Y <- kits_sim(seq(-1, 5, length.out = 400), list(a2 = c(0, 1), a3 = 0.5, a4 = -0.5, b1 = 1, b2 = 2), seed = 2)
#' link <- kits_linking(kits_item(Y, scale = "B"), item)
#' update(link, cut = 3)
#' @name kits_predict
NULL

#' @rdname kits_predict
#' @export
predict.kits_item <- function(object, theta, type = c("score", "info", "prob"), items = NULL, pattern_id = NULL, ...) {
  no_extra_args(..., fun = "predict")
  type <- match_option(type, c("score", "info", "prob"), "type")
  abort_if(missing(theta), "Give the abilities: predict(item, theta), e.g. predict(item, seq(-3, 3, by = 0.5)).",
           class = "kits_error_input")
  need_theta(theta)
  theta <- as.numeric(theta)
  if (type == "prob") {
    abort_if(!is.null(pattern_id), "`pattern_id` is for type = \"score\" or \"info\"; for \"prob\" give `items`.",
             class = "kits_error_input")
    return(pcm_prob_obj(object, theta, items, call_text(sys.call()))$prob)
  }
  f <- pcm_function(object, items, pattern_id, if (type == "score") "expected_score" else "information")
  f(theta)
}

#' @rdname kits_predict
#' @export
predict.kits_omni <- function(object, ...) predict(object$item, ...)

#' @rdname kits_predict
#' @export
predict.kits_norms <- function(object, newdata, type = c("z", "pct"), score = "D", ...) {
  no_extra_args(..., fun = "predict")
  type <- match_option(type, c("z", "pct"), "type")
  abort_if(missing(newdata), "Give the scores: predict(norm, newdata), with newdata a kits_subj() or a data.frame ",
           "with age_m and the scores (column D, or name it in `score`).", class = "kits_error_input")
  z <- if (inherits(newdata, "kits_subj")) {
    kits_norm_z.kits_subj(newdata, object)$z
  } else {
    abort_if(!is.data.frame(newdata), "`newdata` must be a kits_subj() or a data.frame.", class = "kits_error_input")
    need_cols(newdata, c(score, "age_m"), "newdata")
    by <- object$by
    if (!is.null(by)) need_cols(newdata, by, "newdata")
    kits_norm_z.default(newdata[[score]], newdata$age_m, object, by = if (!is.null(by)) as.data.frame(newdata)[by])
  }
  if (type == "z") z else 100 * stats::pnorm(z)
}

#' @rdname kits_predict
#' @export
update.kits_link <- function(object, cut, spread, unit, n_boot, seed, ...) {
  no_extra_args(..., fun = "update")
  s <- object$settings
  abort_if(is.null(s$kind), "This link was made from your own points (not by kits_linking()), ",
           "so update() cannot rebuild it.", class = "kits_error_input")
  cut <- if (missing(cut)) s$cut else cut
  spread <- if (missing(spread)) s$spread else match_option(spread, c("sd", "mad", "se"), "spread")
  unit <- if (missing(unit)) s$unit else match_option(unit, c("step", "item"), "unit")
  n_boot <- if (missing(n_boot)) s$n_boot else n_boot
  seed <- if (missing(seed)) s$seed else seed
  need_cut(cut)
  need_n_boot(n_boot)
  need_seed(seed)
  abort_if(spread == "se" && !"se_from" %in% names(object$points),
           "This link was screened without the SEs of its points (spread = \"", s$spread, "\"), so it does not keep them; ",
           "for spread = \"se\", call kits_linking() again.", class = "kits_error_input")
  cols <- intersect(c("id", "item", "from", "to", "se_from", "se_to", "step", "domain"), names(object$points))
  pts <- kits_table(as.data.frame(object$points)[cols], "kits_link_points")
  attr(pts, "link") <- list(kind = s$kind, step = s$step, no_anchors = s$no_anchors, key = s$key,
                            from_scale = object$from_scale, to_scale = object$to_scale,
                            n_items = object$n_items, items_total = object$items_total)
  link <- pts |>
    screen_step(cut, spread, unit) |>
    line_step() |>
    error_step(n_boot, seed)
  info <- info_of(object)
  info$settings <- link$settings
  info$updated <- call_text(sys.call())
  link$info <- info
  link
}
