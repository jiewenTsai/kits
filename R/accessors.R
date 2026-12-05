# 給其他套件（例如 jw.tutor）讀 kits 結果的取值函數：不用 ::: 讀內部

#' The scale, the screening rule and the linking error of a result
#'
#' Small accessors for packages that read kits results (for example jw.tutor, which explains
#' them), so they need no internal functions.
#'
#' * `kits_scale()`: the scale label of a result. `what = "beta"` gives the scale of the step
#'   parameters, which stays put when [kits_convert()] moves the thresholds; `NA` when no scale
#'   was recorded, or the result is not on a named scale (responses, DIF). Since 0.35.0 it also
#'   reads [kits_drift()] (its `scale`), and a link or [kits_link_check()] (the scale it links
#'   to, `to_scale`; the other end is `x$from_scale`). Use it instead of `attr(x, "scale")` or
#'   `x$scale`: it works for tables and lists alike.
#' * `kits_screen_rule()`: the screening rule of a link as one line, for example
#'   `"|e| > 2 SD(e)"`.
#' * `kits_link_has_error()`: whether a link carries resamples for its linking error
#'   (`n_boot > 0`).
#'
#' @param x A kits result: [kits_item()], [kits()], [kits_subj()], [kits_drift()], a link, a table
#'   of kits, or (for the two link functions) [kits_linking()] or [kits_link_line()].
#' @param what `"scale"` (the scale of the values) or `"beta"` (the scale of the step parameters).
#' @return `kits_scale()`: one string or `NA`; `kits_screen_rule()`: one string;
#'   `kits_link_has_error()`: `TRUE` or `FALSE`.
#' @examples
#' betas <- list(a1 = c(-1, 0), a2 = 0.5, a3 = -0.5)
#' item <- kits_item(kits_sim(rnorm(300), betas, seed = 1), scale = "demo")
#' kits_scale(item)
#'
#' own <- data.frame(id = paste0("p", 1:6), item = paste0("p", 1:6), from = c(-2, -1, 0, 1, 2, 3),
#'                   to = c(-1, 0, 1, 2, 3, 4.5))
#' link <- kits_link_error(kits_link_line(kits_link_screen(own)), n_boot = 50, seed = 1)
#' kits_screen_rule(link)
#' kits_link_has_error(link)
#' @export
kits_scale <- function(x, what = c("scale", "beta")) {
  what <- match.arg(what)
  if (what == "beta") {
    return(beta_scale_of(x))
  }
  s <- scale_of(x)
  # 0.35.0：其他把量尺記在欄位的 list 也讀得到（kits_drift 的 $scale；連結和連結檢查的 $to_scale）
  if (is.na(s) && is.list(x) && !is.data.frame(x)) {
    field <- if (!is.null(x$to_scale)) x$to_scale else x$scale
    if (is.character(field) && length(field) == 1) s <- field
  }
  s
}

#' @rdname kits_scale
#' @export
kits_screen_rule <- function(x) {
  deprecated_export("kits_screen_rule")
  abort_if(!inherits(x, "kits_link"), "`x` must be a link (kits_linking() or kits_link_line()).",
           class = "kits_error_input")
  screen_rule_text(x$settings)
}

#' @rdname kits_scale
#' @section Lifecycle:
#' Since 0.35.0 these are scheduled to be removed in kits 1.0. They still work and give the same numbers; called from outside kits, each warns once per R session (class `kits_warning_deprecated`).
#' * `kits_link_has_error()`: use `!is.null(link$draws)`.
#' * `kits_screen_rule()`: use `link$settings` (cut, spread, unit).
#' @export
kits_link_has_error <- function(x) {
  deprecated_export("kits_link_has_error")
  abort_if(!inherits(x, "kits_link"), "`x` must be a link (kits_linking() or kits_link_line()).",
           class = "kits_error_input")
  link_has_draws(x)
}
