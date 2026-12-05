# 給其他套件（例如 jw.tutor）讀 kits 結果的取值函數：不用 ::: 讀內部

#' The scale of a result
#'
#' An accessor for packages that read kits results (for example jw.tutor, which explains
#' them), so they need no internal functions.
#'
#' * `kits_scale()`: the scale label of a result. `what = "beta"` gives the scale of the step
#'   parameters, which stays put when [kits_convert()] moves the thresholds; `NA` when no scale
#'   was recorded, or the result is not on a named scale (responses, DIF). Since 0.35.0 it also
#'   reads [kits_drift()] (its `scale`), and a link or [kits_link_check()] (the scale it links
#'   to, `to_scale`; the other end is `x$from_scale`). Use it instead of `attr(x, "scale")` or
#'   `x$scale`: it works for tables and lists alike.
#'
#' @param x A kits result: [kits_item()], [kits_omni()], [kits_subj()], [kits_drift()], a link, a table
#'   of kits.
#' @param what `"scale"` (the scale of the values) or `"beta"` (the scale of the step parameters).
#' @return One string or `NA`.
#' @examples
#' betas <- list(a1 = c(-1, 0), a2 = 0.5, a3 = -0.5)
#' item <- kits_item(kits_sim(rnorm(300), betas, seed = 1), scale = "demo")
#' kits_scale(item)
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

# 連結的篩選規則，一行（內部用；1.0 前匯出）
kits_screen_rule <- function(x) {
  abort_if(!inherits(x, "kits_link"), "`x` must be a link (kits_linking() or kits_link_line()).",
           class = "kits_error_input")
  screen_rule_text(x$settings)
}

# 連結有沒有重抽（內部用；1.0 前匯出）
kits_link_has_error <- function(x) {
  abort_if(!inherits(x, "kits_link"), "`x` must be a link (kits_linking() or kits_link_line()).",
           class = "kits_error_input")
  link_has_draws(x)
}
