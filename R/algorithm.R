# kits_algorithm() 搬到 jw.tutor 套件（tutor()）：kits 留計算，jw.tutor 留教學。
# 這一版留一個轉接：有裝 jw.tutor 時交給 jw.tutor::tutor()，並說一聲；下一版拿掉。

#' The algorithm behind a result (moved to jw.tutor)
#'
#' `kits_algorithm()` moved to the jw.tutor package as `jw.tutor::tutor()`, together with the
#' teaching scripts that used to be in `inst/scripts`: kits keeps the computation, jw.tutor the
#' teaching. This version passes the call on to `jw.tutor::tutor()` when jw.tutor is installed,
#' with a deprecation warning; the next version of kits removes it.
#'
#' @param x A kits result or a topic, as in `jw.tutor::tutor()`.
#' @return What `jw.tutor::tutor()` returns.
#' @examples
#' \dontrun{
#' # install.packages("remotes"); remotes::install_github("jiewenTsai/jw.tutor")
#' jw.tutor::tutor("cml")
#' }
#' @export
kits_algorithm <- function(x) {
  kits_warn("kits_algorithm() moved to the jw.tutor package: use jw.tutor::tutor(x). ",
            "kits_algorithm() will be removed in the next version of kits.", class = "kits_warning_deprecated")
  if (!requireNamespace("jw.tutor", quietly = TRUE)) {
    kits_abort("Install jw.tutor first: remotes::install_github(\"jiewenTsai/jw.tutor\"); then jw.tutor::tutor(x).",
               class = "kits_error_input")
  }
  jw.tutor::tutor(x)
}
