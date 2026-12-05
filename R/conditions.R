# 有類別的錯誤、警告、訊息（內部用）。使用者可以用 tryCatch(..., kits_error_scale = function(e) ...) 接。
# 訊息的各段像 stop() 一樣接起來：kits_abort("a", b, "c", class = "kits_error_data")。
# 錯誤：kits_error_input、kits_error_data、kits_error_items、kits_error_scale、kits_error_fit
# 警告：kits_warning_convergence、kits_warning_scale、kits_warning_norms、kits_warning_data、kits_warning_anchors
# 訊息：kits_message_data、kits_message_scale、kits_message_fit

kits_condition <- function(msg, class, type) {
  structure(class = c(class, paste0("kits_", type), type, "condition"),
            list(message = paste0(msg, collapse = ""), call = NULL))
}

kits_abort <- function(..., class = "kits_error_input") {
  stop(kits_condition(paste0(...), class, "error"))
}

# 檢查：cond 是 TRUE 時停下來，訊息和類別同 kits_abort()（輸入檢查的 if (...) { kits_abort(...) } 寫成一行）
abort_if <- function(cond, ..., class = "kits_error_input") {
  if (cond) kits_abort(..., class = class)
}

kits_warn <- function(..., class) {
  warning(kits_condition(paste0(...), class, "warning"))
}

kits_inform <- function(..., class) {
  message(kits_condition(paste0(paste0(...), "\n"), class, "message"))
}

# 函數沒有的參數（... 只是為了放舊的名字）：說清楚是哪幾個
no_extra_args <- function(..., fun) {
  if (...length() == 0) {
    return(invisible())
  }
  given <- ...names()
  if (is.null(given)) given <- rep("", ...length())
  named <- given[given != ""]
  unnamed <- sum(given == "")
  what <- c(if (length(named) > 0) paste0("`", named, "`", collapse = ", "),
            if (unnamed > 0) sprintf("%d unnamed value(s)", unnamed))
  kits_abort(sprintf("%s() got argument(s) it does not have: %s. See ?%s.", fun, paste(what, collapse = " and "), fun),
             class = "kits_error_input")
}


# 改了名的參數（0.34.0）：舊名照用，但警告；kits 1.0 拿掉。在函數最前面寫
# if (!missing(d)) return(renamed_call(sys.call(), parent.frame(), "d", "x"))
# 把呼叫裡的舊名換成新名，在原來的環境裡再呼叫一次，所以後面沒寫名字的參數照原本的位置對上
renamed_call <- function(call, env, old, new) {
  fun <- sub("^.*::", "", paste(deparse(call[[1]]), collapse = ""))
  kits_warn(sprintf("The argument `%s` of %s() is now called `%s`. The old name will stop working in kits 1.0.",
                    old, fun, new), class = "kits_warning_deprecated")
  names(call)[names(call) == old] <- new
  eval(call, env)
}

# 0.35.0：第三代（kits 1.0）會拿掉或搬走的匯出函數。從 kits 外面呼叫時說一次（每個函數每個 R session 一次），
# kits 自己的函數照常呼叫它們，不說。舊函數的數字不變。options(kits.quiet_deprecated = TRUE) 全部不說（vignette 用）。
DEPRECATED_EXPORTS <- c(
  kits_expected_score = "predict(item, theta)",
  kits_information = "predict(item, theta, type = \"info\")",
  kits_pcm_prob = "predict(item, theta, type = \"prob\")",
  kits_norm_z = "predict(norm, newdata)",
  kits_norm_table = "kits_norms() (its rows are the norm table; as.data.frame(norm))",
  kits_norm_data = "kits_norms()",
  kits_norm_fit = "kits_norms(), and update(norm, degrees = ) for other degrees",
  kits_link_points = "kits_linking()",
  kits_link_screen = "kits_linking(), and update(link, cut = , spread = , unit = ) to screen again",
  kits_link_line = "kits_linking()",
  kits_link_error = "kits_linking(n_boot = ), or update(link, n_boot = )",
  kits_link_has_error = "!is.null(link$draws)",
  kits_screen_rule = "link$settings (cut, spread, unit)",
  kits_stats = "kits_item() (its $stats)",
  kits_cml = "kits_item() (its coef(), vcov() and $fit)",
  kits_thresholds = "coef(item)",
  kits_save_plot = "htmlwidgets::saveWidget() (kitsUI keeps its own copy)",
  algo_cml = "kits_item(); the teaching version moves to jw.tutor",
  algo_esf = "kits_item(); the teaching version moves to jw.tutor",
  algo_jme = "kits_item(); the teaching version moves to jw.tutor",
  algo_pcm = "predict(item, theta, type = \"prob\"); the teaching version moves to jw.tutor",
  algo_thresholds = "coef(item); the teaching version moves to jw.tutor",
  algo_screen = "kits_linking(); the teaching version moves to jw.tutor",
  algo_mean_sigma = "kits_linking(); the teaching version moves to jw.tutor",
  algo_line = "kits_linking(); the teaching version moves to jw.tutor",
  algo_link_error = "kits_linking(n_boot = ); the teaching version moves to jw.tutor",
  algo_lw = "kits_subj(); the teaching version moves to jw.tutor",
  algo_shash = "kits_norms(); the teaching version moves to jw.tutor",
  algo_shash_z = "predict(norm, newdata); the teaching version moves to jw.tutor"
)

deprecated_seen <- new.env(parent = emptyenv())

# 在要拿掉的函數最前面寫 deprecated_export("kits_cml")
deprecated_export <- function(fun) {
  caller <- topenv(parent.frame(2))
  if (identical(caller, topenv(environment(deprecated_export))) || isTRUE(deprecated_seen[[fun]]) ||
      isTRUE(getOption("kits.quiet_deprecated"))) {
    return(invisible())
  }
  assign(fun, TRUE, envir = deprecated_seen)
  kits_warn(sprintf("%s() will be removed in kits 1.0; use %s. (Said once per session.)", fun, DEPRECATED_EXPORTS[[fun]]),
            class = "kits_warning_deprecated")
}
