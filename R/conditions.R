# 有類別的錯誤、警告、訊息（內部用）。使用者可以用 tryCatch(..., kits_error_scale = function(e) ...) 接。
# 訊息的各段像 stop() 一樣接起來：kits_abort("a", b, "c", class = "kits_error_data")。
# 錯誤：kits_error_input、kits_error_data、kits_error_items、kits_error_scale、kits_error_fit
# 警告：kits_warning_convergence、kits_warning_scale、kits_warning_norms、kits_warning_data、kits_warning_anchors
# 訊息：kits_message_data、kits_message_scale、kits_message_fit

# 訊息用 cli 的樣式印出（D9 第 4 點），但 conditionMessage() 永遠是原本的文字：不折行、不換掉空白、不解讀 { }。
# 原因：kits 自己會把接到的錯誤訊息存進記錄（例如容器的 $log）和診斷表，文字不能跟著視窗寬度變；
# 測試和 kitsUI 也比對文字。訊息常含 R 程式碼和題號（例如 "{a1, a2}"），所以文字一律當資料，不給 glue 解讀。
# * 錯誤：rlang::abort(use_cli_format = TRUE)。沒有人接時，rlang 用 cli 排版印出（"Error:" 下一行 "! 訊息"，依寬度折行）。
#   類別 c(class, "kits_error", "rlang_error", "error", "condition")；call 是 NULL。
# * 提示：自己發出（和 message() 一樣有 muffleMessage restart，所以 suppressMessages() 照用），沒有人接時用
#   cli::format_message() 排版印到 stderr。類別 c(class, "kits_message", "message", "condition")，和以前相同。
# * 警告：用 base 的 warning()（options(warn = )、延後列出都照 R 的規則），印出的就是 conditionMessage()，不另排版。
#   類別 c(class, "kits_warning", "warning", "condition")，和以前相同。
# 這些都只在出事時跑一次，不在逐人、逐題的迴圈裡；cli 排版只在真的印出時才做。

kits_condition <- function(msg, class, type) {
  msg <- paste0(msg, collapse = "")
  if (identical(type, "error")) {
    return(rlang::error_cnd(class = c(class, "kits_error"), message = msg, call = NULL, use_cli_format = TRUE))
  }
  structure(class = c(class, paste0("kits_", type), type, "condition"), list(message = msg, call = NULL))
}

# 錯誤物件放了別的欄位（例如 $log、$field）時，用這個丟出：和 kits_abort() 一樣用 rlang 印出
kits_stop <- function(cnd) rlang::cnd_signal(cnd)

kits_abort <- function(..., class = "kits_error_input") {
  rlang::abort(paste0(...), class = c(class, "kits_error"), call = NULL, use_cli_format = TRUE)
}

# 檢查：cond 是 TRUE 時停下來，訊息和類別同 kits_abort()（輸入檢查的 if (...) { kits_abort(...) } 寫成一行）
abort_if <- function(cond, ..., class = "kits_error_input") {
  if (cond) kits_abort(..., class = class)
}

kits_warn <- function(..., class) {
  warning(kits_condition(paste0(...), class, "warning"))
}

kits_inform <- function(..., class) {
  msg <- paste0(...)
  cnd <- kits_condition(paste0(msg, "\n"), class, "message")
  withRestarts({
    signalCondition(cnd)
    cat(cli_lines(msg), "\n", sep = "", file = stderr())
  }, muffleMessage = function() NULL)
  invisible()
}

# cli 排版用的文字：{ } 加倍（cli 不解讀），每一行一個元素（第二行起縮排）
cli_lines <- function(msg) {
  lines <- strsplit(msg, "\n", fixed = TRUE)[[1]]
  if (length(lines) == 0) lines <- ""
  lines <- gsub("}", "}}", gsub("{", "{{", lines, fixed = TRUE), fixed = TRUE)
  names(lines) <- c("", rep(" ", length(lines) - 1))
  cli::format_message(lines)
}

#' Condition messages of kits
#'
#' kits errors print with cli's layout (wrapped to the console width); `conditionMessage()` gives the
#' message as written, on one line, so it can be matched and stored.
#' @param c A kits condition.
#' @return The message text.
#' @keywords internal
#' @export
conditionMessage.kits_error <- function(c) paste(c$message, collapse = "\n")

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

