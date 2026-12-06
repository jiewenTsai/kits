# dplyr::bind_rows() 疊 kits 的表時，也檢查量尺（和 rbind.kits_table() 相同）。
# bind_rows() 用 vctrs 疊表：先用 vec_ptype2() 求共同的型別，再用 vec_cast() 把每張表轉過去。
# vctrs 只看類別的第一個（不看繼承），所以每一對類別都註冊一個方法（.onLoad() 裡註冊）。
# * 兩張 kits 的表、量尺不同：停下來（kits_error_scale）。
# * 同一種 kits 的表：結果留著類別和共同的量尺（診斷和來源拿掉，和 dplyr 的動詞相同）。
# * kits 的表和一般的 data.frame（或 tibble）：警告（kits_warning_scale），結果是 kits 的表。
# * 不同種的 kits 的表（例如 kits_subj 和門檻表）：結果是一般的 data.frame。

# kits 的表的類別（類別的第一個）：kits_table(d, cls) 的每一個 cls 都要在這裡，否則 bind_rows() 不檢查量尺
KITS_TABLE_CLASSES <- c("kits_table", "kits_subj", "kits_subj_table", "kits_pattern_table",
                        "kits_norm_table", "kits_itemfit",
                        "kits_vertical", "kits_precision", "kits_diagnostics", "kits_check",
                        "kits_item_table", "kits_link_points", "kits_link_screen", "kits_norm_data",
                        "kits_resp", "kits_marginal_rel", "kits_item_restscore")

# 一般的表：沒有量尺
PLAIN_TABLE_CLASSES <- c("data.frame", "tbl_df")

# ---- 表的屬性：兩種規則 ----
# 選出一部分（`[`、dplyr 的動詞）：屬性都留著；診斷和來源描述整張表，拿掉；組的欄拿掉了就不再照組
subset_attrs <- function(out, x) {
  keep <- setdiff(names(attributes(x)), c("names", "row.names", "class", "diagnostics", "info"))
  for (a in keep) attr(out, a) <- attr(x, a)
  attr(out, "diagnostics") <- NULL
  attr(out, "info") <- NULL
  if (!all(attr(out, "by") %in% names(out))) attr(out, "by") <- NULL
  out
}

# 疊起來（rbind()、bind_rows()）：只留整串表共同的量尺、beta 的量尺、RP，和合起來的紀錄
# （其他屬性描述一張表，疊起來後不再適用）。parts 裡不是 kits 的表的不算。
check_stack <- function(parts) {
  parts <- Filter(\(p) inherits(p, "kits_table"), parts)
  scales <- recorded(map_chr(parts, scale_of))
  abort_if(length(scales) > 1, "The tables are on different scales: ", paste(scales, collapse = " and "),
           ". Convert them to one scale with kits_convert() first.", class = "kits_error_scale")
  rps <- unique(map_dbl(parts, rp_of))
  abort_if(length(rps) > 1,
           "The tables hold thresholds at different response probabilities (RP): ", paste(100 * rps, collapse = " and "),
           ".")
}

# 有記錄的量尺（不重複）
recorded <- function(scales) unique(scales[!is.na(scales)])

stack_attrs <- function(out, parts) {
  kits <- Filter(\(p) inherits(p, "kits_table"), parts)
  scale <- recorded(map_chr(kits, scale_of))
  beta <- recorded(map_chr(kits, beta_scale_of))
  rp <- unique(map_dbl(kits, rp_of))
  attr(out, "scale") <- if (length(scale) == 1) scale
  attr(out, "beta_scale") <- if (length(scale) == 1 && length(beta) == 1 && beta != scale) beta
  attr(out, "rp") <- if (length(rp) == 1 && rp != 0.5) rp
  attr(out, "links_without_se") <- combine_no_se_records(parts)   # 有一張表的連結誤差沒有帶下來：疊起來也沒有
  attr(out, "raw_theta") <- combine_raw_theta(parts)                # 每張分數表的原始分 -> theta 的來源
  # 1.0：題目表（as.data.frame(item, what = "table")）一個校準一張；疊起來時，各表的常模和 DIF 的標籤相同就留著，
  # 所以疊好的表照樣能 autoplot()
  attr(out, "norm") <- same_attr(kits, "norm")
  attr(out, "dif_labels") <- same_attr(kits, "dif_labels")
  out
}

# 每張表的同一個屬性：都有而且都相同時回傳它，否則 NULL
same_attr <- function(parts, which) {
  vals <- map(parts, \(p) attr(p, which))
  if (length(vals) == 0 || any(map_lgl(vals, is.null))) return(NULL)
  if (all(map_lgl(vals[-1], \(v) identical(v, vals[[1]])))) vals[[1]] else NULL
}

# 共同的型別：同一種 kits 的表
ptype2_same <- function(x, y, ...) {
  check_stack(list(x, y))
  out <- vctrs::df_ptype2(x, y, ...)
  class(out) <- class(x)
  stack_attrs(out, list(x, y))
}

# 共同的型別：不同種的 kits 的表，給一般的 data.frame
ptype2_mixed <- function(x, y, ...) {
  check_stack(list(x, y))
  vctrs::df_ptype2(x, y, ...)
}

# 共同的型別：kits 的表和一般的表（量尺沒有檢查，警告）
ptype2_plain <- function(x, y, ..., kits_first = TRUE) {
  k <- if (kits_first) x else y
  kits_warn("A table without a recorded scale is bound to a table on scale ", scale_label(scale_of(k)),
            ": its scale was not checked.", class = "kits_warning_scale")
  out <- vctrs::df_ptype2(x, y, ...)
  class(out) <- class(k)
  stack_attrs(out, list(k))
}

# 轉到 kits 的表：欄照共同的型別，屬性照 to
cast_to_kits <- function(x, to, ...) {
  out <- vctrs::df_cast(x, to, ...)
  class(out) <- class(to)
  stack_attrs(out, list(to))
}

# 轉到一般的 data.frame（或 tibble）
cast_to_plain <- function(x, to, ...) {
  if (inherits(to, "tbl_df")) vctrs::tib_cast(x, to, ...) else vctrs::df_cast(x, to, ...)
}

# vctrs 的方法（.onLoad() 呼叫）：每一對類別各一個
register_vctrs_methods <- function() {
  ns <- asNamespace("vctrs")
  reg <- function(generic, x_class, y_class, fun) {
    registerS3method(generic, paste(x_class, y_class, sep = "."), fun, envir = ns)
  }
  for (a in KITS_TABLE_CLASSES) {
    for (b in KITS_TABLE_CLASSES) {
      reg("vec_ptype2", a, b, if (a == b) ptype2_same else ptype2_mixed)
      reg("vec_cast", a, b, if (a == b) cast_to_kits else cast_to_plain)
    }
    for (p in PLAIN_TABLE_CLASSES) {
      reg("vec_ptype2", a, p, function(x, y, ...) ptype2_plain(x, y, ..., kits_first = TRUE))
      reg("vec_ptype2", p, a, function(x, y, ...) ptype2_plain(x, y, ..., kits_first = FALSE))
      reg("vec_cast", a, p, cast_to_kits)   # 一般的表轉成 kits 的表（vec_cast.<to>.<from>）
      reg("vec_cast", p, a, cast_to_plain)
    }
  }
  invisible()
}

.onLoad <- function(libname, pkgname) {
  register_vctrs_methods()
}
