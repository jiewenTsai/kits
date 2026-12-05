# 0.35.0：物件規格的檢查（第三代 kits 的規格，spec 第 2 節裡 1.0 不會改的部分）。
# validate_kits(x)：x 的類別該有的欄位、欄、屬性都在，共同的三樣（量尺、診斷、來源）讀得到。
# 不對時停下來（kits_error_spec），說缺什麼；對時回傳 x。內部用（test-spec.R），1.0 再決定要不要匯出。

SPEC_COLUMNS <- list(
  thresholds = c("item_id", "item_score", "beta", "beta_se", "thr", "thr_se"),
  design = c("pattern_id", "item_id"),
  itemfit = c("item_id", "n", "pvalue", "rir", "infit", "outfit", "flag"),
  subj = c("visit_id", "pattern_id", "raw", "raw_max", "theta", "se", "infit", "outfit", "flag"),
  link_points = c("id", "item", "from", "to", "resid", "resid_final", "z", "flagged", "dropped"),
  drift_items = c("item_id", "max_abs_resid", "drift", "suggest_fix", "reason", "reason_id"),
  drift_fix = c("item_id", "item_score", "beta"),
  diagnostics = c("check", "group", "value", "status", "message", "id"),
  norms = c("age_m", "mu", "sigma", "epsilon", "delta", "n", "neg_loglik"),
  dif = c("item_id", "dif", "se"),
  dif_steps = c("item_id", "item_score", "group_1", "group_2", "diff", "z")
)

SPEC_FIELDS <- list(
  kits_item = c("thresholds", "fit", "stats", "n_persons", "left_out", "design", "scale", "itemfit", "diagnostics", "info"),
  kits_link = c("intercept", "slope", "intercept_error", "slope_error", "n_failed", "n", "dropped", "points",
                "settings", "from_scale", "to_scale", "diagnostics", "info"),
  kits_drift = c("fix", "items", "intercept", "slope", "points", "scale", "diagnostics", "info"),
  kits_omni = c("item", "subj", "scale", "diagnostics", "info"),
  kits_dif = c("items", "steps", "lrtest", "overall", "groups", "anchor", "left_out", "unobserved", "scale",
               "diagnostics", "info"),
  kits_norms = c("table", "coef", "degrees", "by", "fitted", "scale", "diagnostics", "info")
)

validate_kits <- function(x) {
  cls <- intersect(class(x), c("kits_omni", "kits_item", "kits_subj", "kits_resp", "kits_link", "kits_drift", "kits_norms",
                               "kits_dif"))[1]
  spec_need(!is.na(cls), "not a kits result with a spec (class ", paste(class(x), collapse = "/"), ")")
  if (!is.null(SPEC_FIELDS[[cls]])) spec_has(names(x), SPEC_FIELDS[[cls]], cls, "field")
  switch(cls,
    kits_item = {
      spec_table(x$thresholds, "thresholds")
      spec_table(x$design, "design")
      if (!is.null(x$itemfit)) spec_table(x$itemfit, "itemfit")
      spec_need(is.character(x$scale) && length(x$scale) == 1, "kits_item$scale is not one string")
      spec_need(is.matrix(stats::vcov(x)), "vcov(item) is not a matrix")
      spec_need(identical(as.data.frame(coef(x)), as.data.frame(x$thresholds)), "coef(item) is not item$thresholds")
    },
    kits_subj = spec_table(x, "subj"),
    kits_resp = {
      spec_has(names(x), "visit_id", cls, "column")
      spec_need(is.character(attr(x, "items")), "kits_resp has no items attribute")
    },
    kits_link = {
      spec_table(x$points, "link_points")
      spec_need(length(x$n_failed) == 1 && (is.na(x$n_failed) || is.numeric(x$n_failed)),
                "kits_link$n_failed is not one count (or NA)")
      spec_need(length(coef(x)) == 2, "coef(link) is not c(intercept, slope)")
    },
    kits_drift = {
      spec_table(x$items, "drift_items")
      spec_table(x$fix, "drift_fix")
    },
    kits_omni = {
      validate_kits(x$item)
      validate_kits(x$subj)
    },
    kits_norms = {
      spec_table(x$table, "norms")
      spec_need(identical(as.data.frame(x), drop_table_class(as.data.frame(x$table))), "as.data.frame(norms) is not norms$table")
    },
    kits_dif = {
      spec_table(x$items, "dif")
      spec_table(x$steps, "dif_steps")
      spec_has(names(x$lrtest), c("LR", "df", "p", "split", "rule", "groups"), "kits_dif lrtest", "field")
    }
  )
  spec_common(x, cls)
  invisible(x)
}

# 共同的三樣：kits_scale() 是一個字串（NA 可以，例如作答、DIF），kits_provenance() 是 kits_info，診斷表的欄
spec_common <- function(x, cls) {
  s <- kits_scale(x)
  spec_need(is.character(s) && length(s) == 1, cls, ": kits_scale() is not one string")
  info <- tryCatch(kits_provenance(x), error = \(e) NULL)
  spec_need(inherits(info, "kits_info"), cls, ": its info is not a kits_info")
  spec_has(names(info), c("call", "version", "settings", "data"), paste(cls, "info"), "field")
  d <- diagnostics_of(x)
  spec_need(!is.null(d), cls, ": no diagnostics")
  spec_table(d, "diagnostics")
  spec_need(all(d$status %in% c("ok", "note", "warn")), cls, ": a diagnostics status is not ok, note or warn")
  spec_need(!anyNA(d$id), cls, ": a diagnostics row has no id (", paste(d$check[is.na(d$id)], collapse = "; "), ")")
}

spec_table <- function(d, what) {
  spec_need(is.data.frame(d), what, " is not a table")
  spec_has(names(d), SPEC_COLUMNS[[what]], what, "column")
}

spec_has <- function(have, need, what, kind) {
  miss <- setdiff(need, have)
  spec_need(length(miss) == 0, what, " lacks the ", kind, "(s) ", paste(miss, collapse = ", "))
}

spec_need <- function(cond, ...) {
  if (!isTRUE(cond)) kits_abort("Not as the kits object spec: ", ..., ".", class = "kits_error_spec")
}
