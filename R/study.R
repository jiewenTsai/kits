# 容器（kits 1.0）：一個縱貫研究的狀態。題庫、題目版本、連結、輪次、紀錄、設定都在一個物件裡，
# 每個操作回傳新的物件（不就地修改；Shiny 的 reactive 才看得到變化）。規格見 gen3-object-spec.md §9。
#
# 開發中的暫名：建構函數 kits()、類別 "kits"。和 v1-shape 分支合併時（舊的 kits() 改名
# kits_omni()、類別 kits_omni），改成匯出的 kits() 和類別 "kits"。
#
# 量尺 = 領域 × 世代，兩欄分開存（domain、cohort），不再串成一個字串；顯示用 study_scale_label()。

# summarise()、count() 用到的欄名
utils::globalVariables(c("wave_m", "round", "id", "from", "n_pass", ".chain", "chain_src", "chain_src_1"))

# ---- 表的欄位 ----------------------------------------------------------------------------------------------------

# 每張表的欄位和型別（character、integer、double）。順序就是規格的順序
STUDY_TABLES <- list(
  # 每一輪一列：status 是 ok（正常）、flagged（有量尺被標記，照常校準）
  rounds = c(round = "character", created = "character", status = "character", kits = "character"),
  # 每一輪用了哪些資料（檔名或 "data"、md5）
  sources = c(round = "character", file = "character", md5 = "character"),
  # 題庫：舊的 beta 永遠不變；round 是這個步驟加進來的那一輪
  bank = c(domain = "character", cohort = "character", item_id = "character", item_score = "integer",
           beta = "double", beta_se = "double", round = "character"),
  # 題目版本：題庫（domain、cohort）裡的 item_id 目前叫 current_id；data_cohort 是用這個版本的資料的世代
  # （借題庫時，新版本只給借的那個世代用）
  versions = c(domain = "character", cohort = "character", item_id = "character", current_id = "character",
               data_cohort = "character"),
  # 連結：一條連結一列（link 是名字）。kind 是 internal（世代 -> 參照世代）或 anchors（-> D）
  link_info = c(link = "character", kind = "character", to_domain = "character", to_cohort = "character",
                step = "character", cut = "double", spread = "character", unit = "character",
                n_boot = "integer", seed = "integer", key = "character", round = "character"),
  # 連結用在哪些量尺（D 連結延伸到新的參照世代量尺時加列，不改點、不重估）
  link_from = c(link = "character", domain = "character", cohort = "character", round = "character"),
  # 連結的點（凍結）：一個共同步驟或錨題一列
  link_points = c(link = "character", id = "character", item = "character", from = "double", to = "double",
                  domain = "character"),
  # 各題庫校準過的波次
  waves = c(domain = "character", cohort = "character", wave_m = "double", round = "character"),
  # 各題庫 × 資料的世代 × 波次的能力值摘要（校準的量尺上）與月齡中位數：垂直量尺用
  wave_summary = c(domain = "character", cohort = "character", data_cohort = "character", wave_m = "double",
                   n = "integer", p25 = "double", p50 = "double", p75 = "double", age_med = "double",
                   round = "character"),
  # 題目的通過步（得分至少 step 算通過）；沒列的題是 1。新版本沿用原題號的設定
  pass_steps = c(item_id = "character", step = "integer", round = "character"),
  # 紀錄：id 是固定代碼（STUDY_LOG_IDS），detail 是英文說明（不承諾文字）
  log = c(round = "character", domain = "character", cohort = "character", item_id = "character",
          id = "character", detail = "character")
)

STUDY_OPTIONAL <- list(link_info = "key")

# 紀錄的固定代碼（程式比對這些，不比對 detail 的文字）
STUDY_LOG_IDS <- c(
  "calibration_free", "calibration_fixed", "drift", "new_version", "capped", "flag", "stop", "error",
  "d_extended", "borrowed_bank", "bank_choice", "no_cml_kept", "category_kept", "category_left_out",
  "drift_not_judged", "excluded", "estimate_warning", "settings",
  "link_internal", "link_d", "link_skipped", "pass_step"
)

STUDY_WAVE_UNITS <- c("months", "years", "waves")
STUDY_STATUS <- c("ok", "flagged")

# ---- 設定 --------------------------------------------------------------------------------------------------------

# 預設設定（研究層級、跨輪沿用；單次計算的參數留在零件函數）。改設定：update(x, settings = list(...))
study_default_settings <- function() {
  list(
    # 偏移把關，同 kits_drift() 的預設
    drift = list(cut = 2, min_n = 30),
    # 標記（不停下來）：偏移題 > max(1, flag_share x 已判斷題)，或可固定的題 < flag_fixed。
    # flag_fixed 是 NA 時依題數：min(5, max(1, ceiling(題數 / 2)))
    round = list(flag_share = 0.2, flag_fixed = NA_real_),
    # 借另一世代的題庫（同領域、涵蓋這個波次、已有到參照世代的內部連結）；只在波次單位是月時用
    bank = list(borrow = TRUE),
    # 新分數步要從題庫最高步往上連續；超過的分數併為能用的最高分
    categories = list(cap = TRUE),
    # 連結的篩選和連結誤差；D 連結至少要幾個錨題
    link = list(cut = 2, spread = "sd", unit = "step", n_boot = 2000L, seed = 1L, min_anchors = 3L),
    # 個人分數換算時要不要帶連結誤差（se_link、se_total）
    score = list(se_link = TRUE)
  )
}

# 合併設定：只能改已有的名字；型別和範圍由 check_study_settings() 檢查
merge_study_settings <- function(old, new) {
  if (is.null(new)) {
    return(old)
  }
  abort_if(!is.list(new) || is.null(names(new)) || any(names(new) == ""),
           "`settings` must be a named list, e.g. list(drift = list(cut = 2.5)).")
  bad <- setdiff(names(new), names(old))
  abort_if(length(bad) > 0, "Unknown settings group(s): ", paste(bad, collapse = ", "),
           ". The groups are: ", paste(names(old), collapse = ", "), ".")
  for (g in names(new)) {
    abort_if(!is.list(new[[g]]) || is.null(names(new[[g]])),
             sprintf("`settings$%s` must be a named list, e.g. list(%s = ...).", g, names(old[[g]])[1]))
    bad <- setdiff(names(new[[g]]), names(old[[g]]))
    abort_if(length(bad) > 0, sprintf("Unknown setting(s) in `%s`: %s. The settings are: %s.", g,
                                      paste(bad, collapse = ", "), paste(names(old[[g]]), collapse = ", ")))
    old[[g]] <- utils::modifyList(old[[g]], new[[g]])
  }
  check_study_settings(old)
  old
}

check_study_settings <- function(s) {
  one_num <- \(v, nm, lower = 0, na = FALSE) {
    ok <- is.numeric(v) && length(v) == 1 && ((na && is.na(v)) || (!is.na(v) && is.finite(v) && v >= lower))
    abort_if(!ok, sprintf("`settings$%s` must be one number >= %s%s.", nm, lower, if (na) " (or NA)" else ""))
  }
  one_num(s$drift$cut, "drift$cut", lower = 0)
  one_num(s$drift$min_n, "drift$min_n", lower = 1)
  one_num(s$round$flag_share, "round$flag_share", lower = 0)
  one_num(s$round$flag_fixed, "round$flag_fixed", lower = 1, na = TRUE)
  for (nm in c("bank$borrow", "categories$cap", "score$se_link")) {
    parts <- strsplit(nm, "$", fixed = TRUE)[[1]]
    v <- s[[parts[1]]][[parts[2]]]
    abort_if(!is.logical(v) || length(v) != 1 || is.na(v), sprintf("`settings$%s` must be TRUE or FALSE.", nm))
  }
  one_num(s$link$cut, "link$cut", lower = 0)
  abort_if(!isTRUE(s$link$spread %in% c("sd", "mad", "se")), "`settings$link$spread` must be \"sd\", \"mad\" or \"se\".")
  abort_if(!isTRUE(s$link$unit %in% c("step", "item")), "`settings$link$unit` must be \"step\" or \"item\".")
  one_num(s$link$n_boot, "link$n_boot", lower = 0)
  one_num(s$link$seed, "link$seed", lower = -.Machine$integer.max)
  one_num(s$link$min_anchors, "link$min_anchors", lower = 3)
  invisible(s)
}

# ---- 建立 --------------------------------------------------------------------------------------------------------

# reference：參照世代（內部連結的目標、D 連結的起點），建立後不能改。wave_unit：wave_m 的單位，建立後不能改。
# tables：從已有的表建物件（例如 kitsUI 讀舊的固定檔後轉過來），名字是 STUDY_TABLES 的名字；沒給的表是空的。
# 存檔：saveRDS()／readRDS()；kits 不另寫存讀函數。

#' A measurement study: the container of kits
#'
#' `kits()` starts a study. The study holds the item bank, the item versions, the links, the rounds,
#' a log and the settings, and grows one round at a time with [update()][update.kits]. Each update
#' returns a new object; the old one does not change. Save it with [saveRDS()] and read it back with
#' [readRDS()].
#'
#' @param reference The reference cohort, e.g. `"M03"`: the target of the internal links and the
#'   start of the link to D. It cannot change later.
#' @param wave_unit The unit of `wave_m`: `"months"` (default), `"years"` or `"waves"`.
#' @param settings Changes to the default settings, a named list of groups (`drift`, `round`,
#'   `bank`, `categories`, `link`, `score`); see `kits()$settings` for the names and defaults.
#' @param tables Tables to build the study from (for example a study kept by another program), named
#'   as the tables of the study; tables not given are empty. They are checked, with their types fixed.
#' @return A `kits` object: a list with `design`, `settings`, the tables (`rounds`, `sources`, `bank`,
#'   `versions`, `link_info`, `link_from`, `link_points`, `waves`, `wave_summary`, `pass_steps`,
#'   `log`) and `info`.
#' @seealso [update.kits()] to add a round, links, pass steps or settings; [predict.kits()] for the person
#'   scores; `as.data.frame(x, what = )` for the tables and queries (a data.frame).
#' @examples
#' st <- kits()
#' st
#' d <- as.data.frame(kitm03$responses)
#' d <- d[d$domain == "lan" & d$wave_m %in% c(3, 6, 12), ]
#' st <- update(st, data = d)
#' summary(st)
#' head(as.data.frame(st))
#'
#' # Person scores, computed from the bank
#' head(predict(st, d))
#' # Tables: the plan, the item table, the raw-score table, the vertical summary
#' as.data.frame(st, what = "plan", newdata = d)
#' head(as.data.frame(st, what = "raw_table", newdata = d))
#' @export
kits <- function(reference = "M03", wave_unit = c("months", "years", "waves"), settings = NULL,
                      tables = NULL) {
  call <- call_text(sys.call())
  abort_if(!is.character(reference) || length(reference) != 1 || is.na(reference) || !nzchar(reference),
           "`reference` must be one cohort name, e.g. \"M03\".")
  wave_unit <- match_option(wave_unit, STUDY_WAVE_UNITS, "wave_unit")
  settings <- merge_study_settings(study_default_settings(), settings)
  out <- c(list(design = list(reference = reference, wave_unit = wave_unit), settings = settings),
           study_tables(tables))
  out$info <- make_info(call, settings = settings)
  validate_study(structure(out, class = "kits"))
}

# 空的表，或把給的表整理成規格的欄位和型別
study_tables <- function(tables = NULL) {
  if (!is.null(tables)) {
    abort_if(!is.list(tables) || is.data.frame(tables) || is.null(names(tables)),
             "`tables` must be a named list of data.frames, e.g. list(bank = bank).")
    bad <- setdiff(names(tables), names(STUDY_TABLES))
    abort_if(length(bad) > 0, "Unknown table(s) in `tables`: ", paste(bad, collapse = ", "),
             ". The tables are: ", paste(names(STUDY_TABLES), collapse = ", "), ".")
  }
  imap_tables <- map(names(STUDY_TABLES), \(nm) study_table(tables[[nm]], nm))
  stats::setNames(imap_tables, names(STUDY_TABLES))
}

study_table <- function(x, name) {
  cols <- STUDY_TABLES[[name]]
  if (is.null(x)) {
    x <- as.data.frame(map(cols, \(type) vector(type, 0)), stringsAsFactors = FALSE)
    return(x)
  }
  abort_if(!is.data.frame(x), sprintf("`tables$%s` must be a data.frame.", name))
  # 可以少給的欄（補 NA）：link_info$key（錨題的版本，舊的表沒有）
  for (nm in intersect(STUDY_OPTIONAL[[name]], setdiff(names(cols), names(x)))) x[[nm]] <- NA
  miss <- setdiff(names(cols), names(x))
  abort_if(length(miss) > 0, sprintf("`tables$%s` lacks column(s): %s.", name, paste(miss, collapse = ", ")),
           class = "kits_error_spec")
  x <- as.data.frame(x, stringsAsFactors = FALSE)[names(cols)]
  for (nm in names(cols)) {
    v <- x[[nm]]
    if (is.factor(v)) v <- as.character(v)
    conv <- switch(cols[[nm]], character = as.character(v), integer = suppressWarnings(as.integer(v)),
                   double = suppressWarnings(as.double(v)))
    lost <- !is.na(v) & is.na(conv)
    abort_if(any(lost), sprintf("`tables$%s$%s` must be %s; %d value(s) are not.", name, nm, cols[[nm]], sum(lost)),
             class = "kits_error_spec")
    if (cols[[nm]] == "integer" && is.numeric(v)) {
      abort_if(any(!is.na(v) & v != conv), sprintf("`tables$%s$%s` must be whole numbers.", name, nm),
               class = "kits_error_spec")
    }
    x[[nm]] <- conv
  }
  rownames(x) <- NULL
  x
}

# ---- 檢查 --------------------------------------------------------------------------------------------------------

# 物件合不合規格；不合時 kits_error_spec（$field 是哪一欄或哪一個欄位）。回傳 x
validate_study <- function(x) {
  fail <- \(field, ...) {
    e <- kits_condition(paste0("Not a valid kits study: ", ...), "kits_error_spec", "error")
    e$field <- field
    kits_stop(e)
  }
  need <- c("design", "settings", names(STUDY_TABLES), "info")
  miss <- setdiff(need, names(x))
  if (length(miss) > 0) fail(miss[1], "missing field(s) ", paste(miss, collapse = ", "), ".")
  d <- x$design
  if (!is.character(d$reference) || length(d$reference) != 1 || is.na(d$reference)) {
    fail("design", "`design$reference` must be one cohort name.")
  }
  if (!isTRUE(d$wave_unit %in% STUDY_WAVE_UNITS)) fail("design", "`design$wave_unit` must be one of months, years, waves.")
  tryCatch(merge_study_settings(study_default_settings(), x$settings), kits_error_input = \(e) {
    fail("settings", conditionMessage(e))
  })
  missing_settings <- setdiff(names(study_default_settings()), names(x$settings))
  if (length(missing_settings) > 0) fail("settings", "settings group(s) missing: ", paste(missing_settings, collapse = ", "), ".")
  for (nm in names(STUDY_TABLES)) {
    t <- x[[nm]]
    cols <- STUDY_TABLES[[nm]]
    if (!is.data.frame(t) || !identical(names(t), names(cols))) {
      fail(nm, sprintf("table `%s` must have the columns %s.", nm, paste(names(cols), collapse = ", ")))
    }
    types <- map_chr(t, typeof)
    if (!identical(unname(types), unname(cols))) {
      bad <- names(cols)[types != cols][1]
      fail(nm, sprintf("`%s$%s` must be %s.", nm, bad, cols[[bad]]))
    }
  }
  if (anyDuplicated(x$rounds$round)) fail("rounds", "round labels must be unique.")
  if (!all(x$rounds$status %in% STUDY_STATUS)) fail("rounds", "`rounds$status` must be ok or flagged.")
  if (anyDuplicated(x$bank[c("domain", "cohort", "item_id", "item_score")])) {
    fail("bank", "the bank has repeated steps (same domain, cohort, item_id and item_score).")
  }
  if (anyNA(x$bank[c("domain", "cohort", "item_id", "item_score", "beta")])) {
    fail("bank", "the bank has NA in domain, cohort, item_id, item_score or beta.")
  }
  if (anyDuplicated(x$versions[c("domain", "cohort", "item_id", "data_cohort")])) {
    fail("versions", "one item has two current versions for the same data cohort.")
  }
  if (anyDuplicated(x$link_info$link)) fail("link_info", "link names must be unique.")
  if (!all(x$link_info$kind %in% c("internal", "anchors"))) fail("link_info", "`link_info$kind` must be internal or anchors.")
  orphan <- setdiff(union(x$link_points$link, x$link_from$link), x$link_info$link)
  if (length(orphan) > 0) fail("link_info", "link(s) without a row in link_info: ", paste(orphan, collapse = ", "), ".")
  no_points <- setdiff(x$link_info$link, x$link_points$link)
  if (length(no_points) > 0) fail("link_points", "link(s) without points: ", paste(no_points, collapse = ", "), ".")
  if (anyDuplicated(x$link_from[c("domain", "cohort", "link")])) fail("link_from", "a scale is listed twice for one link.")
  if (!all(x$log$id %in% STUDY_LOG_IDS)) {
    fail("log", "unknown log id(s): ", paste(setdiff(x$log$id, STUDY_LOG_IDS), collapse = ", "), ".")
  }
  known <- x$rounds$round
  for (nm in c("bank", "waves", "wave_summary", "pass_steps", "log", "sources", "link_info", "link_from")) {
    r <- setdiff(stats::na.omit(x[[nm]]$round), known)
    if (length(r) > 0) fail(nm, sprintf("`%s` refers to round(s) not in `rounds`: %s.", nm, paste(r, collapse = ", ")))
  }
  if (!inherits(x$info, "kits_info")) fail("info", "`info` must be a kits_info.")
  x
}

# ---- 名字與摘要 --------------------------------------------------------------------------------------------------

# 量尺的顯示名稱（"lan M03"）；只用來顯示，程式用 domain、cohort 兩欄
study_scale_label <- function(domain, cohort) paste(domain, cohort)

# 題庫裡的量尺：domain、cohort、題數、步驟數、校準過的波次範圍
study_scales <- function(x) {
  b <- x$bank
  if (nrow(b) == 0) {
    return(data.frame(domain = character(), cohort = character(), items = integer(), steps = integer(),
                      wave_from = double(), wave_to = double(), stringsAsFactors = FALSE))
  }
  out <- b |>
    summarise(items = n_distinct(item_id), steps = n(), .by = c(domain, cohort)) |>
    as.data.frame()
  w <- x$waves
  rng <- if (nrow(w) > 0) summarise(w, wave_from = min(wave_m), wave_to = max(wave_m), .by = c(domain, cohort))
  out <- if (is.null(rng)) mutate(out, wave_from = NA_real_, wave_to = NA_real_) else left_join(out, rng, by = c("domain", "cohort"))
  out <- arrange(out, domain, cohort != x$design$reference, cohort)
  as.data.frame(out)
}

# 連結一覽：link、kind、從哪些量尺、到哪裡、點數、第幾輪做的
study_links <- function(x) {
  li <- x$link_info
  if (nrow(li) == 0) {
    return(data.frame(link = character(), kind = character(), from = character(), to = character(),
                      points = integer(), round = character(), stringsAsFactors = FALSE))
  }
  from <- map_chr(li$link, \(l) {
    f <- x$link_from[x$link_from$link == l, ]
    paste(study_scale_label(f$domain, f$cohort), collapse = ", ")
  })
  to <- ifelse(li$kind == "anchors", "D", study_scale_label(li$to_domain, li$to_cohort))
  points <- map_int(li$link, \(l) sum(x$link_points$link == l))
  data.frame(link = li$link, kind = li$kind, from = from, to = to, points = points, round = li$round,
             stringsAsFactors = FALSE)
}

# 和預設不同的設定（印出用）：c("drift$cut" = "2.5", ...)
study_changed_settings <- function(s) {
  d <- study_default_settings()
  out <- character()
  for (g in names(d)) for (k in names(d[[g]])) {
    if (!identical(s[[g]][[k]], d[[g]][[k]])) out[paste0(g, "$", k)] <- format(s[[g]][[k]])
  }
  out
}

#' @export
print.kits <- function(x, ...) {
  r <- x$rounds
  cat(sprintf("<kits study> reference cohort %s; waves in %s\n", x$design$reference, x$design$wave_unit))
  cat(sprintf("rounds: %s\n", if (nrow(r) == 0) "none yet" else
    paste0(r$round, ifelse(r$status == "flagged", " (flagged)", ""), collapse = ", ")))
  sc <- study_scales(x)
  if (nrow(sc) > 0) {
    cat("scales in the bank:\n")
    show <- data.frame(scale = study_scale_label(sc$domain, sc$cohort), items = sc$items, steps = sc$steps,
                       waves = ifelse(is.na(sc$wave_from), "",
                                      paste(format(sc$wave_from), "-", format(sc$wave_to))))
    print(show, row.names = FALSE, right = FALSE)
  }
  ln <- study_links(x)
  if (nrow(ln) > 0) {
    cat("links:\n")
    print(ln[c("link", "from", "to", "points")], row.names = FALSE, right = FALSE)
  }
  ch <- study_changed_settings(x$settings)
  if (length(ch) > 0) cat("settings changed from the defaults:", paste0(names(ch), " = ", ch, collapse = "; "), "\n")
  invisible(x)
}

#' @rdname kits
#' @param object A study from [kits()].
#' @export
summary.kits <- function(object, ...) {
  no_extra_args(..., fun = "summary")
  structure(list(design = object$design, rounds = object$rounds, scales = study_scales(object),
                 links = study_links(object), settings = object$settings,
                 changed = study_changed_settings(object$settings),
                 log = as.data.frame(count(object$log, round, id, name = "n"))),
            class = "summary.kits")
}

#' @export
print.summary.kits <- function(x, ...) {
  cat(sprintf("<kits study summary> reference cohort %s; waves in %s; %d round(s)\n", x$design$reference,
              x$design$wave_unit, nrow(x$rounds)))
  if (nrow(x$scales) > 0) {
    cat("\nscales\n")
    print(x$scales, row.names = FALSE)
  }
  if (nrow(x$links) > 0) {
    cat("\nlinks\n")
    print(x$links, row.names = FALSE)
  }
  if (nrow(x$log) > 0) {
    cat("\nlog (rows per round and id)\n")
    print(x$log, row.names = FALSE)
  }
  if (length(x$changed) > 0) cat("\nsettings changed from the defaults:", paste0(names(x$changed), " = ", x$changed, collapse = "; "), "\n")
  invisible(x)
}

# ---- update：一次做一件事 ----------------------------------------------------------------------------------------

#' Grow a study: a round of data, the links, the pass steps or the settings
#'
#' Each call does one thing and returns a new study; the old one does not change.
#'
#' * `data`: one round of responses in long format (`visit_id`, `domain`, `cohort`, `wave_m`,
#'   `item_id`, `score`, ...). The first round of a scale calibrates freely; later rounds keep the
#'   bank fixed, add new steps, and give drifting items a new version. If any scale stops, the round
#'   adds nothing and the error (class `kits_error_round`) holds `$stopped` and `$log`. Options in
#'   `...`: `label` (the round name, default `R<n>`), `bank` (a data.frame of `domain`, `cohort`,
#'   `bank_cohort` to choose the bank of a scale), `exclude` (a data.frame of `domain`, `cohort` to
#'   leave out), `details` (`TRUE` to get the calibration of each scale, see below).
#'
#'   With `details = TRUE` the new study carries `attr(, "details")`, a list: `scales`, one element
#'   per scale (domain and bank cohort, named `"domain cohort"`) with `item` (the [kits_item()] of
#'   this round), `drift` (the [kits_drift()]; NULL when the scale had no bank or drift could not be
#'   judged), `X` (the response matrix that was calibrated, with current item versions),
#'   `flag_fixed` and `scores` (the [kits_subj()] scores of `X` with `item`, the ones the wave
#'   summary used; NULL when they could not be computed); and `plan` (the banks the round used). The tables of the study are the same with
#'   or without it. It is meant for showing the round (for example its plots) and can be large:
#'   take it, then drop it (`attr(st, "details") <- NULL`) before saving. The next `update()` drops
#'   it too. If the round stops, the error holds the details of the scales that did not stop in
#'   `$details`, plus the `drift` of a scale that stopped because no item could be fixed (its
#'   `item`, `X` and `scores` are NULL).
#' * `anchors`: an anchor table (`item_id`, `tau`, one key, e.g.
#'   `gsed_anchors[gsed_anchors$key == "gsed2406", ]`) to make the internal links and the link to D,
#'   or `FALSE` for the internal links only. Links already made are kept (frozen). Option in `...`:
#'   `link`, the names of the links to make (e.g. `"lan M36"`, an internal link named by its scale, or
#'   `"D"`); by default every link still to make. [kits_linking()] on the study gives the links as
#'   `kits_link` objects.
#' * `steps`: the pass steps of items: a data.frame with `item_id` and `step`, or whole numbers
#'   named by item, e.g. `c(lanc02 = 2)`. A score of at least `step` passes; items not listed keep
#'   their step (1 by default), and `step = 1` sets an item back. Give the original item id; a new
#'   version's id (e.g. `bodyaf15_r2`) counts as its original item, and every version uses the
#'   setting. Each step must be a whole number >= 1 that every scale and version of the item has in
#'   the bank (else an error of class `kits_error_items`, with `$items`); items not in the bank are
#'   kept with a warning (class `kits_warning_data`). Pass steps change only the item table
#'   (`as.data.frame(x, what = "items")`), not the calibration, links or scores. The change is
#'   logged (id `"pass_step"`) in the last round.
#' * `settings`: changes to the settings (see [kits()]).
#'
#' @param object A study from [kits()].
#' @param data,anchors,steps,settings Give exactly one.
#' @param ... Options of `data` and `anchors` (see above).
#' @return The new study. Giving none or more than one of `data`, `anchors`, `steps`, `settings`
#'   is an error of class `kits_error_update`, with `$given`.
#' @seealso [predict.kits()] for the person scores; `as.data.frame(x, what = )` ([kits()]) for the
#'   item table, the raw-score table, the vertical summary and the plan.
#' @examples
#' d <- as.data.frame(kitm03$responses)
#' d1 <- d[d$domain == "lan" & d$wave_m %in% c(3, 6, 12), ]
#' d2 <- d[d$domain == "lan" & d$wave_m %in% c(18, 24), ]
#'
#' # A round of data
#' st <- update(kits(), data = d1, label = "R1")
#'
#' # Pass steps: a score of at least 2 passes lanc02
#' st <- update(st, steps = c(lanc02 = 2))
#' st$pass_steps
#'
#' # The next round: the bank of R1 stays fixed
#' st <- update(st, data = d2, label = "R2")
#' head(as.data.frame(st, what = "items", newdata = d2))
#' @export
update.kits <- function(object, data = NULL, anchors = NULL, steps = NULL, settings = NULL, ...) {
  given <- c(data = !is.null(data), anchors = !is.null(anchors), steps = !is.null(steps), settings = !is.null(settings))
  if (sum(given) != 1) {
    e <- kits_condition(paste0(
      if (sum(given) == 0) "Give one of `data`, `anchors`, `steps` or `settings`. " else
        sprintf("Give only one of `data`, `anchors`, `steps`, `settings` per update(); you gave %s. ",
                paste0("`", names(given)[given], "`", collapse = " and ")),
      "Do them in two update() calls, e.g. x |> update(settings = ...) |> update(data = d)."),
      "kits_error_update", "error")
    e$given <- names(given)[given]
    kits_stop(e)
  }
  validate_study(object)
  # 上一次 update(data = , details = TRUE) 的結果只屬於那一次：新的研究不帶
  attr(object, "details") <- NULL
  what <- names(given)[given]
  out <- switch(what,
    settings = {
      no_extra_args(..., fun = "update")
      study_set_settings(object, settings)
    },
    data = study_round(object, data, ...),
    anchors = study_link(object, anchors, ...),
    steps = study_steps(object, steps, ...)
  )
  # 每張表照規格的欄位和型別（新加的列可能少了可省略的欄，或型別跑掉）
  for (nm in names(STUDY_TABLES)) out[[nm]] <- study_table(out[[nm]], nm)
  validate_study(out)
}

# 改設定：之後的輪次和連結照新的設定；已凍結的連結不動。紀錄寫在最近一輪（還沒有輪次時不記）
study_set_settings <- function(x, settings) {
  x$settings <- merge_study_settings(x$settings, settings)
  x
}

# 一輪：study_round()（study_round.R）；連結：study_link_impl()（study_link.R）；通過步：study_steps()（study_query.R）
study_link <- function(x, anchors, ...) study_link_impl(x, anchors, ...)

# ---- 取表 --------------------------------------------------------------------------------------------------------

#' @rdname kits
#' @param x A study from [kits()].
#' @param row.names,optional Not used.
#' @param what The table: `"bank"` (default), any table of the study (`"rounds"`, `"versions"`,
#'   `"link_info"`, `"pass_steps"`, `"log"`, ...), `"scales"` (one row per scale), `"links"` (one
#'   row per link), or a query:
#'   * `"plan"`: which bank each data scale and wave of `newdata` uses (`domain`, `cohort`,
#'     `wave_m`, `bank_cohort`, `rule_cohort`, `borrowed`, `manual`, `detail`). Before a round it
#'     shows what `update(x, data = newdata)` will do; with the data of an earlier round, the banks
#'     that round used. Without `newdata`: the plan each round used, rebuilt from the stored
#'     tables (one row per scale and wave the round calibrated, with a `round` column; scales that
#'     stopped with an error are not in it).
#'   * `"items"`: the item table, one row per item of each scale: `domain`, `cohort` (of the
#'     bank), `item_id`, `step` (the pass step, from `pass_steps`), the threshold of that step on
#'     the scale of the bank (`threshold`), of the reference cohort (`threshold_ref`) and on D
#'     (`threshold_d`; `NA` where no link reaches), and `age50`, the age at which half the children
#'     of `newdata` pass (months only). Without `newdata`: every item of the bank, no ages; with
#'     it: the items that score `newdata`.
#'   * `"raw_table"`: for each scale and wave of `newdata`, every raw score of the standard form
#'     with `theta`, `se` (bank scale), `theta_ref`, `se_ref` (reference cohort), `score`,
#'     `score_se`, `se_link`, `se_total` (D) and the counts `n`, `pct`, `cum_pct`, `wave_n`,
#'     `form_pct`. Needs `newdata`.
#'   * `"vertical"`: the medians, P25 and P75 of each cohort and wave by domain, in three stages
#'     (`stage`: `"none"`, each cohort on its own scale; `"internal"`, on the reference cohort's
#'     scale; `"external"`, on D). The points of `newdata` have `source = "this"` (`round` is the
#'     round whose data `newdata` is, else `NA`); the points kept by earlier rounds
#'     (`wave_summary`) have `source = "earlier"`. A stage some scale cannot reach has no rows.
#'     Without `newdata`, every point comes from `wave_summary`.
#' @param newdata Responses in long format, as in `update(x, data = )`, for the queries `"plan"`,
#'   `"items"`, `"raw_table"` and `"vertical"`. They are scored again from the bank (see
#'   [predict.kits()]); the study does not keep scores.
#' @param bank Optional manual choice of banks for `newdata`, as in `update(x, data = , bank = )`.
#' @param ... Not used.
#' @export
as.data.frame.kits <- function(x, row.names = NULL, optional = FALSE, what = "bank", newdata = NULL, bank = NULL,
                               ...) {
  no_extra_args(..., fun = "as.data.frame")
  queries <- c("plan", "items", "raw_table", "vertical")
  tables <- c(names(STUDY_TABLES), "scales", "links", queries)
  abort_if(!is.character(what) || length(what) != 1 || !what %in% tables,
           "`what` must be one of: ", paste(tables, collapse = ", "), ".")
  abort_if(!what %in% queries && (!is.null(newdata) || !is.null(bank)),
           "`newdata` and `bank` are for what = ", paste0("\"", queries, "\"", collapse = ", "), " only.")
  abort_if(what == "raw_table" && is.null(newdata),
           sprintf("what = \"%s\" needs the responses: as.data.frame(x, what = \"%s\", newdata = d).", what, what))
  if (what %in% queries) validate_study(x)
  switch(what,
    scales = study_scales(x),
    links = study_links(x),
    plan = study_query_plan_table(x, newdata, bank),
    items = study_query_items(x, newdata, bank),
    raw_table = study_query_raw(x, newdata, bank),
    vertical = study_query_vertical(x, newdata, bank),
    x[[what]]
  )
}
