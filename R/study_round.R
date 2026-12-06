# 容器的一輪：update(x, data = )。從 kitsUI 的 pipeline_round.R、pipeline_bank.R、pipeline_categories.R 搬過來，
# 數字要和 kitsUI 完全相同。每個量尺（領域 × 題庫的世代）：
#   沒有題庫 -> 自由校準；有題庫 -> 改成目前的版本、新分數步的上限、偏移把關、新版本、固定校準
# 舊的 beta 永遠不動；新的步驟才加進題庫。有量尺停下來時整輪不算（kits_error_round），物件不變。
# 紀錄只寫固定代碼（id）和英文說明；畫面的文字由 kitsUI 依 id 翻譯。

# ---- 這一輪 ------------------------------------------------------------------------------------------------------

# data：長格式（visit_id、domain、cohort、wave_m、item_id、item_score；可有 subj_id、age_m、sex）
# label：這一輪的名稱（英文字母和數字；預設 "R" 加第幾輪）
# bank：NULL（照規則）或 data.frame(domain, cohort, bank_cohort)：這個資料量尺所有波次改用哪個世代的題庫
# exclude：NULL 或 data.frame(domain, cohort)：這一輪不做的資料量尺（作答拿掉，題庫、版本、連結都不動）
# source：記在 sources 的名字（預設 "data"）；md5 是資料本身的指紋
# details：TRUE 時，回傳的研究帶 attr(, "details")：這一輪每個量尺的校準結果（study_round_details()）。
#   有量尺停下來時，錯誤條件的 $details 是沒停的量尺的結果。研究的表不受影響
study_round <- function(x, data, label = NULL, bank = NULL, exclude = NULL, source = "data", details = FALSE) {
  abort_if(!is.logical(details) || length(details) != 1 || is.na(details), "`details` must be TRUE or FALSE.")
  data <- study_check_data(data)
  label <- study_round_label(x, label)
  all_data <- data
  ex <- study_exclude(x, data, exclude, label)
  data <- ex$data
  plan <- study_plan(x, data, bank)
  persons <- study_persons(data)
  keys <- unique(plan[c("domain", "bank_cohort")])
  # 進度：options(kits.progress = function(i, n, scale)) 時，每個量尺開始前呼叫（例如 Shiny 的進度條）
  progress <- getOption("kits.progress")
  res <- map(seq_len(nrow(keys)), \(i) {
    if (is.function(progress)) progress(i, nrow(keys), paste(keys$domain[i], keys$bank_cohort[i]))
    part <- plan[plan$domain == keys$domain[i] & plan$bank_cohort == keys$bank_cohort[i], ]
    rows <- semi_rows(data, part)
    study_scale_try(x, rows, part, label, persons)
  })
  log <- bind_rows(ex$log, list_rbind(map(res, "log")))
  stopped <- map_lgl(res, "stopped")
  if (any(stopped)) {
    e <- kits_condition(paste0(
      "This round stopped at ", paste(study_scale_label(keys$domain[stopped], keys$bank_cohort[stopped]), collapse = ", "),
      "; nothing was added. See `$log` of this error (ids \"stop\" and \"error\"). Leave those scales out with ",
      "`exclude =`, or fix the data, and run the round again."), "kits_error_round", "error")
    e$stopped <- data.frame(domain = keys$domain[stopped], cohort = keys$bank_cohort[stopped])
    e$log <- log
    if (details) {
      # 沒停下來的量尺；停下來但判斷過偏移的量尺只帶 drift（item、X、scores 是 NULL）
      keep <- !stopped | !map_lgl(res, \(r) is.null(r$drift))
      e$details <- study_round_details(res[keep], keys[keep, , drop = FALSE], plan)
    }
    kits_stop(e)
  }
  ok <- res
  x$versions <- bind_rows(x$versions, list_rbind(map(ok, "versions"))) |>
    slice_tail_by(c("domain", "cohort", "item_id", "data_cohort")) |>
    as.data.frame()
  x$bank <- as.data.frame(bind_rows(x$bank, list_rbind(map(ok, "added"))))
  waves <- list_rbind(map(ok, "waves"))
  if (NROW(waves) > 0) {
    waves <- anti_join(waves, x$waves, by = c("domain", "cohort", "wave_m"))
    x$waves <- as.data.frame(bind_rows(x$waves, waves))
  }
  md5 <- hash_of(as.data.frame(all_data))
  # predict(x, data) 會再算一次同一份資料的 md5（study_data_round()）：同樣的鑰匙先放進快取
  study_cached("md5", study_key(all_data), \() md5)
  x$sources <- rbind(x$sources, data.frame(round = label, file = source, md5 = md5))
  flagged <- any(log$id == "flag")
  x$rounds <- rbind(x$rounds, data.frame(round = label, created = format(Sys.time(), "%Y-%m-%d"),
                                         status = if (flagged) "flagged" else "ok",
                                         kits = as.character(utils::packageVersion("kits"))))
  x$log <- as.data.frame(bind_rows(x$log, log))
  # 新的參照世代量尺：已凍結的外部連結延伸過去（同一條線，不重估）。連結的部分見 study_link.R
  extend <- get0("study_extend_d", envir = topenv(environment(study_round)), mode = "function")
  if (!is.null(extend)) x <- extend(x, label)
  x <- study_tables_typed(x)
  # 波次摘要最後才算：分數用加完這一輪的題庫（和 predict() 相同的參數，見 study_wave_summary()）
  own <- map(seq_along(ok), \(i) study_wave_scores(x, ok[[i]]$X, ok[[i]]$item, persons, keys$domain[i], keys$bank_cohort[i],
                                                   by_item = details))
  summary <- list_rbind(map(seq_along(ok), \(i) study_wave_summary(own[[i]], keys$bank_cohort[i], keys$domain[i], label)))
  x$wave_summary <- study_table(as.data.frame(bind_rows(x$wave_summary, summary)), "wave_summary")
  if (details) {
    for (i in seq_along(ok)) ok[[i]]$scores <- own[[i]]
    attr(x, "details") <- study_round_details(ok, keys, plan)
  }
  x
}

# 這一輪每個量尺的校準結果（update(x, data = , details = TRUE)）。研究本身不留：給畫面用（kitsUI 的圖），
# 存檔前拿掉（attr(x, "details") <- NULL）。一個量尺（題庫的領域 × 世代）一個元素，名字是 "domain cohort"：
#   item：這一輪的 kits_item（固定校準，或沒有題庫時的自由校準）；drift：kits_drift（沒有題庫或不能判斷時 NULL）；
#   X：校準用的作答矩陣（題號是目前的版本，分數類別已處理）；flag_fixed：「可固定的題少於幾題」算 flag（沒有題庫時 NA）；
#   scores：波次摘要用的分數（kits_subj(X, item, persons = )，見 study_wave_scores()；算不出來或這一輪停下來時 NULL）。
#   和自己再算一次 kits_subj(X, item, persons = ) 相同（波次摘要也用它；theta 和不用 details 時相同）
# 再加 plan：這一輪的題庫計畫（as.data.frame(x, what = "plan", newdata = data) 的列）
study_round_details <- function(res, keys, plan) {
  scales <- map(res, \(r) list(item = r$item, drift = r$drift, X = r$X,
                               flag_fixed = if (is.null(r$flag_fixed)) NA_real_ else r$flag_fixed,
                               scores = r$scores))
  names(scales) <- study_scale_label(keys$domain, keys$bank_cohort)
  list(scales = scales, plan = plan)
}

# 同一題、同一個資料世代有新版本時，只留最新的一列（dplyr::slice_tail(n = 1, by = ) 的寫法）
slice_tail_by <- function(d, by) {
  if (nrow(d) == 0) {
    return(d)
  }
  key <- do.call(paste, c(unname(as.list(d[by])), sep = "\r"))
  d[!duplicated(key, fromLast = TRUE), , drop = FALSE]
}

# 每張表照規格的型別（bind_rows() 疊空表時型別可能跑掉）
study_tables_typed <- function(x) {
  for (nm in names(STUDY_TABLES)) x[[nm]] <- study_table(x[[nm]], nm)
  x
}

# 資料：study 需要的欄（作答本身由 kits_resp() 檢查）
study_check_data <- function(data) {
  abort_if(!is.data.frame(data), "`data` must be a long data.frame: visit_id, domain, cohort, wave_m, item_id, item_score.")
  miss <- setdiff(c("visit_id", "domain", "cohort", "wave_m", "item_id", "item_score"), names(data))
  abort_if(length(miss) > 0, "`data` lacks column(s): ", paste(miss, collapse = ", "), ".", class = "kits_error_data")
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  for (nm in c("visit_id", "domain", "cohort", "item_id")) data[[nm]] <- as.character(data[[nm]])
  blank <- \(v) anyNA(v) || any(!nzchar(trimws(v)))
  abort_if(blank(data$domain) || blank(data$cohort), "`data$domain` or `data$cohort` has blanks; every row needs both.",
           class = "kits_error_data")
  abort_if(!is.numeric(data$wave_m) || anyNA(data$wave_m), "`data$wave_m` must be numbers without NA.",
           class = "kits_error_data")
  data
}

study_round_label <- function(x, label) {
  rounds <- x$rounds$round
  if (is.null(label)) {
    n <- length(rounds) + 1
    while (paste0("R", n) %in% rounds) n <- n + 1
    return(paste0("R", n))
  }
  abort_if(!is.character(label) || length(label) != 1 || !grepl("^[A-Za-z0-9]+$", label),
           "`label` must be letters and digits only, e.g. \"R2\".")
  abort_if(label %in% rounds, sprintf("Round \"%s\" is already in this study; give another `label`.", label))
  label
}

# 每個列次的資訊（給 kits_subj(persons = )）
study_persons <- function(data) {
  cols <- intersect(c("visit_id", "subj_id", "wave_m", "age_m", "sex", "cohort"), names(data))
  distinct(data[cols])
}

# 這一輪不做的資料量尺
study_exclude <- function(x, data, exclude, label) {
  if (is.null(exclude) || NROW(exclude) == 0) {
    return(list(data = data, log = NULL))
  }
  abort_if(!is.data.frame(exclude) || !all(c("domain", "cohort") %in% names(exclude)),
           "`exclude` must be a data.frame with domain and cohort, e.g. data.frame(domain = \"lan\", cohort = \"M36\").")
  exclude <- distinct(as.data.frame(exclude)[c("domain", "cohort")])
  have <- distinct(data[c("domain", "cohort")])
  extra <- anti_join(exclude, have, by = c("domain", "cohort"))
  abort_if(nrow(extra) > 0, "`exclude` names scale(s) not in this round's data: ",
           paste(study_scale_label(extra$domain, extra$cohort), collapse = ", "), ".")
  data <- anti_join(data, exclude, by = c("domain", "cohort"))
  abort_if(nrow(data) == 0, "Every scale of this round is in `exclude`; there is nothing to calibrate.")
  log <- study_log(label, exclude$domain, exclude$cohort, NA, "excluded",
                   "left out of this round: not calibrated; bank, versions and links unchanged")
  list(data = data, log = log)
}

# 紀錄的列
study_log <- function(round, domain, cohort, item_id, id, detail) {
  # 長度 0 的 item_id、id 或 detail（例如沒有併分數的題）就是沒有列
  if (length(item_id) == 0 || length(id) == 0 || length(detail) == 0) {
    return(study_table(NULL, "log"))
  }
  n <- max(length(domain), length(item_id), length(id), length(detail))
  data.frame(round = round, domain = rep_len(as.character(domain), n), cohort = rep_len(as.character(cohort), n),
             item_id = rep_len(as.character(item_id), n), id = rep_len(id, n), detail = rep_len(as.character(detail), n))
}

# plan 的列對到的作答（資料的世代 × 波次）
semi_rows <- function(data, part) {
  keys <- data.frame(domain = part$domain, cohort = part$cohort, wave_m = part$wave_m)
  semi_join_keys(data, keys)
}

semi_join_keys <- function(d, keys) {
  k1 <- do.call(paste, c(unname(as.list(d[names(keys)])), sep = "\r"))
  k2 <- do.call(paste, c(unname(as.list(keys)), sep = "\r"))
  d[k1 %in% k2, , drop = FALSE]
}

# ---- 用哪一個題庫 ------------------------------------------------------------------------------------------------

# 這一輪每個資料量尺的每個波次，用哪一個世代的題庫（同領域）。規則（kitsUI pipeline_bank.R）：
# 1 自己的題庫是空的：自由校準；2 自己的題庫涵蓋這個波次，或不知道它校準過哪些波次：用自己的；
# 3 否則（只在波次單位是月、settings$bank$borrow 時）同領域另一個世代的題庫涵蓋這個波次、而且有到參照世代的
#   內部連結（參照世代自己的不用）：借它的；好幾個時先選參照世代，再依名稱；4 都不行：用自己的。
# 回傳 data.frame：domain、cohort（資料的世代）、wave_m、bank_cohort、rule_cohort、borrowed、manual、detail
study_plan <- function(x, data, bank = NULL) {
  pieces <- distinct(data[c("domain", "cohort", "wave_m")])
  ref <- x$design$reference
  pieces <- pieces[order(pieces$domain, pieces$cohort != ref, pieces$cohort, pieces$wave_m), , drop = FALSE]
  rows <- map(seq_len(nrow(pieces)), \(i) study_plan_wave(x, pieces$domain[i], pieces$cohort[i], pieces$wave_m[i]))
  plan <- do.call(rbind, rows)
  rownames(plan) <- NULL
  study_apply_choice(x, plan, bank)
}

study_plan_wave <- function(x, domain, cohort, wave) {
  out <- \(to = cohort, detail = NA_character_) {
    data.frame(domain = domain, cohort = cohort, wave_m = wave, bank_cohort = to, rule_cohort = to,
               borrowed = to != cohort, manual = FALSE, detail = detail)
  }
  b <- x$bank
  if (!any(b$domain == domain & b$cohort == cohort)) return(out())
  own <- study_covers(x, domain, cohort, wave)
  if (is.na(own) || own) return(out())
  if (x$design$wave_unit != "months" || !isTRUE(x$settings$bank$borrow)) return(out())
  same <- sort(unique(b$cohort[b$domain == domain]))
  covering <- same[same != cohort & map_lgl(same, \(o) isTRUE(study_covers(x, domain, o, wave)))]
  hit <- intersect(study_bank_candidates(x, domain, cohort), covering)
  if (length(hit) == 0) return(out())
  to <- hit[1]
  out(to, sprintf("%s %s months on %s bank (it covers %s months); rule default", cohort, format(wave),
                  study_scale_label(domain, to), study_wave_range(x, domain, to)))
}

# 可以借的題庫：同領域、別的世代、題庫不是空的、有到參照世代的內部連結（參照世代自己的不用）。參照世代排第一
study_bank_candidates <- function(x, domain, cohort) {
  ref <- x$design$reference
  banks <- sort(unique(x$bank$cohort[x$bank$domain == domain]))
  banks <- banks[banks != cohort]
  li <- x$link_info[x$link_info$kind == "internal" & x$link_info$to_domain == domain & x$link_info$to_cohort == ref, ]
  linked_from <- x$link_from[x$link_from$link %in% li$link & x$link_from$domain == domain, ]
  banks <- banks[banks == ref | banks %in% linked_from$cohort]
  c(intersect(ref, banks), setdiff(banks, ref))
}

# 題庫有沒有涵蓋這個波次（校準過的波次最小到最大之間）；不知道時 NA
study_covers <- function(x, domain, cohort, wave) {
  w <- x$waves$wave_m[x$waves$domain == domain & x$waves$cohort == cohort]
  if (length(w) == 0 || anyNA(w)) return(NA)
  wave >= min(w) && wave <= max(w)
}

study_wave_range <- function(x, domain, cohort) {
  w <- x$waves$wave_m[x$waves$domain == domain & x$waves$cohort == cohort]
  if (length(w) == 0 || anyNA(w)) return("unknown")
  paste(unique(format(range(w), trim = TRUE)), collapse = "-")
}

# 手動選的題庫：只能選自己的，或可以借的題庫；和規則不同時記下來
study_apply_choice <- function(x, plan, bank) {
  if (is.null(bank) || NROW(bank) == 0) {
    return(plan)
  }
  abort_if(!is.data.frame(bank) || !all(c("domain", "cohort", "bank_cohort") %in% names(bank)),
           "`bank` must be a data.frame with domain, cohort and bank_cohort.")
  bank <- as.data.frame(bank)
  for (i in seq_len(nrow(bank))) {
    d <- bank$domain[i]
    co <- bank$cohort[i]
    to <- bank$bank_cohort[i]
    if (is.na(to) || !nzchar(to)) next
    at <- which(plan$domain == d & plan$cohort == co)
    abort_if(length(at) == 0, sprintf("`bank` names %s, which is not in this round's data.", study_scale_label(d, co)))
    ok <- c(co, study_bank_candidates(x, d, co))
    abort_if(!to %in% ok, sprintf("%s cannot use the %s bank; it can use: %s.", study_scale_label(d, co),
                                  study_scale_label(d, to), paste(study_scale_label(d, ok), collapse = ", ")))
    j <- at[plan$rule_cohort[at] != to]
    plan$bank_cohort[j] <- to
    plan$borrowed[j] <- to != co
    plan$manual[j] <- TRUE
    plan$detail[j] <- sprintf("%s %s %s on %s bank; manual choice (rule: %s)", co, format(plan$wave_m[j]),
                              x$design$wave_unit, study_scale_label(d, to), study_scale_label(d, plan$rule_cohort[j]))
  }
  plan
}

# ---- 一個量尺 ----------------------------------------------------------------------------------------------------

# kits 的錯誤只停這個量尺（整輪最後不算）；part 是 plan 裡校準到這個量尺的列
study_scale_try <- function(x, rows, part, label, persons) {
  domain <- part$domain[1]
  cohort <- part$bank_cohort[1]
  noted <- part[!is.na(part$detail), ]
  borrow <- study_log(label, domain, cohort, NA, ifelse(noted$borrowed, "borrowed_bank", "bank_choice"), noted$detail)
  out <- tryCatch({
    rows <- study_current_ids(x, rows, domain, cohort)
    X <- study_matrix(rows, length(unique(part$cohort)) > 1)
    row_cohorts <- rows$cohort[match(rownames(X), rows$visit_id)]
    borrowed <- unique(part$cohort[part$borrowed])
    study_scale(x, X, domain, cohort, label, row_cohorts, borrowed)
  }, error = \(e) {
    list(stopped = TRUE, log = study_log(label, domain, cohort, NA, "error",
                                         paste0("kits error, scale stopped: ", conditionMessage(e))))
  })
  out$log <- bind_rows(borrow, out$log)
  if (!out$stopped) {
    out$waves <- data.frame(domain = domain, cohort = cohort, wave_m = sort(unique(part$wave_m)), round = label)
  }
  out
}

# 題號改成目前的版本：只用同一個資料世代的版本
study_current_ids <- function(x, rows, domain, cohort) {
  v <- x$versions[x$versions$domain == domain & x$versions$cohort == cohort, c("data_cohort", "item_id", "current_id")]
  if (nrow(v) == 0) {
    return(rows)
  }
  at <- match(paste(rows$cohort, rows$item_id, sep = "\r"), paste(v$data_cohort, v$item_id, sep = "\r"))
  rows$item_id <- ifelse(is.na(at), rows$item_id, v$current_id[at])
  rows
}

# 一個量尺的作答矩陣（列名 visit_id）；兩個資料世代放在一起時 visit_id 不能重複
study_matrix <- function(rows, two_cohorts) {
  if (two_cohorts) {
    ids <- distinct(rows[c("visit_id", "cohort")])
    dup <- ids$visit_id[duplicated(ids$visit_id)]
    abort_if(length(dup) > 0, "Two cohorts share a visit_id (e.g. ", dup[1], "); they cannot go into one response ",
             "matrix. Make visit_id unique, e.g. prefix the cohort.", class = "kits_error_data")
  }
  # kits_resp() 的表和檢查（resp_table_long()、add_resp_persons()、resp_long()），不算它的診斷和指紋：
  # 這裡只要矩陣，診斷和指紋（md5）佔了 kits_resp() 大部分的時間
  out <- resp_table_long(rows)
  resp <- add_resp_persons(out$table, out$items, NULL, out$domain)
  resp_long(resp, gaps = FALSE)
  X <- as.matrix(as.data.frame(resp)[attr(resp, "items")])
  rownames(X) <- resp$visit_id
  X
}

# 一個量尺的一輪（X 的題號已經是目前的版本）
study_scale <- function(x, X, domain, cohort, label, row_cohorts, borrowed) {
  scale <- study_scale_label(domain, cohort)
  lg <- \(item_id, id, detail) study_log(label, domain, cohort, item_id, id, detail)
  bank <- x$bank[x$bank$domain == domain & x$bank$cohort == cohort, ]
  if (nrow(bank) == 0) {
    return(study_scale_free(X, scale, bank, lg))
  }
  s <- x$settings
  flag_fixed <- s$round$flag_fixed
  if (is.na(flag_fixed)) flag_fixed <- min(5, max(1, ceiling(ncol(X) / 2)))
  vers <- x$versions[x$versions$domain == domain & x$versions$cohort == cohort, ]
  cat <- study_cap_categories(X, bank, scale, cap = isTRUE(s$categories$cap))
  X <- cat$X
  log <- bind_rows(lg(cat$capped$item_id, "capped", cat$capped$detail), lg(cat$events$item_id, cat$events$id, cat$events$detail))

  ref <- structure(bank[c("item_id", "item_score", "beta")], scale = scale)
  dr <- study_drift_safe(X, ref, cat$kept, s$drift)
  X <- X[, !colnames(X) %in% dr$out, drop = FALSE]
  log <- bind_rows(log, lg(dr$events$item_id, dr$events$id, dr$events$detail))
  drift <- dr$drift
  moved <- drift$items$item_id[drift$items$drift %in% TRUE]
  judged <- sum(!is.na(drift$items$drift))
  n_fixed <- n_distinct(drift$fix$item_id)
  unjudged <- is.null(drift)
  if (unjudged) n_fixed <- length(unique(dr$kept))
  log <- bind_rows(log, lg(moved, rep("drift", length(moved)), study_drift_detail(drift, moved, s$drift$cut)))
  counts <- sprintf("%d drifting items (%d judged); %d items can be fixed", length(moved), judged, n_fixed)
  if (n_fixed < 1) {
    log <- bind_rows(log, lg(NA, "stop", paste0(counts, ": no item can be fixed")))
    # 偏移已經判斷完：停下來的原因就在偏移裡，所以帶著（details 給畫面看）
    return(list(stopped = TRUE, log = log, drift = drift))
  }
  many <- length(moved) > max(1, s$round$flag_share * judged)
  few <- n_fixed < flag_fixed
  if (many || few || unjudged) {
    why <- c(if (many) "too many drifting items", if (few) sprintf("fewer than %s items can be fixed", flag_fixed),
             if (unjudged) "drift could not be judged; bank items kept at the bank values")
    log <- bind_rows(log, lg(NA, "flag", paste0(counts, " (", paste(why, collapse = ", "), "); calibrated as usual")))
  }
  fit <- study_fit_fixed(X, scale, domain, cohort, label, drift, ref, moved, dr$kept, vers, row_cohorts)
  new_ids <- distinct(fit$versions[c("item_id", "current_id")])
  log <- bind_rows(log, lg(fit$events$item_id, fit$events$id, fit$events$detail),
                   lg(new_ids$item_id, rep("new_version", nrow(new_ids)), paste(fit$moved, "->", new_ids$current_id)))
  detail <- sprintf("fixed calibration: %d items fixed", n_fixed)
  if (length(borrowed) > 0) detail <- paste0(detail, " (", paste(borrowed, collapse = ", "), " data use another cohort's bank)")
  log <- bind_rows(log, lg(NA, "calibration_fixed", detail))
  out <- study_scale_done(fit$X, fit$item, bank, fit$versions, log, domain, cohort, label)
  out$drift <- drift
  out$flag_fixed <- flag_fixed
  out
}

# 偏移題的說明（英文；文字不承諾）：哪幾步被拿掉
study_drift_detail <- function(drift, ids, cut) {
  if (length(ids) == 0) {
    return(character())
  }
  pts <- as.data.frame(drift$points)
  map_chr(ids, \(id) {
    steps <- as.integer(pts$item_score[pts$item_id == id & pts$dropped %in% TRUE])
    sprintf("%s %s dropped: more than %s residual SD from the judging line",
            if (length(steps) > 1) "steps" else "step", paste(steps, collapse = ", "), cut)
  })
}

# 沒有題庫：自由校準。分數類別有問題的題這一輪不放進來；不到 2 題時停下來
study_scale_free <- function(X, scale, bank, lg) {
  probs <- study_matrix_problems(X)
  log <- lg(probs$item_id, rep("category_left_out", nrow(probs)), paste0(probs$detail, "; not in the bank, left out this round"))
  free <- study_item_free(X[, !colnames(X) %in% probs$item_id, drop = FALSE], scale)
  log <- bind_rows(log, lg(free$events$item_id, free$events$id, free$events$detail))
  if (is.null(free$item)) {
    log <- bind_rows(log, lg(NA, "stop", sprintf("only %d items left after leaving out score category problems; nothing to estimate",
                                                 ncol(free$X))))
    return(list(stopped = TRUE, log = log))
  }
  log <- bind_rows(log, lg(NA, "calibration_free", "free calibration"))
  d <- strsplit_scale(log)
  study_scale_done(free$X, free$item, bank, NULL, log, d$domain, d$cohort, d$round)
}

strsplit_scale <- function(log) list(domain = log$domain[1], cohort = log$cohort[1], round = log$round[1])

# 一個量尺完成：題庫只加新的步驟；kits 的估計診斷是 warn 的列記成 estimate_warning
study_scale_done <- function(X, item, bank, versions, log, domain, cohort, label) {
  d <- item$diagnostics
  if (!is.null(d)) {
    d <- d[d$status %in% "warn", ]
    if (nrow(d) > 0) {
      log <- bind_rows(log, study_log(label, domain, cohort, NA, "estimate_warning",
                                      paste0("kits estimation diagnostic: ", d$check, ": ", d$message,
                                             "; the values written to the bank may not be usable")))
    }
  }
  cf <- as.data.frame(stats::coef(item))
  added <- cf[!paste(cf$item_id, cf$item_score) %in% paste(bank$item_id, bank$item_score), ]
  # 沒有新步驟時是 0 列（domain、cohort 也要跟著是長度 0）
  n <- nrow(added)
  added <- data.frame(domain = rep(domain, n), cohort = rep(cohort, n), item_id = added$item_id,
                      item_score = as.integer(added$item_score), beta = added$beta, beta_se = added$beta_se,
                      round = rep(label, n))
  list(stopped = FALSE, X = X, item = item, added = added, versions = versions, log = log)
}

# ---- 分數類別 ----------------------------------------------------------------------------------------------------

# 一題的分數類別問題：只有一種分數、沒有 0 分、分數不連續。回傳 data.frame(item_id, problem, detail)
study_matrix_problems <- function(X) {
  rows <- map(colnames(X), \(it) {
    scores <- sort(unique(stats::na.omit(X[, it])))
    if (length(scores) == 0) return(NULL)
    p <- study_score_problem(scores)
    if (is.na(p$problem)) return(NULL)
    data.frame(item_id = it, problem = p$problem, detail = p$detail)
  })
  out <- do.call(rbind, compact(rows))
  if (is.null(out)) out <- data.frame(item_id = character(), problem = character(), detail = character())
  out
}

study_score_problem <- function(scores) {
  if (length(scores) == 1) {
    return(list(problem = "one score only", detail = sprintf("one score only: everyone has %s", scores)))
  }
  missing <- setdiff(seq(min(scores), max(scores)), scores)
  no_zero <- min(scores) > 0
  problem <- c(if (no_zero) "no 0 score", if (length(missing) > 0) "score gap")
  if (length(problem) == 0) {
    return(list(problem = NA_character_, detail = NA_character_))
  }
  what <- c(if (no_zero) "no score 0", if (length(missing) > 0) paste("score gap: no score", study_runs(missing)))
  list(problem = paste(problem, collapse = ", "),
       detail = paste0(paste(what, collapse = "; "), " (scores ", paste(scores, collapse = ", "), ")"))
}

# c(1, 2, 3, 5, 7, 8) -> "1-3, 5, 7-8"
study_runs <- function(x) {
  x <- sort(unique(x))
  start <- x[c(TRUE, diff(x) != 1)]
  end <- x[c(diff(x) != 1, TRUE)]
  ends <- ifelse(end == start, "", ifelse(end == start + 1, paste0(", ", end), paste0("-", end)))
  paste0(start, ends, collapse = ", ")
}

# 1 新分數步的上限（study_cap()）；2 併過以後還有分數類別問題的題：在題庫裡的不判斷偏移、固定在題庫的值、
# 不加新步驟；不在題庫的這一輪不放進來
study_cap_categories <- function(X, bank, scale, cap = TRUE) {
  first <- if (cap) study_cap(X, bank) else list(X = X, log = data.frame(item_id = character(), detail = character()))
  probs <- study_matrix_problems(first$X)
  in_bank <- probs$item_id %in% bank$item_id
  kept <- probs$item_id[in_bank]
  out <- probs$item_id[!in_bank]
  capped <- if (cap && length(kept) > 0) study_cap(X, bank, no_new = kept) else first
  events <- data.frame(
    item_id = probs$item_id,
    id = ifelse(in_bank, "category_kept", "category_left_out"),
    detail = paste0(probs$detail, ifelse(in_bank, "; not judged for drift, kept at the bank values",
                                         "; not in the bank, left out this round"))
  )
  list(X = capped$X[, !colnames(capped$X) %in% out, drop = FALSE], capped = capped$log, kept = kept, out = out,
       events = events)
}

# 新步驟的缺口：分數要從題庫最高步往上連續；超過連續最高分的併為那個分數。no_new 的題不加新步驟
study_cap <- function(X, bank, no_new = character()) {
  top <- tapply(bank$item_score, bank$item_id, max)
  items <- intersect(colnames(X), names(top))
  n <- k <- stats::setNames(integer(length(items)), items)
  for (it in items) {
    seen <- unique(stats::na.omit(X[, it]))
    k[it] <- top[[it]]
    grow <- !it %in% no_new
    while (grow && (k[it] + 1) %in% seen && k[it] %in% seen) k[it] <- k[it] + 1
    over <- which(X[, it] > k[it])
    n[it] <- length(over)
    X[over, it] <- k[it]
  }
  hit <- n > 0
  detail <- sprintf("%d visits above score %d, merged into %d", n[hit], k[hit], k[hit])
  stuck <- items[hit] %in% no_new
  detail <- paste0(detail, ifelse(stuck, " (score category problem, no new steps)", ""))
  list(X = X, log = data.frame(item_id = items[hit], detail = detail))
}

# ---- 估計：kits 說某些題估不出來時拿掉再估 -----------------------------------------------------------------------

# TODO（§9.4 第 2 點）：kits 的錯誤帶 $items 之後，改讀欄位，不再解析訊息
study_error_items <- function(e, ids) {
  msg <- conditionMessage(e)
  no_cml <- study_no_cml_items(e)
  if (length(no_cml) > 0) return(intersect(no_cml, ids))
  if (!grepl("no 0 score|missing|consecutive", msg)) return(character())
  esc <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", ids)
  after <- "($|[^A-Za-z0-9_.]|[.]($|[^A-Za-z0-9_]))"
  ids[map_lgl(esc, \(id) grepl(paste0("(^|[^A-Za-z0-9_.])", id, after), msg))]
}

study_no_cml_items <- function(e) {
  msg <- conditionMessage(e)
  if (!grepl("no finite CML estimate", msg, fixed = TRUE)) return(character())
  hits <- regmatches(msg, gregexpr("[^ ,:]+:[0-9]+ \\((reached|missed) by none\\)", msg))[[1]]
  unique(sub(":.*$", "", hits))
}

study_error_events <- function(e, bad, in_bank) {
  no_cml <- length(study_no_cml_items(e)) > 0
  why <- if (no_cml) "no finite CML estimate in this round's data (everyone with information passed, or everyone failed)" else
    paste0("kits reports a score category problem (kits message: ", conditionMessage(e), ")")
  kept_id <- if (no_cml) "no_cml_kept" else "category_kept"
  kept_how <- if (no_cml) "; no new version, kept at the bank values" else "; not judged for drift, kept at the bank values"
  data.frame(item_id = bad, id = ifelse(in_bank, kept_id, "category_left_out"),
             detail = paste0(why, ifelse(in_bank, kept_how, "; not in the bank, left out this round")))
}

no_events <- function() data.frame(item_id = character(), id = character(), detail = character())

study_item_free <- function(X, scale) {
  events <- no_events()
  repeat {
    if (ncol(X) < 2) return(list(item = NULL, X = X, events = events))
    item <- tryCatch(kits_item(X, scale = scale), error = \(e) e)
    if (!inherits(item, "error")) return(list(item = item, X = X, events = events))
    bad <- study_error_items(item, colnames(X))
    if (length(bad) == 0) stop(item)
    events <- rbind(events, study_error_events(item, bad, rep(FALSE, length(bad))))
    X <- X[, !colnames(X) %in% bad, drop = FALSE]
  }
}

# 偏移把關。kits 說新資料不能判斷偏移（能自由校準的題不到 2 題，或夠人數的步驟不到 3 個）時：題庫的題都固定在
# 題庫的值（drift 是 NULL）
study_drift_safe <- function(X, ref, kept, settings) {
  out <- character()
  events <- no_events()
  repeat {
    drift <- tryCatch(kits_drift(X[, !colnames(X) %in% c(kept, out), drop = FALSE], ref, cut = settings$cut,
                                 min_n = settings$min_n), error = \(e) e)
    if (!inherits(drift, "error")) {
      return(list(drift = drift, kept = kept, out = out, events = events))
    }
    why <- study_drift_unjudged(drift)
    if (!is.null(why)) {
      rest <- setdiff(intersect(colnames(X), ref$item_id), c(kept, out))
      events <- rbind(events, data.frame(item_id = rest, id = rep("drift_not_judged", length(rest)),
                                         detail = rep(paste0(why, ", so drift cannot be judged; kept at the bank values"),
                                                      length(rest))))
      return(list(drift = NULL, kept = c(kept, rest), out = out, events = events))
    }
    bad <- setdiff(study_error_items(drift, colnames(X)), c(kept, out))
    if (length(bad) == 0) stop(drift)
    in_bank <- bad %in% ref$item_id
    events <- rbind(events, study_error_events(drift, bad, in_bank))
    kept <- c(kept, bad[in_bank])
    out <- c(out, bad[!in_bank])
  }
}

study_drift_unjudged <- function(e) {
  msg <- conditionMessage(e)
  if (grepl("Fewer than 2 items of the new data have a 0 score", msg, fixed = TRUE)) {
    return("fewer than 2 items of this round can be calibrated freely")
  }
  hit <- regmatches(msg, regexec("^Only ([0-9]+) item step\\(s\\) have at least `min_n` = ([0-9]+)", msg))[[1]]
  if (length(hit) == 3) {
    return(sprintf("only %s item steps of this round have %s persons below and above (3 needed)", hit[2], hit[3]))
  }
  NULL
}

# 固定校準：偏移的題換成新版本（原來的題號 + "_r" + 這一輪；再偏移時也從原來的題號做）；kits 說新版本或題庫的題
# 估不出來時不換新版本、固定在題庫的值；不在題庫的題估不出來時這一輪不放進來
study_fit_fixed <- function(X, scale, domain, cohort, label, drift, ref, moved, kept, vers, row_cohorts) {
  events <- no_events()
  repeat {
    base <- coalesce(vers$item_id[match(moved, vers$current_id)], moved)
    new_id <- paste0(base, "_r", label)
    Xn <- X
    colnames(Xn)[match(moved, colnames(Xn))] <- new_id
    fix <- bind_rows(as.data.frame(drift$fix), as.data.frame(ref[ref$item_id %in% kept, ]))
    item <- tryCatch(kits_item(Xn, fixed_params = fix, scale = scale), error = \(e) e)
    if (!inherits(item, "error")) break
    bad <- study_error_items(item, colnames(Xn))
    back <- setdiff(c(moved[new_id %in% bad], intersect(bad, ref$item_id)), kept)
    gone <- setdiff(bad, c(new_id, ref$item_id))
    if (length(back) == 0 && length(gone) == 0) stop(item)
    events <- rbind(events, study_error_events(item, c(back, gone), rep(c(TRUE, FALSE), c(length(back), length(gone)))))
    kept <- c(kept, back)
    moved <- setdiff(moved, back)
    X <- X[, !colnames(X) %in% gone, drop = FALSE]
  }
  versions <- map(seq_along(moved), \(i) {
    co <- sort(unique(row_cohorts[!is.na(X[, moved[i]])]))
    data.frame(domain = rep(domain, length(co)), cohort = rep(cohort, length(co)), item_id = rep(base[i], length(co)),
               current_id = rep(new_id[i], length(co)), data_cohort = co)
  })
  versions <- if (length(moved) == 0) vers[0, ] else do.call(rbind, versions)
  list(X = Xn, item = item, versions = versions, moved = moved, kept = kept, events = events)
}

# ---- 波次摘要 ----------------------------------------------------------------------------------------------------

# 一個量尺的各資料世代、各波次的能力值摘要（校準的量尺上）；和 kitsUI 的 kitsui_wave_summary() 同一個算法：
# 拿掉 theta 不是有限值、沒有波次的列；P25、P75 是 quantile() 的預設（type 7）；age_med 是月齡的中位數。
# 算不出分數時沒有摘要（不影響這一輪）。
# x 是加完這一輪的研究。這個量尺的題目參數和題庫裡的（study_part_parms()，predict() 用的）是同一組數字時，
# 分數用 study_own_scores() 算：分數只由作答、每一步的參數和受試者決定（和參數的列的順序無關），所以 theta 相同、
# 摘要不變；而且這一輪的資料之後 predict() 的分數（同樣的作答、參數、受試者）直接從快取拿，不再算一次。
# 不是同一組時（例如有題沒進題庫）照舊用 item。算不出分數時 NULL。
# by_item = TRUE（details = TRUE）時一律用 item：這些分數交給呼叫的人（details 的 scores），要和他自己算的
# kits_subj(X, item, persons = ) 完全相同（快取的分數 theta 相同，但記的參數表列的順序和 item 不同）
study_wave_scores <- function(x, X, item, persons, domain, cohort, by_item = FALSE) {
  if (by_item) {
    return(tryCatch(kits_subj(X, item, persons = persons), error = \(e) NULL))
  }
  parms <- study_part_parms(x$bank, domain, cohort, X)
  tryCatch(if (study_same_parms(item, parms)) {
    study_own_scores(list(X = X, parms = parms), persons)
  } else {
    kits_subj(X, item, persons = persons)
  }, error = \(e) NULL)
}

# 波次摘要：own 是 study_wave_scores() 的分數（NULL 時沒有摘要）
study_wave_summary <- function(own, cohort, domain, label) {
  if (is.null(own)) {
    return(NULL)
  }
  d <- as.data.frame(own)
  if (!"wave_m" %in% names(d)) {
    return(NULL)
  }
  if (!"cohort" %in% names(d)) d$cohort <- cohort
  if (!"age_m" %in% names(d)) d$age_m <- NA_real_
  q <- \(v, p) stats::quantile(v, p, names = FALSE)
  d <- d[is.finite(d$theta) & !is.na(d$wave_m), ]
  d$cohort <- as.character(d$cohort)
  out <- d |>
    summarise(n = n(), p25 = q(theta, 0.25), p50 = stats::median(theta), p75 = q(theta, 0.75),
              age_med = stats::median(age_m, na.rm = TRUE), .by = c(cohort, wave_m)) |>
    arrange(cohort, wave_m) |>
    as.data.frame()
  data.frame(domain = domain, cohort = cohort, data_cohort = out$cohort, wave_m = out$wave_m, n = out$n,
             p25 = out$p25, p50 = out$p50, p75 = out$p75, age_med = out$age_med, round = label)
}

# 兩組題目參數的每一步（item_id、item_score、beta）是不是完全相同（不管列的順序）
study_same_parms <- function(a, b) {
  tidy <- \(p) {
    p <- param_frame(p)
    p <- p[order(p$item_id, p$item_score, method = "radix"), , drop = FALSE]
    rownames(p) <- NULL
    p
  }
  isTRUE(tryCatch(identical(tidy(a), tidy(b)), error = \(e) FALSE))
}
