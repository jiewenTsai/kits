# 容器（kits 1.0）第 3 階段：連結。update(x, anchors = ) 走 study_link_impl()。全部是內部函數。
# 從 kitsUI 的 pipeline_link.R 搬過來（kitsui_link_once()、kitsui_link_internal()、kitsui_link_D()、kitsui_bank_thr()、
# kitsui_links()、kitsui_link_rebuild()、kitsui_link_meta()、kitsui_items_total()、kitsui_link_D_extend()、
# kitsui_link_path()），數字和 kitsUI 完全相同（tests/testthat/test-study-link.R 直接比）。
#
# 每條連結只做一次（凍結），點存進 link_points，設定存進 link_info，用在哪些量尺存進 link_from；要用時從點重建
# （screen_step() |> line_step() |> error_step()，和 kits_linking() 同一段程式，所以係數和連結誤差完全相同）。
#   內部連結：參照世代以外的每個世代 × 領域 -> 同領域的參照世代（名字是起點量尺，例如 "lan M36"）
#   D 連結：參照世代的所有領域 -> D（錨題；各領域共用一條線，名字是 "D"）。沒有錨題的領域也用同一條線

# 這一階段用到的紀錄代碼（接上 study.R 時加進 STUDY_LOG_IDS；d_extended 已經在裡面）
STUDY_LINK_LOG_IDS <- c("link_internal", "link_d", "link_skipped")

# ---- update(x, anchors = ) ---------------------------------------------------------------------------------------

# anchors：錨題表（item_id、tau，像 filter(gsed_anchors, key == "gsed2406")），或 FALSE（只做內部連結）。
# 錨題表有好幾個 key 時一開始就停下來（不同 key 的 D 在不同量尺上），不要等到連結時才變成 link_skipped。
# 已凍結的連結不重做。做不了的連結（例如共同步驟不到 3 個、錨題太少）不讓整個 update 停下來：紀錄 link_skipped，
# 並說一聲（kits_message_scale）。新連結的 round 是 rounds 的最後一輪
study_link_impl <- function(x, anchors, link = NULL, ...) {
  no_extra_args(..., fun = "update")
  internal_only <- isFALSE(anchors)
  abort_if(!internal_only && !(is.data.frame(anchors) && all(c("item_id", "tau") %in% names(anchors))),
           "`anchors` must be an anchor table with item_id and tau (like filter(gsed_anchors, key == \"gsed2406\")), ",
           "or FALSE for the internal links only.")
  only <- link
  abort_if(!is.null(only) && (!is.character(only) || length(only) == 0 || anyNA(only)),
           "`link` must be NULL (every link still to make) or the names of links, e.g. \"lan M36\" or \"D\".")
  keys <- if (!internal_only && "key" %in% names(anchors)) unique(as.character(anchors$key)) else character()
  abort_if(length(keys) > 1, "The anchors hold more than one key (", paste(keys, collapse = ", "), "), which put D ",
           "on different metrics: choose one key, e.g. filter(gsed_anchors, key == \"gsed2406\").")
  abort_if(nrow(x$rounds) == 0, "The study has no round yet; links use the bank, so add a round first: ",
           "update(x, data = d).")
  round <- utils::tail(x$rounds$round, 1)
  s <- study_link_settings(x$settings$link)
  ref <- x$design$reference
  log <- list()
  skip <- \(domain, cohort, text) {
    log[[length(log) + 1]] <<- study_log_rows(round, domain, cohort, "link_skipped", text)
  }

  # 內部連結：每個（非參照世代 × 領域）一條
  todo <- study_internal_todo(x)
  # link：只做這幾條（kitsUI 一次做一條）。已做過的名字照樣接受（凍結，不重做）
  if (!is.null(only)) {
    known <- c(study_scale_label(todo$domain, todo$cohort), "D", x$link_info$link)
    bad <- setdiff(only, known)
    abort_if(length(bad) > 0, "No link to make named ", paste(bad, collapse = ", "), ". Links still to make: ",
             paste(c(study_scale_label(todo$domain, todo$cohort),
                     if (!any(x$link_info$kind == "anchors")) "D"), collapse = ", "), ".")
    abort_if(internal_only && "D" %in% only, "link = \"D\" needs an anchor table, not anchors = FALSE.")
    todo <- todo[study_scale_label(todo$domain, todo$cohort) %in% only, , drop = FALSE]
  }
  for (i in seq_len(nrow(todo))) {
    d <- todo$domain[i]
    co <- todo$cohort[i]
    from_label <- study_scale_label(d, co)
    to_label <- study_scale_label(d, ref)
    if (!any(x$bank$domain == d & x$bank$cohort == ref)) {
      skip(d, co, sprintf("internal link %s -> %s not made: %s is not in the bank yet.", from_label, to_label, to_label))
      next
    }
    link <- study_try_link(study_bank_thr(x$bank, d, co), study_bank_thr(x$bank, d, ref), s)
    if (is.character(link)) {
      skip(d, co, sprintf("internal link %s -> %s not made: %s", from_label, to_label, link))
      next
    }
    x <- study_add_link(x, link, from_label, "internal", data.frame(domain = d, cohort = co), d, ref, s, round,
                        key = NULL)
    log[[length(log) + 1]] <- study_log_rows(round, d, co, "link_internal", sprintf(
      "internal link %s -> %s made from %d common step(s) (%d dropped): intercept %s, slope %s.", from_label, to_label,
      link$n, length(link$dropped), format(link$intercept, digits = 4), format(link$slope, digits = 4)))
  }

  # D 連結：參照世代的所有領域共用一條
  if (!internal_only && !any(x$link_info$kind == "anchors") && (is.null(only) || "D" %in% only)) {
    x_log <- study_link_d(x, anchors, s, round)
    x <- x_log$x
    log <- c(log, x_log$log)
  }

  if (length(log) > 0) x$log <- rbind(x$log, study_table(do.call(rbind, log), "log"))
  skipped <- unlist(map(log, \(l) l$detail[l$id == "link_skipped"]))
  if (length(skipped) > 0) {
    kits_inform(paste(skipped, collapse = "\n"), class = "kits_message_scale")
  }
  x
}

# D 連結（還沒有時）。回傳 list(x, log)
study_link_d <- function(x, anchors, s, round) {
  ref <- x$design$reference
  domains <- study_ref_domains(x)
  if (length(domains) == 0) {
    return(list(x = x, log = list(study_log_rows(round, NA_character_, ref, "link_skipped", sprintf(
      "link to D not made: the bank has no scale of the reference cohort %s yet.", ref)))))
  }
  ref_items <- unique(x$bank$item_id[x$bank$cohort == ref])
  n_anchors <- length(unique(anchors$item_id[anchors$item_id %in% ref_items]))
  if (n_anchors < s$min_anchors) {
    return(list(x = x, log = list(study_log_rows(round, NA_character_, ref, "link_skipped", sprintf(
      "link to D not made: %d anchor item(s) in the bank of the reference cohort %s; settings$link$min_anchors is %d.",
      n_anchors, ref, as.integer(s$min_anchors))))))
  }
  thr <- stats::setNames(map(domains, \(d) study_bank_thr(x$bank, d, ref)), domains)
  link <- study_try_link(thr, anchors, s)
  if (is.character(link)) {
    return(list(x = x, log = list(study_log_rows(round, NA_character_, ref, "link_skipped",
                                                 paste("link to D not made:", link)))))
  }
  x <- study_add_link(x, link, "D", "anchors", data.frame(domain = domains, cohort = ref), NA_character_,
                      NA_character_, s, round, key = link$settings$key)
  # 每個領域一列：有幾個錨題，或沒有錨題、用同一條線（kitsUI 的 no_anchors）
  n_by <- map_int(domains, \(d) sum(link$points$domain == d))
  detail <- ifelse(n_by > 0,
                   sprintf("link to D made with %d anchor point(s) of this domain (%d in all, %d dropped).", n_by,
                           link$n, length(link$dropped)),
                   "link to D made; this domain has no anchor items, so it uses the same line (D units, not the GSED D).")
  list(x = x, log = list(study_log_rows(round, domains, ref, "link_d", detail)))
}

# ---- 已凍結的 D 連結延伸到新的參照世代量尺 ----------------------------------------------------------------------------

# kitsui_link_D_extend()：D 連結是各領域共用的一條線，所以之後才進題庫的參照世代量尺直接加進 link_from：
# 截距、斜率、點都不變，不重估。紀錄 d_extended。沒有 D 連結或沒有新量尺時原樣回傳。第 2 階段（加一輪）呼叫
study_extend_d <- function(x, round) {
  abort_if(!is.character(round) || length(round) != 1 || !round %in% x$rounds$round,
           "`round` must be one round of the study (a label in x$rounds$round).")
  d <- x$link_info$link[x$link_info$kind == "anchors"]
  if (length(d) == 0) {
    return(x)
  }
  ref <- x$design$reference
  have <- x$link_from$domain[x$link_from$link == d[1]]
  new <- setdiff(study_ref_domains(x), have)
  if (length(new) == 0) {
    return(x)
  }
  x$link_from <- rbind(x$link_from, study_table(data.frame(link = d[1], domain = new, cohort = ref, round = round),
                                                "link_from"))
  detail <- sprintf("link to D extended to %s: same line (intercept, slope and points unchanged), not re-estimated.",
                    study_scale_label(new, ref))
  x$log <- rbind(x$log, study_table(study_log_rows(round, new, ref, "d_extended", detail), "log"))
  x
}

# ---- 從點重建 kits_link -----------------------------------------------------------------------------------------

# kitsui_links()：names 是 NULL（全部）或連結的名字。回傳具名 list（照 link_info 的順序）。
# 每條連結重抽 n_boot 次，所以只重建要用的
study_link_objects <- function(x, names = NULL) {
  li <- x$link_info
  if (!is.null(names)) {
    bad <- setdiff(names, li$link)
    abort_if(length(bad) > 0, "No link named ", paste(bad, collapse = ", "), " in the study. The links are: ",
             if (nrow(li) == 0) "(none yet)" else paste(li$link, collapse = ", "), ".")
    li <- li[li$link %in% names, , drop = FALSE]
  }
  out <- map(seq_len(nrow(li)), \(i) study_link_rebuild(x, li[i, , drop = FALSE]))
  stats::setNames(out, li$link)
}

# kitsui_link_rebuild()、kitsui_link_meta()：一條連結的點加上 kits_link_points() 會記下的資訊（attr(, "link")），
# 再走 kits_linking() 的第 2 到 4 步。和第一次建的連結 identical()（test-study-link.R），所以 built（剛建好的連結，
# study_add_link() 給）就直接放進快取，之後要用時不再重抽
study_link_rebuild <- function(x, row, built = NULL) {
  anchors <- row$kind == "anchors"
  pts <- x$link_points[x$link_points$link == row$link, c("id", "item", "from", "to", "domain")]
  if (all(is.na(pts$domain))) pts$domain <- NULL
  rownames(pts) <- NULL
  fr <- x$link_from[x$link_from$link == row$link, , drop = FALSE]
  step <- if (row$step == "all") "all" else as.numeric(row$step)
  # 錨題的點是通過步（kits_linking() 接錨題時 step = 1）
  if (anchors) pts$step <- step
  from_scale <- study_scale_label(fr$domain, fr$cohort)
  if (anchors) names(from_scale) <- fr$domain
  key <- if ("key" %in% names(row) && !is.na(row$key)) row$key
  meta <- if (anchors) {
    no_anchors <- setdiff(fr$domain, pts$domain)
    list(kind = "anchors", step = step, no_anchors = if (length(no_anchors) > 0) no_anchors, key = key,
         from_scale = from_scale, to_scale = "D", n_items = length(unique(pts$item)))
  } else {
    list(kind = "calibration", step = step, from_scale = from_scale,
         to_scale = study_scale_label(row$to_domain, row$to_cohort), n_items = length(unique(pts$item)),
         items_total = study_items_total(x, fr$domain, fr$cohort, row$to_domain, row$to_cohort, row$round))
  }
  if (row$spread == "se") pts <- study_point_se(x, row, pts, fr)
  pts <- kits_table(pts, "kits_link_points")
  attr(pts, "link") <- meta
  # 篩點、直線、bootstrap 只由點和設定決定：算過就從快取拿（R/cache.R）
  study_cached("links", study_key(pts, meta, row$cut, row$spread, row$unit, row$n_boot, row$seed), \() {
    if (!is.null(built)) {
      return(built)
    }
    pts |>
      screen_step(row$cut, row$spread, row$unit) |>
      line_step() |>
      error_step(row$n_boot, row$seed)
  })
}

# kitsui_items_total()：做連結那一輪為止（含），題庫裡兩個量尺各有幾題（共同題的比例用）
study_items_total <- function(x, from_domain, from_cohort, to_domain, to_cohort, round) {
  b <- study_bank_upto(x, round)
  n <- \(d, co) length(unique(b$item_id[b$domain == d & b$cohort == co]))
  c(from = n(from_domain, from_cohort), to = n(to_domain, to_cohort))
}

# 做連結那一輪為止（含）的題庫：題庫只加不改，所以就是做連結時用的題庫。round 是 NA 的列（從舊表轉來）算在內
study_bank_upto <- function(x, round) {
  r <- x$rounds$round
  upto <- if (isTRUE(round %in% r)) r[seq_len(match(round, r))] else r
  x$bank[is.na(x$bank$round) | x$bank$round %in% upto, , drop = FALSE]
}

# spread = "se" 的連結要每個點的 SE：link_points 不存，從做連結時的題庫重算（題庫不變，所以和第一次相同）
study_point_se <- function(x, row, pts, fr) {
  bank <- study_bank_upto(x, row$round)
  key <- \(t) paste0(t$item_id, ":", t$item_score)
  if (row$kind == "anchors") {
    thr <- list_rbind(map(seq_len(nrow(fr)), \(i) {
      t <- study_bank_thr(bank, fr$domain[i], fr$cohort[i])
      data.frame(domain = fr$domain[i], key = key(t), thr_se = t$thr_se)
    }))
    pts$se_from <- thr$thr_se[match(paste(pts$domain, paste0(pts$item, ":", pts$step)), paste(thr$domain, thr$key))]
    return(pts)
  }
  from <- study_bank_thr(bank, fr$domain[1], fr$cohort[1])
  to <- study_bank_thr(bank, row$to_domain, row$to_cohort)
  pts$se_from <- from$thr_se[match(pts$id, key(from))]
  pts$se_to <- to$thr_se[match(pts$id, key(to))]
  pts
}

# ---- 換算路線 ----------------------------------------------------------------------------------------------------

# kitsui_link_path()：一個量尺的分數換到哪裡（名稱的部分是 study_path_names()，在 study_query.R）。先內部連結（不是參照世代、而且有內部連結時），再 D 連結
# （有 D 連結、而且它的 link_from 包含這時的量尺時）。回傳 kits_link 的具名 list（照換算的順序；
# 不換算時是空的 list），attr(, "scale") 是最後的量尺（"D"，或量尺名稱，例如 "lan M03"）
study_path <- function(x, domain, cohort) {
  abort_if(!is.character(domain) || length(domain) != 1 || is.na(domain), "`domain` must be one domain name.")
  abort_if(!is.character(cohort) || length(cohort) != 1 || is.na(cohort), "`cohort` must be one cohort name.")
  p <- study_path_names(x, domain, cohort)
  path <- p$names
  final <- p$final
  links <- if (length(path) > 0) study_link_objects(x, path)[path] else stats::setNames(list(), character())
  structure(links, scale = final)
}

# ---- 題庫的門檻 --------------------------------------------------------------------------------------------------

# kitsui_bank_thr()：一個量尺的題庫門檻（RP50），和 algo_thresholds(list(coef = , vcov = diag(beta_se^2)))
# 完全相同（algo_*() 在 1.0 離開 kits）。題庫沒有存 beta 的共變數，vcov 用 beta_se^2 的對角：thr 和 coef(kits_item)
# 完全相同，thr_se 是近似（只有 spread = "se" 用它）。attr(, "scale") 是量尺名稱（kits_linking() 讀）
study_bank_thr <- function(bank, domain, cohort) {
  b <- bank[bank$domain == domain & bank$cohort == cohort, , drop = FALSE]
  label <- study_scale_label(domain, cohort)
  abort_if(nrow(b) == 0, "The bank has no steps of ", label, "; calibrate this scale first.")
  # dplyr::arrange() 的順序（字串照 C locale）
  b <- b[order(b$item_id, b$item_score, method = "radix"), , drop = FALSE]
  b <- data.frame(item_id = b$item_id, item_score = b$item_score, beta = b$beta, se = b$beta_se)
  # 只由這個量尺的題庫決定：算過就從快取拿（R/cache.R）
  out <- study_cached("thr", study_key(b), \() b |>
    reframe(item_score = as.integer(item_score), beta, beta_se = se,
            step_thresholds(beta, diag(se^2, length(se)), 0.5), .by = item_id))
  structure(out, scale = label)
}

# ---- 小零件 ------------------------------------------------------------------------------------------------------

# 連結的設定（settings$link），型別固定：存進 link_info 再讀回來時完全相同
study_link_settings <- function(s) {
  list(cut = as.double(s$cut), spread = s$spread, unit = s$unit, n_boot = as.integer(s$n_boot),
       seed = as.integer(s$seed), min_anchors = s$min_anchors)
}

# 參照世代在題庫裡的領域（D 連結的起點），照字母（C locale）
study_ref_domains <- function(x) {
  d <- unique(x$bank$domain[x$bank$cohort == x$design$reference])
  d[order(d, method = "radix")]
}

# 還要做的內部連結：題庫裡非參照世代的（領域、世代），還沒有內部連結的
study_internal_todo <- function(x) {
  b <- unique(x$bank[x$bank$cohort != x$design$reference, c("domain", "cohort")])
  internal <- x$link_info$link[x$link_info$kind == "internal"]
  done <- x$link_from[x$link_from$link %in% internal, c("domain", "cohort")]
  b <- b[!paste(b$domain, b$cohort) %in% paste(done$domain, done$cohort), , drop = FALSE]
  b <- b[order(b$domain, b$cohort, method = "radix"), , drop = FALSE]
  rownames(b) <- NULL
  b
}

# kits_linking() 的四步（kitsUI 呼叫 kits_linking()；同一段程式）。kits 的錯誤（例如共同步驟不到 3 個）回傳訊息
study_try_link <- function(from, to, s) {
  tryCatch(
    points_step(from, to, NULL, NULL) |>
      screen_step(s$cut, s$spread, s$unit) |>
      line_step() |>
      error_step(s$n_boot, s$seed),
    kits_error = \(e) conditionMessage(e)
  )
}

# 一條新連結寫進 link_info、link_from、link_points
study_add_link <- function(x, link, name, kind, from, to_domain, to_cohort, s, round, key) {
  info <- data.frame(link = name, kind = kind, to_domain = to_domain, to_cohort = to_cohort,
                     step = as.character(link$settings$step), cut = s$cut, spread = s$spread, unit = s$unit,
                     n_boot = s$n_boot, seed = s$seed, round = round,
                     key = if (is.null(key)) NA_character_ else key)
  # key（錨題的 dscore key）：link_info 有 key 欄時才存（study_table() 只留規格的欄）
  x$link_info <- rbind(x$link_info, study_table(info, "link_info"))
  x$link_from <- rbind(x$link_from, study_table(data.frame(link = name, from, round = round), "link_from"))
  p <- as.data.frame(link$points)
  pts <- data.frame(link = name, id = p$id, item = p$item, from = p$from, to = p$to,
                    domain = if ("domain" %in% names(p)) p$domain else NA_character_)
  x$link_points <- rbind(x$link_points, study_table(pts, "link_points"))
  # 之後 predict() 從點重建這條連結時（同樣的鑰匙）從快取拿，不再重抽 n_boot 次
  # （只是先放進快取：這一步出錯時不影響這條連結）
  tryCatch(study_link_rebuild(x, x$link_info[x$link_info$link == name, , drop = FALSE], built = link),
           error = \(e) NULL)
  x
}

# 紀錄的列
study_log_rows <- function(round, domain, cohort, id, detail) {
  data.frame(round = round, domain = domain, cohort = cohort, item_id = NA_character_, id = id, detail = detail)
}
