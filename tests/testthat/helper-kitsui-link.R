# kitsUI 的連結函數（逐字複製，只給 test-study-link.R 比數字用）：kitsUI 0.9.9（commit 670a2da）的
# R/pipeline_fixed.R 8-24，R/pipeline_data.R 160-182，R/pipeline_link.R 12-192、213-234。
# 放在自己的環境裡（kitsui_env()），不和 kits 的內部函數混在一起；裡面呼叫 kits::kits_linking() 等匯出的函數。
kitsui_env <- function() {
  env <- new.env(parent = globalenv())
  local(envir = env, {
KITSUI_FIXED_COLS <- list(
  bank = c(scale = "c", item_id = "c", item_score = "i", beta = "d", beta_se = "d", round = "c"),
  versions = c(scale = "c", item_id = "c", current_id = "c", cohort = "c"),
  links = c(kind = "c", from_scale = "c", to_scale = "c", id = "c", item = "c", from = "d",
            to = "d", domain = "c", cut = "d", spread = "c", unit = "c", n_boot = "i", seed = "i",
            round = "c"),
  checks = c(round = "c", scale = "c", item_id = "c", check = "c", detail = "c"),
  waves = c(scale = "c", wave_m = "d", round = "c"),
  # 每個量尺、每個世代、每個波次的能力值摘要（校準的量尺上，還沒換算）與實際月齡的中位數
  # （age_med，0.3.11 起；之前的固定檔沒有時是 NA）：畫垂直圖用。
  # 連結是斜率為正的直線，中位數與 P25、P75 換算後仍然是中位數與 P25、P75
  wave_summary = c(scale = "c", cohort = "c", wave_m = "d", n = "i", p25 = "d", p50 = "d",
                   p75 = "d", age_med = "d", round = "c"),
  # 題目的通過步驟（得分至少 step 算通過）：題目表的門檻與 age50、作答設計圖用。
  # 沒列的題用 1；偏移後的新版本沿用原題號的設定
  pass_steps = c(item_id = "c", step = "i", round = "c")
)
KITSUI_NBSP <- "\u00a0"
scale_key <- function(domain, cohort) {
  paste(domain, gsub(" ", KITSUI_NBSP, cohort, fixed = TRUE))
}
scale_domain <- function(scale) sub(" [^ ]+$", "", scale)
scale_cohort <- function(scale) gsub(KITSUI_NBSP, " ", sub("^.* ", "", scale), fixed = TRUE)
# 用 ", " 接起來的量尺名稱（外部連結的 from_scale）拆回來。領域名稱有 ", " 時，照固定檔裡有的
# 量尺（題庫與 VERSION 的 Scales）接回去
kitsui_split_scales <- function(x, fixed = NULL) {
  parts <- strsplit(x, ", ", fixed = TRUE)[[1]]
  known <- unique(c(fixed$bank$scale, fixed$version$scales))
  if (length(known) == 0 || all(parts %in% known)) return(parts)
  out <- character()
  now <- NULL
  for (p in parts) {
    now <- if (is.null(now)) p else paste(now, p, sep = ", ")
    if (now %in% known) {
      out <- c(out, now)
      now <- NULL
    }
  }
  c(out, now)
}
kitsui_link_internal <- function(fixed, domain, cohort = NULL, n_boot = 2000, seed = 1) {
  if (is.null(cohort)) {
    others <- kitsui_internal_scales(fixed)
    cohort <- scale_cohort(others[scale_domain(others) == domain])
    if (length(cohort) == 0) {
      # 原文：題庫裡還沒有  |  參照世代（
      text <- paste0("\u984c\u5eab\u88e1\u9084\u6c92\u6709 ", domain, " \u53c3\u7167\u4e16\u4ee3\uff08", fixed$version$reference,
                     # 原文：）以外的量尺。
                     "\uff09\u4ee5\u5916\u7684\u91cf\u5c3a\u3002")
      return(list(fixed = fixed, link = NULL, new = FALSE, message = text))
    }
    if (length(cohort) > 1) {
      # 原文： 有好幾個世代可以做內部連結（ | 、 | ），
      kitDesign::kit_abort(domain, " \u6709\u597d\u5e7e\u500b\u4e16\u4ee3\u53ef\u4ee5\u505a\u5167\u90e8\u9023\u7d50\uff08", paste(cohort, collapse = "\u3001"), "\uff09\uff0c",
                           # 原文：請指定是哪一個世代。
                           "\u8acb\u6307\u5b9a\u662f\u54ea\u4e00\u500b\u4e16\u4ee3\u3002")
    }
  }
  from <- scale_key(domain, cohort)
  to <- scale_key(domain, fixed$version$reference)
  kitsui_link_once(fixed, from, "internal", function() {
    kits::kits_linking(kitsui_bank_thr(fixed, from), kitsui_bank_thr(fixed, to),
                       n_boot = n_boot, seed = seed)
  })
}

#' 外部連結：參照世代的各領域 -> D（錨題；kits 要求至少 3 個錨題）
#' @inherit kitsui_link_internal return
#' @noRd
kitsui_link_D <- function(fixed, anchors = kits::gsed_anchors[kits::gsed_anchors$key == "gsed2406", ], n_boot = 2000,
                          seed = 1) {
  ref <- kitsui_ref_scales(fixed)
  kitsui_link_once(fixed, "D", "D", function() {
    thr <- purrr::map(purrr::set_names(ref, scale_domain(ref)), \(s) kitsui_bank_thr(fixed, s))
    kits::kits_linking(thr, anchors, n_boot = n_boot, seed = seed)
  })
}

# 固定檔裡參照世代的量尺（外部連結的起點）
kitsui_ref_scales <- function(fixed) {
  scales <- fixed$version$scales
  scales[scale_cohort(scales) == fixed$version$reference]
}

# 題庫的門檻：kits 匯出的 algo_thresholds()（吃 coef 與 vcov）。題庫沒有存 beta 的共變數，
# vcov 用 beta_se^2 的對角：thr 和 coef(kits_item) 完全相同，thr_se 是近似（連結用 sd 篩點，不用它）
kitsui_bank_thr <- function(fixed, scale) {
  b <- fixed$bank |>
    dplyr::filter(.data$scale == !!scale) |>
    dplyr::arrange(.data$item_id, .data$item_score)
  # 原文：固定檔裡沒有  |  的題目參數，請先做這個量尺的題目校準。
  if (nrow(b) == 0) kitDesign::kit_abort("\u56fa\u5b9a\u6a94\u88e1\u6c92\u6709 ", scale, " \u7684\u984c\u76ee\u53c3\u6578\uff0c\u8acb\u5148\u505a\u9019\u500b\u91cf\u5c3a\u7684\u984c\u76ee\u6821\u6e96\u3002")
  coef <- data.frame(item_id = b$item_id, item_score = b$item_score, beta = b$beta, se = b$beta_se)
  thr <- kits:::algo_thresholds(list(coef = coef, vcov = diag(b$beta_se^2, nrow(b))))
  structure(thr, scale = scale)
}

# 已有就沿用；沒有就做一次，把點寫進 fixed$links（round 是這一回合）。
# 有沒有先看名稱（kitsui_link_names()），已有時只重建這一條（不重建全部）。
# kits 的錯誤（例如錨題不到 3 個）變成 message
kitsui_link_once <- function(fixed, name, kind, make) {
  if (name %in% kitsui_link_names(fixed)) {
    old <- kitsui_links(fixed, name)[[name]]
    # 原文：沿用固定檔裡的連結。
    return(list(fixed = fixed, link = old, new = FALSE, message = "\u6cbf\u7528\u56fa\u5b9a\u6a94\u88e1\u7684\u9023\u7d50\u3002"))
  }
  link <- tryCatch(make(), error = function(e) e)
  if (inherits(link, "error")) {
    return(list(fixed = fixed, link = NULL, new = FALSE, message = conditionMessage(link)))
  }
  round <- utils::tail(fixed$version$rounds, 1)
  fixed$links <- dplyr::bind_rows(fixed$links, kitsui_link_rows(link, kind, round))
  # 原文：已建立連結，存進固定檔。
  list(fixed = fixed, link = link, new = TRUE, message = "\u5df2\u5efa\u7acb\u9023\u7d50\uff0c\u5b58\u9032\u56fa\u5b9a\u6a94\u3002")
}

# 一條連結的點與設定（links.csv 的列）；from_scale 多個時以 ", " 接起來
kitsui_link_rows <- function(link, kind, round) {
  pts <- as.data.frame(link$points)
  st <- link$settings
  tibble::tibble(
    kind = kind, from_scale = paste(link$from_scale, collapse = ", "), to_scale = link$to_scale,
    id = pts$id, item = pts$item, from = pts$from, to = pts$to,
    domain = pts$domain %||% NA_character_, cut = st$cut, spread = st$spread, unit = st$unit,
    n_boot = as.integer(st$n_boot), seed = as.integer(st$seed),
    round = if (length(round) == 0) NA_character_ else round
  )
}

#' links.csv 每一列屬於哪一條連結：內部連結以起點量尺命名（"lan M36"），外部連結叫 "D"
#' @noRd
kitsui_link_key <- function(rows) ifelse(rows$kind == "D", "D", rows$from_scale)

#' 固定檔裡的連結名稱（同 kitsui_links() 的名稱）；沒有固定檔時為空
#' @noRd
kitsui_link_names <- function(fixed) {
  rows <- fixed$links
  if (is.null(rows) || nrow(rows) == 0) return(character())
  unique(kitsui_link_key(rows))
}

#' 從 links.csv 的點重建所有連結
#'
#' kits_link_screen(points) |> kits_link_line() |> kits_link_error()，和原本的 kits_linking()
#' 同一段計算，係數完全相同。點附上 kits_link_points() 會記下的資訊（種類、題數、兩邊的題數），
#' 所以 kits_link_check() 能用，診斷也和第一次相同。
#' 每條連結要重抽 n_boot 次（約 1 秒），所以一組固定檔只建一次，再傳給要用的函式。
#' @param names NULL（全部）或只重建這幾條（kitsui_link_names() 的名稱）
#' @return 具名 list：內部連結以起點量尺命名（"lan M36"），外部連結叫 "D"
#' @noRd
kitsui_links <- function(fixed, names = NULL) {
  rows <- fixed$links
  if (is.null(rows) || nrow(rows) == 0) return(list())
  if (!is.null(names)) rows <- rows[kitsui_link_key(rows) %in% names, ]
  purrr::map(split(rows, kitsui_link_key(rows)), \(r) kitsui_link_rebuild(r, fixed))
}

# 一條連結：links.csv 的幾列 -> kits_link
kitsui_link_rebuild <- function(r, fixed) {
  meta <- kitsui_link_meta(r, fixed)
  cols <- c("id", "item", "from", "to", if (!all(is.na(r$domain))) "domain")
  pts <- as.data.frame(r[cols])
  # 外部連結的點是錨題的通過步（kits_linking() 接錨題時 step = 1）
  if (meta$kind == "anchors") pts$step <- meta$step
  attr(pts, "link") <- meta
  link <- kits:::kits_link_screen(pts, cut = r$cut[1], spread = r$spread[1], unit = r$unit[1]) |>
    kits:::kits_link_line()
  if (r$n_boot[1] > 0) link <- kits:::kits_link_error(link, r$n_boot[1], r$seed[1])
  link
}

# kits_link_points() 記在點上的資訊，從存下來的點與題庫補回來：
#   n_items 是點裡的題數；items_total 是做連結那一回合為止，題庫裡兩個量尺各有幾題；
#   外部連結裡沒有錨題的領域（no_anchors）用同一條線
kitsui_link_meta <- function(r, fixed) {
  from <- kitsui_split_scales(r$from_scale[1], fixed)
  to <- r$to_scale[1]
  if (r$kind[1] == "D") {
    no_anchors <- setdiff(scale_domain(from), r$domain)
    return(list(kind = "anchors", step = 1L, no_anchors = if (length(no_anchors)) no_anchors,
                from_scale = from, to_scale = to, n_items = dplyr::n_distinct(r$item)))
  }
  list(kind = "calibration", step = "all", from_scale = from, to_scale = to,
       n_items = dplyr::n_distinct(r$item),
       items_total = kitsui_items_total(fixed, c(from = from, to = to), r$round[1]))
}

# 做連結那一回合為止（含），題庫裡各量尺的題數；round 不明時用整個題庫
kitsui_items_total <- function(fixed, scales, round) {
  rounds <- fixed$version$rounds
  upto <- if (isTRUE(round %in% rounds)) rounds[seq_len(match(round, rounds))] else rounds
  bank <- dplyr::filter(fixed$bank, .data$round %in% upto)
  purrr::map_int(scales, \(s) dplyr::n_distinct(bank$item_id[bank$scale == s]))
}

#' 已凍結的外部連結（到 D）延伸到之後才進題庫的參照世代量尺
#'
#' kits 的外部連結是各領域共用的一條線，沒有錨題的領域也用同一條線。所以新的參照世代量尺
#' （例如之後才校準的 "soc M03"）直接加進外部連結的起點：截距、斜率、點都不變，不重新估計。
#' @return list(fixed, log)：fixed$links 的 from_scale 加上新的量尺，fixed$checks 與 log 各一列
#'   （check = "D extended"；log 的 detail 是中文、detail_en 是英文，checks 寫英文）；
#'   沒有外部連結或沒有新量尺時不變
#' @noRd
kitsui_link_D_extend <- function(fixed, round) {
  d <- fixed$links$kind == "D"
  from <- if (any(d)) kitsui_split_scales(fixed$links$from_scale[which(d)[1]], fixed)
  new <- setdiff(kitsui_ref_scales(fixed), from)
  if (!any(d) || length(new) == 0) return(list(fixed = fixed, log = NULL))
  fixed$links$from_scale[d] <- paste(c(from, new), collapse = ", ")
  log <- tibble::tibble(
    round = round, scale = new, item_id = NA_character_, check = "D extended",
    # 原文：外部連結延伸到  | ：同一條線（截距、斜率、點都不變），沒有重新估計
    detail = paste0("\u5916\u90e8\u9023\u7d50\u5ef6\u4f38\u5230 ", new, "\uff1a\u540c\u4e00\u689d\u7dda\uff08\u622a\u8ddd\u3001\u659c\u7387\u3001\u9ede\u90fd\u4e0d\u8b8a\uff09\uff0c\u6c92\u6709\u91cd\u65b0\u4f30\u8a08"),
    detail_en = paste0("external link extended to ", new,
                       ": same line (intercept, slope and points unchanged), not re-estimated")
  )
  # checks.csv 寫英文
  checks <- dplyr::mutate(log, detail = .data$detail_en)
  fixed$checks <- dplyr::bind_rows(fixed$checks, checks[names(KITSUI_FIXED_COLS$checks)])
  list(fixed = fixed, log = log)
}
#' 一個量尺的換算路線：先內部連結（不是參照世代時），再外部連結到 D（有外部連結、且起點包含時）
#' @return 連結的名稱（kitsui_links() 的名稱），例如 c("lan M36", "D")
#' @noRd
kitsui_link_path <- function(fixed, scale) {
  # 沒有固定檔、或固定檔裡還沒有連結：不換算
  if (is.null(fixed$links) || nrow(fixed$links) == 0) return(character())
  rows <- dplyr::distinct(fixed$links, .data$kind, .data$from_scale, .data$to_scale)
  internal <- dplyr::filter(rows, .data$kind == "internal", .data$from_scale == !!scale)
  now <- if (nrow(internal) > 0) internal$to_scale[1] else scale
  d <- dplyr::filter(rows, .data$kind == "D")
  to_d <- nrow(d) > 0 && now %in% kitsui_split_scales(d$from_scale[1], fixed)
  as.character(c(if (nrow(internal) > 0) scale, if (to_d) "D"))
}

# ③ 連結頁的狀態與檢核 ----

#' 可以做內部連結的量尺：題庫裡不是參照世代的量尺（每個世代、每個領域各一條，都連到參照世代）
#' @noRd
kitsui_internal_scales <- function(fixed) {
  scales <- union(fixed$version$scales, unique(fixed$bank$scale))
  sort(scales[scale_cohort(scales) != fixed$version$reference])
}
  })
  env
}
