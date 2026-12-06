# 容器（kits 1.0）第 4 階段：通過步、個人分數、取表。全部從 kitsUI 的 pipeline_score.R、pipeline_vertical.R 搬過來，
# 數字要和 kitsUI 完全相同（kits-work/reference 的四輪標準答案）。
#   update(x, steps = )：study_steps()（kitsui_steps_check()、kitsui_steps_merge()、kitsui_fixed_pass_steps()）
#   predict(x, newdata)：study_predict()（kitsui_score()、kitsui_score_rows()）
#   as.data.frame(x, what = "items" | "raw_table" | "vertical" | "plan")：study_query_*()
# 分數不存進物件（spec §9.6）：每次從題庫的參數重算。題庫只加不改，所以同一份資料每次的分數都一樣。

# ---- update(x, steps = )：通過步 -------------------------------------------------------------------------------

# steps：data.frame（item_id、step；其他欄不看），或用題號當名字的數字向量，例如 c(lanc02 = 2)。
# 列出的題改成新的 step，沒列的題不變；step = 1 是改回預設。新版本的題號（例如 bodyaf15_r2）換回原來的題號
# （新版本沿用原題號的設定）。檢查（kitsui_steps_check()）：step 是 1 以上的整數、同一題不能給兩個不同的 step、
# 題庫裡每一個量尺、每一個版本都有這一步（最高分數取最小的）。題庫裡沒有的題：警告，設定照樣存（之後的輪次用得到）。
# 有改的題記一列紀錄（id "pass_step"），round 是最後一輪；什麼都沒改時原樣回傳
study_steps <- function(x, steps, ...) {
  no_extra_args(..., fun = "update")
  abort_if(nrow(x$rounds) == 0, "The study has no round yet; pass steps refer to the items of the bank, so add a ",
           "round first: update(x, data = d).")
  tab <- study_steps_input(steps)
  new <- study_steps_check(tab, study_known_steps(x))
  round <- utils::tail(x$rounds$round, 1)
  old <- study_steps_vec(x$pass_steps)
  # kitsui_steps_merge()：列出的題換成新的 step，沒列的題不變；只留不是 1 的題
  merged <- old
  merged[names(new)] <- new
  merged <- merged[merged != 1]
  ps <- study_pass_steps(x$pass_steps, merged, round)
  if (identical(ps, x$pass_steps)) {
    return(x)
  }
  was <- unname(old[names(new)])
  was[is.na(was)] <- 1L
  hit <- was != new
  if (any(hit)) {
    detail <- sprintf("pass step %d (was %d): a score of at least %d passes", new[hit], was[hit], new[hit])
    x$log <- rbind(x$log, study_table(study_log(round, NA_character_, NA_character_, names(new)[hit], "pass_step",
                                                detail), "log"))
  }
  x$pass_steps <- ps
  x
}

# steps 轉成 data.frame(item_id, step)，step 還是原樣（檢查在 study_steps_check()）
study_steps_input <- function(steps) {
  if (is.data.frame(steps)) {
    miss <- setdiff(c("item_id", "step"), names(steps))
    abort_if(length(miss) > 0, "`steps` must have the columns item_id and step; it lacks: ", paste(miss, collapse = ", "),
             ".")
    return(data.frame(item_id = as.character(steps$item_id), step = as.character(steps$step)))
  }
  ok <- is.atomic(steps) && (is.numeric(steps) || is.character(steps)) && length(steps) > 0 && !is.null(names(steps))
  abort_if(!ok, "`steps` must be a data.frame with item_id and step, or whole numbers named by item, ",
           "e.g. c(lanc02 = 2).")
  data.frame(item_id = names(steps), step = as.character(unname(steps)))
}

# 題庫裡每個量尺的每一題（目前的題號）：原來的題號、最高分數（kitsui_round_item_steps() 用這一輪的校準；
# 容器用整個題庫）
study_known_steps <- function(x) {
  b <- x$bank
  if (nrow(b) == 0) {
    return(data.frame(current_id = character(), item_id = character(), top = integer()))
  }
  top <- stats::aggregate(item_score ~ domain + cohort + item_id, data = b, FUN = max)
  data.frame(current_id = top$item_id, item_id = study_base_ids(top$item_id, x$versions), top = as.integer(top$item_score))
}

# kitsui_base_ids()：目前的題號換回原來的題號（versions 的 current_id -> item_id）；不是新版本的題不變
study_base_ids <- function(ids, versions) {
  if (NROW(versions) == 0) {
    return(ids)
  }
  coalesce(versions$item_id[match(ids, versions$current_id)], ids)
}

# kitsui_steps_check()：擋下來的是錯誤（kits_error_input，step 太高時 kits_error_items，帶 $items），
# 題庫裡沒有的題只警告（kits_warning_data）。回傳原來的題號 -> step（整數）
study_steps_check <- function(tab, known) {
  id <- trimws(as.character(tab$item_id))
  raw <- trimws(as.character(tab$step))
  keep <- !is.na(id) & nzchar(id)
  id <- id[keep]
  raw <- raw[keep]
  abort_if(length(id) == 0, "`steps` lists no item.")
  id <- coalesce(known$item_id[match(id, known$current_id)], id)
  num <- suppressWarnings(as.numeric(raw))
  bad <- is.na(num) | num < 1 | num != round(num)
  if (any(bad)) {
    shown <- ifelse(is.na(raw) | raw == "", "blank", raw)
    e <- kits_condition(paste0("`steps$step` must be whole numbers >= 1; these are not: ",
                               some_ids(paste0(id[bad], " (", shown[bad], ")"), 10), "."), "kits_error_input", "error")
    e$items <- unique(id[bad])
    kits_stop(e)
  }
  n <- tapply(num, id, \(v) length(unique(v)))
  twice <- names(n)[n > 1]
  abort_if(length(twice) > 0, "`steps` gives one item two different steps: ", some_ids(twice, 10),
           ". List each item once.")
  ok <- unique(data.frame(item_id = id, step = as.integer(num)))
  tops <- tapply(known$top, known$item_id, min)
  top <- unname(tops[ok$item_id])
  over <- !is.na(top) & ok$step > top
  if (any(over)) {
    e <- kits_condition(paste0("These items have no such high score in the bank (every scale and version of the ",
                               "item must have the step): ",
                               some_ids(sprintf("%s (step %d, highest %d)", ok$item_id[over], ok$step[over], top[over]), 10),
                               "."), "kits_error_items", "error")
    e$items <- ok$item_id[over]
    kits_stop(e)
  }
  unknown <- ok$item_id[is.na(top)]
  if (length(unknown) > 0) {
    kits_warn("Not in the bank: ", some_ids(unknown, 10), ". Their pass steps are kept for later rounds; ",
              "if this is a typo, set them back with step = 1.", class = "kits_warning_data")
  }
  stats::setNames(ok$step, ok$item_id)
}

# kitsui_steps_vec()：pass_steps 表 -> 原來的題號 -> step（每題最後一列）
study_steps_vec <- function(tab) {
  if (NROW(tab) == 0) {
    return(stats::setNames(integer(), character()))
  }
  tab <- slice_tail_by(as.data.frame(tab), "item_id")
  stats::setNames(as.integer(tab$step), as.character(tab$item_id))
}

# kitsui_fixed_pass_steps()：新的 pass_steps，一題一列。這一次新設或改了的題 round 是這一輪；沒改的題留原來的輪；
# 原來列著、這一次改回 1 的題留一列 step = 1。都沒有改時原樣回傳
study_pass_steps <- function(old_tab, steps, round) {
  old <- slice_tail_by(as.data.frame(old_tab), "item_id")
  ids <- union(old$item_id, names(steps))
  now <- unname(steps[ids])
  now[is.na(now)] <- 1L
  at <- match(ids, old$item_id)
  same <- !is.na(at) & coalesce(old$step[at] == now, FALSE)
  if (all(same) && length(ids) == nrow(old_tab)) {
    return(old_tab)
  }
  keep <- !is.na(at) | now != 1
  out <- data.frame(item_id = ids, step = as.integer(now), round = ifelse(same, old$round[at], round))[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# kitsui_item_step_arg()：一個量尺 kits_item_table(step = ) 的值。目前的題號當名字，只列不是 1 的題；
# 每一題都是 1 時是 1。這個量尺裡沒有這一步的題用 1
study_item_step_arg <- function(thr, steps, versions) {
  if (length(steps) == 0) {
    return(1)
  }
  ids <- unique(as.character(thr$item_id))
  st <- unname(steps[study_base_ids(ids, versions)])
  has <- map_lgl(seq_along(ids), \(j) !is.na(st[j]) && any(thr$item_id == ids[j] & thr$item_score == st[j]))
  ok <- has & st != 1
  if (!any(ok)) {
    return(1)
  }
  stats::setNames(as.integer(st[ok]), ids[ok])
}

# ---- 計分的零件 --------------------------------------------------------------------------------------------------

# 這份資料每個資料量尺的每個波次用哪一個題庫（study_plan()），照 kitsUI 的順序：參照世代在前，再依量尺名稱、
# 波次（kitsui_round_plan()；分數表、題目表的量尺順序都照它）
study_query_plan <- function(x, data, bank = NULL) {
  plan <- study_plan(x, data, bank)
  ref <- x$design$reference
  o <- order(plan$cohort != ref, study_scale_label(plan$domain, plan$cohort), plan$wave_m, method = "radix")
  plan <- plan[o, , drop = FALSE]
  rownames(plan) <- NULL
  plan
}

# 資料分給各個題庫的量尺（照 plan 的順序）。每個量尺：題號改成目前的版本（study_current_ids()），作答矩陣
# （study_matrix()），只留題庫裡有的題（這一輪沒放進題庫的題不計分），分數超過題庫最高步的併為最高步（題庫沒有
# 更高的步驟；校準時的上限 study_cap() 加進題庫的步驟都在題庫裡，所以和那一輪的矩陣相同）。
# 題庫是空的量尺不計分（說一聲）。回傳 list(data, persons, parts)；parts 每個是 list(domain, cohort（題庫的世代）,
# label, X, parms（item_id、item_score、beta，attr scale）, cohorts（資料的世代）)
study_score_parts <- function(x, newdata, bank = NULL) {
  # 只由研究的表（紀錄 log 和 info 除外）、資料和手動的題庫決定：算過就從快取拿（R/cache.R）
  key <- study_key(unclass(x)[setdiff(names(x), c("log", "info"))], newdata, bank)
  out <- study_cached("parts", key, \() study_score_parts_impl(x, newdata, bank))
  if (length(out$none) > 0) {
    kits_inform("No bank (or no bank items) for ", paste(unique(out$none), collapse = ", "),
                ": these rows are not scored. Add a round with these data first.", class = "kits_message_data")
  }
  out
}
study_score_parts_impl <- function(x, newdata, bank = NULL) {
  data <- study_check_data(newdata)
  round <- study_data_round(x, data)
  plan <- study_query_plan(study_state_before(x, round), data, bank)
  keys <- unique(plan[c("domain", "bank_cohort")])
  none <- character()
  parts <- map(seq_len(nrow(keys)), \(i) {
    d <- keys$domain[i]
    co <- keys$bank_cohort[i]
    part <- plan[plan$domain == d & plan$bank_cohort == co, , drop = FALSE]
    b <- x$bank[x$bank$domain == d & x$bank$cohort == co, , drop = FALSE]
    if (nrow(b) == 0) {
      none <<- c(none, study_scale_label(d, co))
      return(NULL)
    }
    rows <- study_current_ids(x, semi_rows(data, part), d, co)
    X <- study_matrix(rows, length(unique(part$cohort)) > 1)
    X <- X[, colnames(X) %in% b$item_id, drop = FALSE]
    if (ncol(X) == 0) {
      none <<- c(none, study_scale_label(d, co))
      return(NULL)
    }
    top <- tapply(b$item_score, b$item_id, max)
    for (it in colnames(X)) {
      over <- !is.na(X[, it]) & X[, it] > top[[it]]
      X[over, it] <- top[[it]]
    }
    label <- study_scale_label(d, co)
    list(domain = d, cohort = co, label = label, X = X, parms = study_part_parms(x$bank, d, co, X),
         cohorts = unique(part$cohort))
  })
  list(data = data, persons = study_persons(data), parts = compact(parts), plan = plan, round = round, none = none)
}

# 一輪開始前的研究（只給題庫計畫用）：題庫、波次、連結只留這一輪之前的輪次加的（題庫、波次、連結只加不改）。
# round 是 NA 時原樣回傳
study_state_before <- function(x, round) {
  if (is.na(round)) {
    return(x)
  }
  earlier <- x$rounds$round[seq_len(match(round, x$rounds$round) - 1)]
  old <- \(t) t[is.na(t$round) | t$round %in% earlier, , drop = FALSE]
  for (nm in c("bank", "waves", "link_info", "link_from")) x[[nm]] <- old(x[[nm]])
  x
}

# 一個量尺計分用的參數：題庫裡這個量尺、X 有的題的每一步（update() 的波次摘要也用它，見 study_wave_summary()）
study_part_parms <- function(bank, domain, cohort, X) {
  b <- bank[bank$domain == domain & bank$cohort == cohort, , drop = FALSE]
  parms <- structure(b[b$item_id %in% colnames(X), c("item_id", "item_score", "beta")],
                     scale = study_scale_label(domain, cohort))
  rownames(parms) <- NULL
  parms
}

# 一個量尺校準量尺上的分數（kits_subj()，還沒換算）
# 只由作答、參數和受試者決定：算過就從快取拿（R/cache.R）
study_own_scores <- function(part, persons) {
  study_cached("own", study_key(part$X, part$parms, persons), \() kits_subj(part$X, part$parms, persons = persons))
}

# 換算路線上的連結名稱（study_path() 的名稱部分）；stage = "internal" 時只有內部連結。
# 回傳 list(names, final)：final 是最後的量尺名稱（"D" 或例如 "lan M03"）
study_path_names <- function(x, domain, cohort, stage = c("external", "internal")) {
  stage <- match.arg(stage)
  li <- x$link_info
  fr <- x$link_from
  on <- \(link, d, co) any(fr$link == link & fr$domain == d & fr$cohort == co)
  path <- character()
  now <- c(domain, cohort)
  internal <- li[li$kind == "internal", , drop = FALSE]
  hit <- which(map_lgl(internal$link, \(l) on(l, domain, cohort)))
  if (length(hit) > 0) {
    path <- internal$link[hit[1]]
    now <- c(internal$to_domain[hit[1]], internal$to_cohort[hit[1]])
  }
  final <- study_scale_label(now[1], now[2])
  d <- li$link[li$kind == "anchors"]
  if (stage == "external" && length(d) > 0 && on(d[1], now[1], now[2])) {
    path <- c(path, d[1])
    final <- "D"
  }
  list(names = path, final = final)
}

# 依序換算（kitsui_convert_path()）：沒有連結時原樣
study_convert_path <- function(x, links) {
  if (length(links) == 0) x else do.call(kits_convert, c(list(x), unname(links)))
}

# 要用到的連結只重建一次（每條連結重抽 n_boot 次）
study_query_links <- function(x, parts) {
  need <- unique(unlist(map(parts, \(p) study_path_names(x, p$domain, p$cohort)$names)))
  if (length(need) == 0) stats::setNames(list(), character()) else study_link_objects(x, need)
}

# predict() 的 to：NULL 時有 D 連結就是 "D"，沒有時是 "reference"（參照世代的量尺；kitsUI 的 ref_score）
study_target <- function(x, to) {
  if (is.null(to)) {
    return(if (any(x$link_info$kind == "anchors")) "D" else "reference")
  }
  match_option(to, c("D", "reference", "bank"), "to")
}

# ---- predict(x, newdata) ----------------------------------------------------------------------------------------

#' Person scores of a study
#'
#' Scores `newdata` with the fixed parameters of the bank of a [kits()] study, and converts them
#' along the links of the study (the internal link to the reference cohort, then the link to D).
#' The scores are computed again at each call; the study does not keep them.
#'
#' Each data scale (domain x cohort) and wave uses the bank the rules choose (the same plan as
#' [update()][update.kits] with `data`; see `as.data.frame(x, what = "plan", newdata = )`): item ids
#' go to their current version, items not in that bank are not scored, and scores above the
#' highest step of the bank count as the highest step. Rows whose scale has no bank yet are left
#' out, with a message.
#'
#' @param object A study from [kits()].
#' @param newdata Responses in long format, as in `update(x, data = )`: `visit_id`, `domain`,
#'   `cohort`, `wave_m`, `item_id`, `item_score`, and any of `subj_id`, `age_m`, `sex`.
#' @param to Where `score` is: `"D"` (after the link to D), `"reference"` (on the scale of the
#'   reference cohort, after the internal links) or `"bank"` (no conversion). Default: `"D"` when
#'   the study has a link to D, else `"reference"`.
#' @param bank Optional manual choice of banks, as in `update(x, data = , bank = )`: a data.frame
#'   with `domain`, `cohort`, `bank_cohort`.
#' @param ... Not used.
#' @return A data.frame, one row per person-wave and scale, in the order of the plan: `visit_id`,
#'   the child's columns of `newdata` (`subj_id`, `cohort`, `wave_m`, `age_m`, `sex`), `domain`,
#'   `bank_cohort` (the cohort of the bank used; another cohort's when borrowed), `scale` (where
#'   the conversion ends: `"D"` or a scale such as `"lan M03"`), `raw`, `theta`, `se` (the WLE and
#'   its SE on the scale of the bank), `score`, `score_se` (on the scale `to`; `NA` when the
#'   conversion does not reach it), `se_link` (the linking error) and `se_total` (`score_se` and
#'   `se_link` together; both `NA` when `settings$score$se_link` is `FALSE`).
#' @seealso [kits()], [update.kits()].
#' @examples
#' d <- as.data.frame(kitm03$responses)
#' d <- d[d$domain == "lan" & d$wave_m %in% c(3, 6), ]
#' st <- update(kits(), data = d)
#' head(predict(st, d))
#' @export
predict.kits <- function(object, newdata, to = NULL, bank = NULL, ...) {
  no_extra_args(..., fun = "predict")
  abort_if(missing(newdata) || is.null(newdata), "Give the responses to score: predict(x, newdata = d).")
  validate_study(object)
  to <- study_target(object, to)
  sp <- study_score_parts(object, newdata, bank)
  links <- study_query_links(object, sp$parts)
  ref <- object$design$reference
  se_link <- isTRUE(object$settings$score$se_link)
  rows <- map(sp$parts, \(p) {
    own_s <- study_own_scores(p, sp$persons)
    own <- as.data.frame(own_s)
    stage <- if (to == "reference") "internal" else "external"
    path <- study_path_names(object, p$domain, p$cohort, stage)
    reached <- switch(to, D = path$final == "D", reference = path$final == study_scale_label(p$domain, ref), bank = TRUE)
    final <- if (to == "bank") p$label else path$final
    conv <- if (to == "bank") own else as.data.frame(study_convert_path(own_s, links[path$names]))
    na <- rep(NA_real_, nrow(own))
    pick <- \(col) if (reached && col %in% names(conv)) conv[[col]] else na
    cols <- intersect(c("subj_id", "cohort", "wave_m", "age_m", "sex"), names(own))
    data.frame(visit_id = own$visit_id, own[cols], domain = p$domain, bank_cohort = p$cohort, scale = final,
               raw = own$raw, theta = own$theta, se = own$se, score = pick("theta"), score_se = pick("se"),
               se_link = if (se_link) pick("se_link") else na, se_total = if (se_link) pick("se_total") else na)
  })
  study_rbind(rows, data.frame(visit_id = character(), domain = character(), bank_cohort = character(),
                               scale = character(), raw = integer(), theta = double(), se = double(), score = double(),
                               score_se = double(), se_link = double(), se_total = double()))
}

# ---- as.data.frame(x, what = "plan") ----------------------------------------------------------------------------

# 這份資料每個資料量尺、每個波次會用哪一個題庫（不改物件）。給下一輪的資料：預先看 update(x, data = ) 會怎麼做；
# 給某一輪的資料（md5 和 sources 的那一輪相同）：照那一輪開始前的研究算，就是那一輪用的題庫（手動選的題庫要再給
# 一次 bank =）
study_query_plan_table <- function(x, newdata, bank = NULL) {
  if (is.null(newdata)) {
    abort_if(!is.null(bank), "`bank` needs `newdata`: as.data.frame(x, what = \"plan\", newdata = d, bank = b).")
    return(study_query_plan_stored(x))
  }
  data <- study_check_data(newdata)
  study_query_plan(study_state_before(x, study_data_round(x, data)), data, bank)
}

# 沒給 newdata：每一輪用的題庫計畫，從存著的表重建（不用原始資料）。wave_summary 記著每一輪校準過的
# 「題庫的世代 x 資料的世代 x 波次」，study_plan() 只用資料的（domain、cohort、wave_m），所以拿它當那一輪的資料，
# 照那一輪開始前的研究算規則；存著的題庫和規則不同的，就是那一輪手動選的（study_apply_choice()，說明文字和
# update() 記的相同）。停下來的量尺沒有 wave_summary，不在表裡。
study_query_plan_stored <- function(x) {
  ws <- as.data.frame(x$wave_summary)
  rounds <- x$rounds$round[x$rounds$round %in% ws$round]
  rows <- lapply(rounds, \(r) {
    w <- unique(ws[ws$round == r, c("domain", "cohort", "data_cohort", "wave_m")])
    pieces <- data.frame(domain = w$domain, cohort = w$data_cohort, wave_m = w$wave_m)
    before <- study_state_before(x, r)
    plan <- study_query_plan(before, unique(pieces))
    stored <- w$cohort[match(paste(plan$domain, plan$cohort, plan$wave_m),
                             paste(w$domain, w$data_cohort, w$wave_m))]
    diff <- !is.na(stored) & stored != plan$bank_cohort
    if (any(diff)) {
      choice <- unique(data.frame(domain = plan$domain[diff], cohort = plan$cohort[diff], bank_cohort = stored[diff]))
      plan <- study_apply_choice(before, plan, choice)
    }
    cbind(round = r, plan)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(round = character(), domain = character(), cohort = character(), wave_m = double(),
                      bank_cohort = character(), rule_cohort = character(), borrowed = logical(), manual = logical(),
                      detail = character())
  }
  rownames(out) <- NULL
  out
}

# ---- as.data.frame(x, what = "items")：題目表 -------------------------------------------------------------------

# kitsui_item_table()、kitsui_item_thresholds()：每個量尺每一題一列，通過步那一步的門檻在三把尺上：
# threshold（題庫的量尺）、threshold_ref（參照世代的量尺；參照世代自己就是 threshold）、threshold_d（D）。
# 沒給 newdata 時是題庫裡的每一題（所有版本）；給了時是這份資料計分用到的題（和那一輪校準的題相同），
# 波次單位是月、資料有 age_m 時加上通過月齡 age50（得分至少 step 的孩子過半的月齡）
study_query_items <- function(x, newdata = NULL, bank = NULL) {
  steps <- study_steps_vec(x$pass_steps)
  if (is.null(newdata)) {
    sc <- study_scales(x)
    parts <- map(seq_len(nrow(sc)), \(i) {
      list(domain = sc$domain[i], cohort = sc$cohort[i], label = study_scale_label(sc$domain[i], sc$cohort[i]))
    })
    persons <- NULL
  } else {
    sp <- study_score_parts(x, newdata, bank)
    parts <- sp$parts
    persons <- sp$persons
  }
  links <- study_query_links(x, parts)
  ref <- x$design$reference
  rows <- map(parts, \(p) {
    b <- x$bank[x$bank$domain == p$domain & x$bank$cohort == p$cohort, , drop = FALSE]
    if (!is.null(p$X)) b <- b[b$item_id %in% colnames(p$X), , drop = FALSE]
    thr <- study_bank_thr(b, p$domain, p$cohort)
    thr <- structure(as.data.frame(thr)[c("item_id", "item_score", "beta", "thr")], scale = p$label)
    step <- study_item_step_arg(thr, steps, x$versions)
    ages <- if (!is.null(p$X) && x$design$wave_unit == "months") study_item_ages(p$X, persons, p$cohorts)
    tab <- as.data.frame(kits_item_table(thr, data = ages, step = step))
    at_step <- \(links) {
      conv <- as.data.frame(kits_item_table(study_convert_path(thr, links), step = step))
      conv$D[match(tab$item_id, conv$item_id)]
    }
    inner <- study_path_names(x, p$domain, p$cohort, "internal")
    full <- study_path_names(x, p$domain, p$cohort, "external")
    na <- rep(NA_real_, nrow(tab))
    thr_ref <- if (length(inner$names) > 0) at_step(links[inner$names]) else if (p$cohort == ref) tab$D else na
    thr_d <- if (full$final == "D") at_step(links[full$names]) else na
    data.frame(domain = p$domain, cohort = p$cohort, item_id = tab$item_id,
               step = if ("step" %in% names(tab)) as.integer(tab$step) else rep(1L, nrow(tab)),
               threshold = tab$D, threshold_ref = thr_ref, threshold_d = thr_d,
               age50 = if ("age50" %in% names(tab)) tab$age50 else na)
  })
  study_rbind(rows, data.frame(domain = character(), cohort = character(), item_id = character(), step = integer(),
                               threshold = double(), threshold_ref = double(), threshold_d = double(), age50 = double()))
}

# kitsui_item_ages()：作答矩陣加上每個列次的 visit_id、age_m、wave_m（kits_item_table(data = ) 的寬格式）；
# 沒有 age_m 時 NULL。兩個世代的 visit_id 可能重複，所以只看這個量尺的資料的世代
study_item_ages <- function(X, persons, cohorts) {
  if (!all(c("age_m", "wave_m") %in% names(persons))) {
    return(NULL)
  }
  if ("cohort" %in% names(persons)) persons <- persons[persons$cohort %in% cohorts, , drop = FALSE]
  ages <- persons[match(rownames(X), persons$visit_id), c("visit_id", "age_m", "wave_m")]
  cbind(as.data.frame(ages), X)
}

# 疊起來；沒有列時回傳 empty
study_rbind <- function(rows, empty) {
  rows <- compact(rows)
  if (length(rows) == 0) {
    return(empty)
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# ---- as.data.frame(x, what = "raw_table")：原始分對照表 ---------------------------------------------------------

# kitsui_raw_table()：每個量尺、每個波次的標準題本（kits_subj_table()），每個原始分的 theta、se 在題庫的量尺上；
# theta_ref、se_ref 是內部連結後（參照世代的量尺；參照世代自己就是 theta、se）；score、score_se、se_link、
# se_total 是換到 D 之後（換不到 D 時 NA）
study_query_raw <- function(x, newdata, bank = NULL) {
  sp <- study_score_parts(x, newdata, bank)
  links <- study_query_links(x, sp$parts)
  ref <- x$design$reference
  keys <- c("wave_m", "n_items", "raw")
  counts <- c("n", "pct", "cum_pct", "wave_n", "form_pct")
  rows <- map(sp$parts, \(p) {
    table <- kits_subj_table(study_own_scores(p, sp$persons))
    tab <- as.data.frame(table)
    out <- data.frame(domain = p$domain, cohort = p$cohort, tab[keys], theta = tab$theta, se = tab$se)
    na <- rep(NA_real_, nrow(out))
    inner <- study_path_names(x, p$domain, p$cohort, "internal")
    full <- study_path_names(x, p$domain, p$cohort, "external")
    out$theta_ref <- out$se_ref <- na
    if (length(inner$names) > 0) {
      conv <- as.data.frame(study_convert_path(table, links[inner$names]))
      at <- match(do.call(paste, tab[keys]), do.call(paste, conv[keys]))
      out$theta_ref <- conv$theta[at]
      out$se_ref <- conv$se[at]
    } else if (p$cohort == ref) {
      out$theta_ref <- out$theta
      out$se_ref <- out$se
    }
    out$score <- out$score_se <- out$se_link <- out$se_total <- na
    if (full$final == "D") {
      conv <- as.data.frame(study_convert_path(table, links[full$names]))
      at <- match(do.call(paste, tab[keys]), do.call(paste, conv[keys]))
      out$score <- conv$theta[at]
      out$score_se <- conv$se[at]
      if ("se_link" %in% names(conv)) out$se_link <- conv$se_link[at]
      if ("se_total" %in% names(conv)) out$se_total <- conv$se_total[at]
    }
    cbind(out[c("domain", "cohort", keys, "theta", "se", "theta_ref", "se_ref", "score", "score_se", "se_link",
                "se_total")], tab[counts])
  })
  study_rbind(rows, NULL)
}

# ---- as.data.frame(x, what = "vertical")：垂直量尺的摘要 --------------------------------------------------------

# kitsui_verticals()：每個領域三個版本（stage）：none（各世代留在自己校準的量尺上）、internal（內部連結後，參照
# 世代的量尺）、external（再經過 D 連結）。點是各世代 × 波次的中位數、P25、P75（kits_vertical()）：
#   這份資料的點（source "this"）：newdata 的分數；round 是 newdata 是哪一輪的資料（和 sources 的 md5 相同時），
#     不是哪一輪的資料時 NA
#   之前的點（source "earlier"）：wave_summary（每一輪校準時存下的摘要），照現在的連結換算；這份資料也有的
#     量尺 × 世代 × 波次用這份資料的點
# 沒給 newdata 時全部的點都是之前的點。換不到 internal、external 的量尺時那個版本沒有列（kitsUI 也不畫）。
# 這份資料一個領域只有一個量尺、也沒有之前的點時只有 none
study_query_vertical <- function(x, newdata = NULL, bank = NULL) {
  if (is.null(newdata)) {
    parts <- list()
    persons <- NULL
    label <- NA_character_
    domains <- unique(x$wave_summary$domain)
  } else {
    sp <- study_score_parts(x, newdata, bank)
    parts <- sp$parts
    persons <- sp$persons
    label <- sp$round
    domains <- unique(map_chr(parts, "domain"))
  }
  links <- study_link_objects(x)
  out <- map(domains, \(dm) {
    mine <- Filter(\(p) p$domain == dm, parts)
    raw <- stats::setNames(map(mine, \(p) study_own_scores(p, persons)), map_chr(mine, "label"))
    attr(raw, "cohorts") <- map_chr(mine, "cohort")
    earlier <- study_vertical_earlier(x, dm, label)
    if (length(raw) == 0 && nrow(earlier) == 0) {
      return(NULL)
    }
    if (length(raw) > 0) {
      now <- list_rbind(unname(imap(raw, \(s, sc) study_summary_rows(s, sc))))
      earlier <- earlier[!paste(earlier$scale, earlier$cohort, earlier$wave_m) %in% paste(now$scale, now$cohort, now$wave_m), ,
                         drop = FALSE]
    }
    stages <- list(none = study_vertical_raw(raw, earlier, label))
    if (length(raw) >= 2 || nrow(earlier) > 0) {
      stages$internal <- study_vertical_linked(x, raw, earlier, links, "internal", label, dm)
      stages$external <- study_vertical_linked(x, raw, earlier, links, "external", label, dm)
    }
    list_rbind(unname(imap(compact(stages), \(t, st) {
      data.frame(domain = dm, stage = st, scale = attr(t, "target"), t)
    })))
  })
  study_rbind(out, data.frame(domain = character(), stage = character(), scale = character(), cohort = character(),
                              wave_m = double(), n = integer(), median = double(), P25 = double(), P75 = double(),
                              age_med = double(), source = character(), round = character()))
}

# newdata 是哪一輪的資料：md5 和 sources 的哪一輪相同（最後一個）；都不同時 NA
study_data_round <- function(x, data) {
  md5 <- study_cached("md5", study_key(data), \() hash_of(as.data.frame(data)))
  hit <- x$sources$round[x$sources$md5 == md5]
  if (length(hit) == 0) NA_character_ else utils::tail(hit, 1)
}

# kitsui_vertical_earlier()：之前的摘要（這個領域、不是 label 這一輪的列）；同一個量尺 × 世代 × 波次只留最新的一輪。
# 欄：scale（題庫的量尺名稱）、cohort（資料的世代）、wave_m、n、p25、p50、p75、age_med、round
study_vertical_earlier <- function(x, domain, label) {
  ws <- x$wave_summary
  ws <- ws[ws$domain == domain & !ws$round %in% label, , drop = FALSE]
  order <- coalesce(match(ws$round, x$rounds$round), 0L)
  ws <- ws[order(order), , drop = FALSE]
  ws <- data.frame(scale = study_scale_label(ws$domain, ws$cohort), bank_cohort = ws$cohort, cohort = ws$data_cohort,
                   wave_m = ws$wave_m,
                   n = ws$n, p25 = ws$p25, p50 = ws$p50, p75 = ws$p75, age_med = ws$age_med, round = ws$round)
  slice_tail_by(ws, c("scale", "cohort", "wave_m"))
}

# kitsui_wave_summary()：這份資料的分數的摘要（只用來找出之前的點裡哪些被這份資料取代）
study_summary_rows <- function(s, scale) {
  d <- as.data.frame(s)
  d <- d[is.finite(d$theta) & !is.na(d$wave_m), , drop = FALSE]
  unique(data.frame(scale = rep(scale, nrow(d)), cohort = as.character(d$cohort), wave_m = d$wave_m))
}

# kitsui_vertical_series()：未連結的圖裡，借另一世代題庫的波次另成一條線，例如 "M03 (lan M36 bank)"
study_vertical_series <- function(cohort, bank_cohort, scale) {
  if (length(cohort) == 0) {
    return(as.character(cohort))
  }
  ifelse(bank_cohort == cohort, cohort, paste0(cohort, " (", scale, " bank)"))
}

# kitsui_vertical_raw()：未連結。各量尺的分數去掉量尺的標記疊起來（kits_vertical() 照樣算各波次的中位數）；
# 之前的點也留在各自校準的量尺上
study_vertical_raw <- function(raw, earlier, label) {
  v <- NULL
  if (length(raw) > 0) {
    cohorts <- attr(raw, "cohorts")
    s <- bind_rows(map(seq_along(raw), \(i) {
      d <- as.data.frame(raw[[i]])
      d$cohort <- study_vertical_series(as.character(d$cohort), cohorts[i], names(raw)[i])
      d
    }))
    attr(s, "scale") <- NULL
    v <- study_kits_vertical(s)
  }
  earlier$cohort <- study_vertical_series(earlier$cohort, earlier$bank_cohort, earlier$scale)
  structure(study_vertical_table(v, earlier, label), target = NA_character_)
}

# kitsui_vertical_linked()：內部連結後（參照世代的量尺）或外部連結後（D）。有量尺換不到時 NULL
study_vertical_linked <- function(x, raw, earlier, links, stage, label, domain) {
  target <- if (stage == "internal") study_scale_label(domain, x$design$reference) else "D"
  cohorts <- attr(raw, "cohorts")
  converted <- map(seq_along(raw), \(i) {
    p <- study_path_names(x, domain, cohorts[i], stage)
    study_convert_path(raw[[i]], links[p$names])
  })
  before <- study_summary_convert(x, domain, earlier, links, stage)
  ends <- c(map_chr(converted, \(s) attr(s, "scale")), attr(before, "ends"))
  if (any(ends != target)) {
    return(NULL)
  }
  v <- if (length(converted) > 0) study_kits_vertical(do.call(rbind, unname(converted)))
  structure(study_vertical_table(v, before, label), target = target)
}

# kitsui_summary_convert()：摘要的 P25、中位數、P75 照現在的連結換算（和 kits_convert() 同一個計算）；
# attr(, "ends") 是各列換到的量尺
study_summary_convert <- function(x, domain, ws, links, stage) {
  if (nrow(ws) == 0) {
    return(structure(ws, ends = character()))
  }
  parts <- map(split(ws, ws$scale), \(p) {
    s <- p$scale[1]
    path <- study_path_names(x, domain, p$bank_cohort[1], stage)
    y <- study_convert_path(structure(c(p$p25, p$p50, p$p75), scale = s), links[path$names])
    q <- matrix(as.vector(y), ncol = 3)
    p$p25 <- pmin(q[, 1], q[, 3])
    p$p50 <- q[, 2]
    p$p75 <- pmax(q[, 1], q[, 3])
    p$end <- if (is.null(attr(y, "scale"))) s else attr(y, "scale")
    p
  })
  out <- bind_rows(unname(parts))
  structure(out[setdiff(names(out), "end")], ends = out$end)
}

# kitsui_vertical_table()：這份資料的點（kits_vertical() 的表）和之前的點，依世代、波次排好
study_vertical_table <- function(v, earlier, label) {
  now <- if (!is.null(v)) {
    t <- as.data.frame(v)
    data.frame(cohort = as.character(t$cohort), wave_m = t$wave_m, n = as.integer(t$n), median = t$median, P25 = t$P25,
               P75 = t$P75, age_med = if ("age_med" %in% names(t)) t$age_med else NA_real_, source = "this",
               round = label)
  }
  before <- data.frame(cohort = as.character(earlier$cohort), wave_m = earlier$wave_m, n = as.integer(earlier$n),
                       median = earlier$p50, P25 = earlier$p25, P75 = earlier$p75,
                       age_med = as.numeric(earlier$age_med), source = rep("earlier", nrow(earlier)),
                       round = as.character(earlier$round))
  out <- rbind(now, before)
  out <- out[order(out$cohort, out$wave_m, out$source == "this", method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# kitsui_kits_vertical()：kits_vertical()；同一個世代 × 波次只有 1 人時 kits_vertical() 的診斷會停下來
# （"missing value where TRUE/FALSE needed"），這時拿掉只有 1 人（或沒有有限值）的世代 × 波次再算一次
study_kits_vertical <- function(s) {
  tryCatch(kits_vertical(s), error = \(e) {
    if (!grepl("missing value where TRUE/FALSE needed", conditionMessage(e), fixed = TRUE)) stop(e)
    d <- as.data.frame(s)
    ok <- is.finite(d$theta) & !is.na(d$wave_m)
    cohort <- if ("cohort" %in% names(d)) as.character(d$cohort) else rep(NA_character_, nrow(d))
    key <- paste(cohort, d$wave_m)
    n <- tapply(ok, key, sum)
    few <- names(n)[n < 2]
    if (length(few) == 0) stop(e)
    part <- s[!key %in% few, , drop = FALSE]
    for (a in setdiff(names(attributes(s)), c("names", "row.names", "class"))) attr(part, a) <- attr(s, a)
    kits_vertical(part)
  })
}

# ---- autoplot(x, what = "vertical")：垂直量尺的圖 ------------------------------------------------------------------

#' Plot a study: the vertical scale
#'
#' `autoplot()` of the container [kits()] draws `as.data.frame(x, what = "vertical", newdata = )`
#' with ggplot2: the median of each cohort at each wave (bars from P25 to P75), one column per domain
#' and one row per stage (`"none"`, each cohort on its own scale; `"internal"`, on the reference
#' cohort's scale; `"external"`, on D). Each row has its own y range. Filled points are from
#' `newdata`, open points from earlier rounds.
#'
#' @param object A study ([kits()]).
#' @param what What to draw; only `"vertical"` for now.
#' @param newdata Optional responses, as in `as.data.frame(x, what = "vertical", newdata = )`.
#' @param stage Which stages to draw (`"none"`, `"internal"`, `"external"`); by default every
#'   stage in the table.
#' @param bank Optional manual choice of banks for `newdata`, as in `update(x, data = , bank = )`.
#' @param ... Not used.
#' @return A ggplot.
#' @seealso [as.data.frame.kits()] for the data of the plot.
#' @exportS3Method ggplot2::autoplot
autoplot.kits <- function(object, what = "vertical", newdata = NULL, stage = NULL, bank = NULL, ...) {
  need_ggplot()
  no_extra_args(..., fun = "autoplot.kits")
  match_option(what, "vertical", "what")
  d <- as.data.frame(object, what = "vertical", newdata = newdata, bank = bank)
  if (!is.null(stage)) {
    stage <- match_option(stage, c("none", "internal", "external"), "stage")
    d <- d[d$stage %in% stage, , drop = FALSE]
  }
  abort_if(nrow(d) == 0, "No vertical-scale rows to draw (no newdata, no earlier rounds, or no rows in `stage`).")
  draw_study_vertical(study_vertical_plot_data(d, object$design$reference))
}

# 三個階段的列標題：各自的量尺、參照世代的量尺、D
study_stage_labels <- function(reference) {
  c(none = "Own scale (each cohort)", internal = paste0("Reference cohort scale (", reference, ")"),
    external = "D scale")
}

# 點的圖例：這份資料（newdata）、之前的回合（wave_summary）
STUDY_SOURCE_LABELS <- c(this = "This data (newdata)", earlier = "Earlier rounds")

# 容器的垂直量尺的圖的資料：x（實際月齡的中位數；沒有時用波次）、row（階段，一列一個）、
# col（領域，一欄一個）、source（this、earlier）、group（一格裡一個世代、一個量尺一條線）
study_vertical_plot_data <- function(d, reference) {
  d <- as.data.frame(d)
  d$x <- ifelse(is.finite(d$age_med), d$age_med, d$wave_m)
  stages <- c("none", "internal", "external")
  d <- d[order(match(d$stage, stages)), , drop = FALSE]
  labels <- study_stage_labels(reference)
  d$row <- factor(labels[d$stage], levels = labels[stages[stages %in% d$stage]])
  domains <- unique(d$domain)
  d$col <- factor(domain_label(d$domain), levels = unique(domain_label(domains)))
  d$cohort <- factor(d$cohort, levels = unique(d$cohort))
  d$source <- factor(d$source, levels = c("this", "earlier"))
  d$group <- paste(d$stage, d$domain, d$cohort, d$scale)
  d
}

# 一列一個階段、一欄一個領域（facet_grid）；每一列的 y 軸各自的範圍（階段的量尺不同）
draw_study_vertical <- function(d) {
  force(d)
  cohorts <- levels(d$cohort)
  ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$median, colour = .data$cohort, group = .data$group)) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$P25, ymax = .data$P75), width = 0, na.rm = TRUE) +
    ggplot2::geom_line(linewidth = LW$main, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(shape = .data$source), size = 2.5, fill = "#FFFFFF", na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = stats::setNames(cycle_cols(length(cohorts)), cohorts), name = "Cohort") +
    ggplot2::scale_shape_manual(values = c(this = 16, earlier = 21), labels = STUDY_SOURCE_LABELS, name = NULL,
                                drop = TRUE) +
    ggplot2::scale_x_continuous(breaks = AGE_TICKS) +
    ggplot2::facet_grid(row ~ col, scales = "free_y") +
    ggplot2::labs(x = LAB$age, y = LAB$median_iqr_plain, title = LAB$title_vertical_median)
}
