# kitsUI 的計分、題目表、原始分對照表、通過步函數（逐字複製，只給 test-study-query.R 比數字用）：kitsUI 0.9.9
# （commit 670a2da）的 R/pipeline_data.R 9-19、247-250，R/pipeline_score.R 12-76、91-116、333-369、413-459、483-563、
# 644-678、693-718，R/pipeline_link.R 345-356。唯一的改動：kits_item_table()、kits_subj_table() 在 kits 1.0 是內部函數，
# 所以 kits:: 改成 kits:::。放進 kitsui_env()（helper-kitsui-link.R）的同一個環境，連結的函數在那裡。
kitsui_query_env <- function() {
  env <- kitsui_env()
  local(envir = env, {
# 之前的固定檔沒有 WaveUnit：當成月（KIT 的 wave_m 是施測月齡）。
# 借題庫的規則（比對同一個月齡）與 age50 只在單位是月時用
# 原文：月（施測月齡） | 年 | 波次序號
KITSUI_WAVE_UNITS <- c("\u6708\uff08\u65bd\u6e2c\u6708\u9f61\uff09" = "months", "\u5e74" = "years", "\u6ce2\u6b21\u5e8f\u865f" = "waves")
kitsui_wave_unit <- function(fixed) {
  u <- fixed$version$wave_unit
  if (length(u) != 1 || is.na(u) || !u %in% KITSUI_WAVE_UNITS) "months" else u
}
kitsui_persons <- function(df) {
  cols <- intersect(c("visit_id", "subj_id", "wave_m", "age_m", "sex", "cohort"), names(df))
  dplyr::distinct(df, dplyr::pick(dplyr::all_of(cols)))
}
kitsui_own <- function(round, scale, persons) {
  if (exists("kitsui_own_scores", mode = "function")) {
    return(kitsui_own_scores(round, scale, persons))
  }
  kits::kits_subj(round$data[[scale]], round$items[[scale]], persons = persons)
}
kitsui_score_own <- function(round, persons, progress = NULL, scales = names(round$items)) {
  n <- length(scales)
  purrr::map(seq_len(n), \(i) {
    if (!is.null(progress)) progress(i, n, scales[i])
    kitsui_own(round, scales[i], persons)
  }) |>
    purrr::set_names(scales)
}
kitsui_path_links <- function(fixed, links, scale, stage = "external") {
  path <- kitsui_link_path(fixed, scale)
  if (stage == "internal") path <- setdiff(path, "D")
  unname(links[path])
}
# 依序換算（沒有連結時原樣）
kitsui_convert_path <- function(x, path) {
  if (length(path) == 0) x else do.call(kits::kits_convert, c(list(x), path))
}
kitsui_score <- function(round, df, fixed = round$fixed, links = NULL, persons = NULL,
                         progress = NULL, round_label = utils::tail(fixed$version$rounds, 1)) {
  persons <- persons %||% kitsui_persons(df)
  own <- kitsui_score_own(round, persons, progress)
  kitsui_score_convert(own, fixed, links, round_label)
}
kitsui_score_convert <- function(own, fixed, links = NULL, round_label = NULL) {
  links <- links %||% kitsui_links(fixed)
  subj <- purrr::imap(own, \(x, s) kitsui_convert_path(x, kitsui_path_links(fixed, links, s)))
  # 外部連結不適用（參照世代沒有錨題）：最後的分數在參照世代的量尺上（ref_score），沒有 d_score
  ref <- kitsui_ref_final(fixed)
  list(scores = kitsui_score_rows(subj, round_label, own, ref), subj = subj, own = own)
}
kitsui_score_rows <- function(subj, round_label = NULL, own = NULL, ref = NULL) {
  own <- own %||% subj
  last <- if (is.null(ref)) c("d_score", "d_score_se") else c("ref_score", "ref_score_se")
  cols <- c("visit_id", "subj_id", "cohort", "wave_m", "age_m", "sex", "domain", "round", "bank",
            "scale", "raw", "ability", "ability_se", last, "se_link", "se_total")
  label <- if (length(round_label) == 0) NA_character_ else round_label
  purrr::imap(subj, \(x, s) {
    base <- tibble::as_tibble(own[[s]])
    conv <- tibble::as_tibble(x)
    to <- attr(x, "scale")
    # 最後的量尺：D，或（外部連結不適用時）參照世代的量尺
    on_d <- if (is.null(ref)) identical(to, "D") else identical(scale_cohort(to), ref)
    base |>
      dplyr::mutate(
        domain = scale_domain(s), round = label, bank = s, scale = to,
        ability = .data$theta, ability_se = .data$se,
        d_score = if (on_d) conv$theta else NA_real_, d_score_se = if (on_d) conv$se else NA_real_,
        se_link = if (on_d && "se_link" %in% names(conv)) conv$se_link else NA_real_,
        se_total = if (on_d && "se_total" %in% names(conv)) conv$se_total else NA_real_
      ) |>
      dplyr::rename(dplyr::all_of(stats::setNames(c("d_score", "d_score_se"), last))) |>
      dplyr::select(dplyr::any_of(cols))
  }) |>
    unname() |>
    purrr::list_rbind()
}
kitsui_item_table <- function(round, df, fixed, scale, links = NULL, persons = NULL,
                              steps = NULL) {
  item <- round$items[[scale]]
  # 原文：這一回合沒有  |  的校準結果。
  if (is.null(item)) kitDesign::kit_abort("\u9019\u4e00\u56de\u5408\u6c92\u6709 ", scale, " \u7684\u6821\u6e96\u7d50\u679c\u3002")
  links <- links %||% kitsui_links(fixed, kitsui_link_path(fixed, scale))
  persons <- persons %||% kitsui_persons(df)
  steps <- steps %||% kitsui_steps_vec(fixed$pass_steps)
  step <- kitsui_item_step_arg(item, steps, fixed$versions)
  # age50（通過年齡）只在波次的單位是月時算
  ages <- if (kitsui_wave_unit(fixed) == "months") {
    kitsui_item_ages(round$data[[scale]], persons, kitsui_round_cohorts(round, scale))
  }
  tab <- kits:::kits_item_table(item, data = ages, step = step)
  attr(tab, "thresholds") <- kitsui_item_thresholds(item, fixed, links, scale, step)
  tab
}
kitsui_item_thresholds <- function(item, fixed, links, scale, step = 1) {
  first <- function(path, name) {
    tab <- kits:::kits_item_table(kitsui_convert_path(item, path), step = step)
    stats::setNames(tibble::tibble(item_id = tab$item_id, threshold = tab$D), c("item_id", name))
  }
  inner <- kitsui_path_links(fixed, links, scale, "internal")
  full <- kitsui_path_links(fixed, links, scale)
  parts <- list(
    if (length(inner) > 0) first(inner, "ability_linked_threshold"),
    if ("D" %in% kitsui_link_path(fixed, scale)) first(full, "d_threshold")
  ) |>
    purrr::compact()
  if (length(parts) == 0) return(NULL)
  purrr::reduce(parts, dplyr::full_join, by = "item_id")
}
kitsui_steps_vec <- function(tab) {
  if (NROW(tab) == 0) return(stats::setNames(integer(), character()))
  tab <- dplyr::slice_tail(tibble::as_tibble(tab), n = 1, by = "item_id")
  stats::setNames(as.integer(tab$step), as.character(tab$item_id))
}
kitsui_base_ids <- function(ids, versions) {
  if (NROW(versions) == 0) return(ids)
  dplyr::coalesce(versions$item_id[match(ids, versions$current_id)], ids)
}
kitsui_round_item_steps <- function(items, versions = NULL) {
  none <- tibble::tibble(scale = character(), current_id = character(), item_id = character(),
                         top = integer())
  out <- purrr::imap(items, \(item, s) {
    co <- stats::coef(item)
    top <- tapply(co$item_score, as.character(co$item_id), max)
    tibble::tibble(scale = s, current_id = names(top), top = as.integer(top))
  }) |>
    purrr::list_rbind()
  if (NROW(out) == 0) return(none)
  out |>
    dplyr::mutate(item_id = kitsui_base_ids(.data$current_id, versions), .after = "current_id")
}
kitsui_item_step_arg <- function(item, steps, versions = NULL) {
  if (length(steps) == 0) return(1)
  co <- stats::coef(item)
  ids <- unique(as.character(co$item_id))
  st <- unname(steps[kitsui_base_ids(ids, versions)])
  has <- purrr::map2_lgl(ids, st, \(i, s) !is.na(s) && any(co$item_id == i & co$item_score == s))
  ok <- has & st != 1
  if (!any(ok)) return(1)
  stats::setNames(as.integer(st[ok]), ids[ok])
}
kitsui_steps_check <- function(tab, known) {
  fail <- \(...) list(steps = NULL, errors = c(...), warnings = character())
  miss <- setdiff(c("item_id", "step"), names(tab))
  if (length(miss) > 0) {
    # 原文：檔案要有 item_id 與 step 兩欄。這個檔案缺少：
    return(fail(paste0("\u6a94\u6848\u8981\u6709 item_id \u8207 step \u5169\u6b04\u3002\u9019\u500b\u6a94\u6848\u7f3a\u5c11\uff1a",
                       # 原文：、 | 。
                       paste(miss, collapse = "\u3001"), "\u3002")))
  }
  id <- trimws(as.character(tab$item_id))
  raw <- trimws(as.character(tab$step))
  keep <- !is.na(id) & nzchar(id)
  id <- id[keep]
  raw <- raw[keep]
  # 原文：檔案裡沒有任何一題。
  if (length(id) == 0) return(fail("\u6a94\u6848\u88e1\u6c92\u6709\u4efb\u4f55\u4e00\u984c\u3002"))
  id <- dplyr::coalesce(known$item_id[match(id, known$current_id)], id)
  num <- suppressWarnings(as.numeric(raw))
  bad <- is.na(num) | num < 1 | num != round(num)
  # 原文：空白
  shown <- ifelse(is.na(raw) | raw == "", "\u7a7a\u767d", raw)
  errors <- c(
    if (any(bad)) {
      # 原文：step 要是 1 以上的整數。這幾題不是：
      paste0("step \u8981\u662f 1 \u4ee5\u4e0a\u7684\u6574\u6578\u3002\u9019\u5e7e\u984c\u4e0d\u662f\uff1a",
             # 原文：（ | ） | 。
             kitsui_some(paste0(id[bad], "\uff08", shown[bad], "\uff09")), "\u3002")
    },
    kitsui_steps_twice(id[!bad], num[!bad])
  )
  ok <- tibble::tibble(item_id = id[!bad], step = as.integer(num[!bad])) |>
    dplyr::distinct()
  tops <- dplyr::summarise(known, top = min(.data$top), .by = "item_id")
  over <- dplyr::inner_join(ok, tops, by = "item_id") |>
    dplyr::filter(.data$step > .data$top)
  if (nrow(over) > 0) {
    errors <- c(errors, paste0(
      # 原文：這幾題在校準裡沒有這麼高的分數：
      "\u9019\u5e7e\u984c\u5728\u6821\u6e96\u88e1\u6c92\u6709\u9019\u9ebc\u9ad8\u7684\u5206\u6578\uff1a",
      # 原文：%s（設定 %d，最高 %d 分） | 。
      kitsui_some(sprintf("%s\uff08\u8a2d\u5b9a %d\uff0c\u6700\u9ad8 %d \u5206\uff09", over$item_id, over$step, over$top)), "\u3002"
    ))
  }
  if (length(errors) > 0) return(fail(errors))
  unknown <- setdiff(ok$item_id, known$item_id)
  warnings <- if (length(unknown) > 0) {
    # 原文：這一回合的校準裡沒有這幾題： | 。
    c(paste0("\u9019\u4e00\u56de\u5408\u7684\u6821\u6e96\u88e1\u6c92\u6709\u9019\u5e7e\u984c\uff1a", kitsui_some(unknown), "\u3002"),
      # 原文：這些設定照樣存進固定檔，之後的回合用得到。
      "\u9019\u4e9b\u8a2d\u5b9a\u7167\u6a23\u5b58\u9032\u56fa\u5b9a\u6a94\uff0c\u4e4b\u5f8c\u7684\u56de\u5408\u7528\u5f97\u5230\u3002",
      # 原文：如果是打錯了，請改好再上傳。
      "\u5982\u679c\u662f\u6253\u932f\u4e86\uff0c\u8acb\u6539\u597d\u518d\u4e0a\u50b3\u3002")
  }
  list(steps = stats::setNames(ok$step, ok$item_id), errors = character(),
       warnings = warnings %||% character())
}
# 同一題列了兩次以上而 step 不一樣
kitsui_steps_twice <- function(id, step) {
  n <- tapply(step, id, \(x) length(unique(x)))
  twice <- names(n)[n > 1]
  if (length(twice) == 0) return(NULL)
  # 原文：同一題列了兩次以上，step 不一樣： | 。每一題只列一次。
  paste0("\u540c\u4e00\u984c\u5217\u4e86\u5169\u6b21\u4ee5\u4e0a\uff0cstep \u4e0d\u4e00\u6a23\uff1a", kitsui_some(twice), "\u3002\u6bcf\u4e00\u984c\u53ea\u5217\u4e00\u6b21\u3002")
}
# 列出前幾個，太多時加「等 n 題」
kitsui_some <- function(x, n = 10) {
  # 原文： 等  |  題
  more <- if (length(x) > n) paste0(" \u7b49 ", length(x), " \u984c")
  # 原文：、
  paste0(paste(utils::head(x, n), collapse = "\u3001"), more)
}
kitsui_steps_merge <- function(steps, new) {
  steps[names(new)] <- new
  steps <- steps[steps != 1]
  stats::setNames(as.integer(steps), names(steps) %||% character())
}
kitsui_fixed_pass_steps <- function(fixed, steps, round_label) {
  old <- fixed$pass_steps %||% kitsui_fixed_empty()$pass_steps
  old <- dplyr::slice_tail(old, n = 1, by = "item_id")
  ids <- union(old$item_id, names(steps))
  now <- dplyr::coalesce(unname(steps[ids]), 1L)
  at <- match(ids, old$item_id)
  same <- !is.na(at) & dplyr::coalesce(old$step[at] == now, FALSE)
  if (all(same) && length(ids) == nrow(fixed$pass_steps %||% old)) return(fixed)
  keep <- !is.na(at) | now != 1
  fixed$pass_steps <- tibble::tibble(
    item_id = ids, step = as.integer(now),
    round = ifelse(same, old$round[at], round_label %||% NA_character_)
  )[keep, ]
  fixed
}
kitsui_round_cohorts <- function(round, scale) {
  plan <- round$plan
  if (is.null(plan) || !scale %in% plan$scale) return(scale_cohort(scale))
  unique(scale_cohort(plan$data_scale[plan$scale == scale]))
}
# 作答矩陣加上每個列次的 visit_id、age_m、wave_m（kits_item_table(data = ) 的寬格式）；
# 沒有 age_m 時是 NULL。兩個世代的 visit_id 可能重複，所以只看這個量尺的資料的世代。
# persons 是 kitsui_persons(df)
kitsui_item_ages <- function(X, persons, cohorts) {
  if (!all(c("age_m", "wave_m") %in% names(persons))) return(NULL)
  if ("cohort" %in% names(persons)) {
    persons <- dplyr::filter(persons, .data$cohort %in% cohorts)
  }
  ages <- persons[match(rownames(X), persons$visit_id), c("visit_id", "age_m", "wave_m")]
  cbind(as.data.frame(ages), X)
}
kitsui_raw_table <- function(own, path = list(), internal = list()) {
  keys <- c("wave_m", "n_items", "raw")
  counts <- c("n", "pct", "cum_pct", "wave_n", "form_pct")
  table <- kits:::kits_subj_table(own)
  # ability：校準的量尺上（和分數表的 ability 相同，各世代分開估計）
  out <- as.data.frame(table) |>
    dplyr::select(dplyr::all_of(c(keys, "theta", "se", counts))) |>
    dplyr::rename(ability = "theta", ability_se = "se")
  # ability_linked：經過內部連結（換到參照世代的量尺）
  if (length(internal) > 0) {
    inner <- as.data.frame(kitsui_convert_path(table, internal)) |>
      dplyr::select(dplyr::all_of(c(keys, "theta", "se"))) |>
      dplyr::rename(ability_linked = "theta", ability_linked_se = "se")
    out <- dplyr::left_join(out, inner, by = keys)
  }
  conv <- kitsui_convert_path(table, path)
  if (identical(attr(conv, "scale"), "D")) {
    # d_score：再經過外部連結換到 D
    d <- as.data.frame(conv) |>
      dplyr::select(dplyr::all_of(c(keys, "theta", "se")),
                    dplyr::any_of(c("se_link", "se_total"))) |>
      dplyr::rename(d_score = "theta", d_score_se = "se")
    out <- dplyr::left_join(out, d, by = keys)
  }
  dplyr::relocate(out, dplyr::all_of(counts), .after = dplyr::last_col())
}
kitsui_d_applicable <- function(fixed, anchors = kitsui_anchor_counts(fixed),
                                domains = unique(kits::kits_anchors()$domain)) {
  if ("D" %in% kitsui_link_names(fixed)) return(TRUE)
  if (nrow(anchors) == 0 || sum(anchors$n_anchors) > 0) return(TRUE)
  any(scale_domain(anchors$scale) %in% domains)
}
kitsui_ref_final <- function(fixed) {
  if (kitsui_d_applicable(fixed)) NULL else fixed$version$reference
}
  })
  env
}
