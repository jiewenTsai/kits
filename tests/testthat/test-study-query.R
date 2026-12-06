# 容器第 4 階段：update(x, steps = )、predict(x, newdata)、as.data.frame(x, what = "items" | "raw_table" |
# "vertical" | "plan")。這裡和 kitsUI 的函數（helper-kitsui-query.R，逐字複製）比第一輪（兩個世代、內部連結、D 連結）；
# 四輪（借題庫、新版本、通過步）和 kitsUI 的標準答案逐一比對在 kits-work 的 scratch 比對程式（check-query.R）。

# lan：M03 和 M36；motor：只有 M03（D 連結要兩個領域的錨題才夠 3 個）
query_data <- function(m03 = c(3, 6, 12), m36 = c(36, 48)) {
  d <- rbind(as.data.frame(kitm03$responses), as.data.frame(kitm36$responses))
  d <- d[(d$cohort == "M03" & d$wave_m %in% m03) | (d$domain == "lan" & d$cohort == "M36" & d$wave_m %in% m36), ]
  rownames(d) <- NULL
  d
}

query_cache <- new.env()
# 第一輪：lan、motor M03（3、6、12 月）、lan M36（36、48 月）自由校準，再做內部連結和 D 連結（n_boot = 50，快一點）
query_study <- function() {
  if (is.null(query_cache$st)) {
    st <- kits(settings = list(link = list(n_boot = 50L)))
    st <- suppressMessages(update(st, data = query_data(), label = "R1"))
    query_cache$st <- suppressMessages(update(st, anchors = gsed_anchors[gsed_anchors$key == "gsed2406", ]))
  }
  query_cache$st
}

# kitsUI 的固定檔和這一輪（只放計分、題目表用到的部分）：題庫、連結（kitsUI 自己做，和容器的連結相同，
# test-study-link.R）、通過步；這一輪的 kits_item 是同一個作答矩陣的自由校準（就是容器的題庫）
query_kitsui <- function(st, steps = NULL) {
  ui <- kitsui_query_env()
  b <- st$bank
  fixed <- list(
    bank = tibble::tibble(scale = ui$scale_key(b$domain, b$cohort), item_id = b$item_id, item_score = b$item_score,
                          beta = b$beta, beta_se = b$beta_se, round = b$round),
    version = list(reference = "M03", rounds = "R1", scales = c("lan M03", "motor M03", "lan M36"),
                   wave_unit = "months"),
    versions = tibble::tibble(scale = character(), item_id = character(), current_id = character(),
                              cohort = character()),
    pass_steps = tibble::tibble(item_id = character(), step = integer(), round = character()),
    links = NULL, checks = NULL
  )
  fixed <- ui$kitsui_link_internal(fixed, "lan", "M36", n_boot = 50, seed = 1)$fixed
  fixed <- ui$kitsui_link_D(fixed, n_boot = 50, seed = 1)$fixed
  if (!is.null(steps)) fixed <- ui$kitsui_fixed_pass_steps(fixed, steps, "R1")
  sp <- study_score_parts(st, query_data())
  X <- stats::setNames(map(sp$parts, "X"), map_chr(sp$parts, "label"))
  items <- map(names(X), \(s) suppressMessages(kits_item(X[[s]], scale = s)))
  round <- list(items = stats::setNames(items, names(X)), data = X, plan = NULL)
  list(ui = ui, fixed = fixed, round = round, links = ui$kitsui_links(fixed))
}

test_that("the bank scores the round as the round's own calibration did", {
  st <- query_study()
  sp <- study_score_parts(st, query_data())
  for (p in sp$parts) {
    item <- suppressMessages(kits_item(p$X, scale = p$label))
    cf <- as.data.frame(coef(item))
    b <- st$bank[st$bank$domain == p$domain & st$bank$cohort == p$cohort, ]
    expect_identical(b$beta[match(paste(cf$item_id, cf$item_score), paste(b$item_id, b$item_score))], cf$beta)
    own <- as.data.frame(study_own_scores(p, sp$persons))
    ref <- as.data.frame(kits_subj(p$X, item, persons = sp$persons))
    expect_identical(own$theta, ref$theta)
    expect_identical(own$se, ref$se)
  }
})

test_that("predict() equals kitsUI's score table, number for number", {
  st <- query_study()
  k <- query_kitsui(st)
  d <- query_data()
  ui_sc <- suppressMessages(k$ui$kitsui_score(k$round, d, k$fixed, k$links, round_label = "R1"))$scores
  sc <- predict(st, d)
  expect_identical(names(sc), c("visit_id", "subj_id", "cohort", "wave_m", "age_m", "sex", "domain", "bank_cohort",
                                "scale", "raw", "theta", "se", "score", "score_se", "se_link", "se_total"))
  expect_identical(sc$visit_id, ui_sc$visit_id)
  expect_identical(paste(sc$domain, sc$bank_cohort), ui_sc$bank)
  expect_identical(sc$scale, ui_sc$scale)
  expect_identical(sc$raw, ui_sc$raw)
  expect_identical(sc$theta, ui_sc$ability)
  expect_identical(sc$se, ui_sc$ability_se)
  expect_identical(sc$score, ui_sc$d_score)
  expect_identical(sc$score_se, ui_sc$d_score_se)
  expect_identical(sc$se_link, ui_sc$se_link)
  expect_identical(sc$se_total, ui_sc$se_total)
  expect_identical(unique(sc$scale), "D")
  expect_true(all(sc$se_link > 0))
})

test_that("predict() can stop at the reference scale or the bank, and drop the linking error", {
  st <- query_study()
  d <- query_data()
  full <- predict(st, d)
  bank <- predict(st, d, to = "bank")
  expect_identical(bank$score, full$theta)
  expect_identical(unique(bank$scale), c("lan M03", "motor M03", "lan M36"))
  expect_true(all(is.na(bank$se_link)))
  ref <- predict(st, d, to = "reference")
  expect_identical(unique(ref$scale), c("lan M03", "motor M03"))
  m03 <- ref$cohort == "M03"
  expect_identical(ref$score[m03], ref$theta[m03])              # 參照世代自己：不換算
  link <- study_link_objects(st, "lan M36")[[1]]
  expect_identical(ref$score[!m03], link$intercept + link$slope * ref$theta[!m03])
  expect_true(all(is.na(ref$se_link[m03])) && all(ref$se_link[!m03] > 0))
  no_se <- predict(update(st, settings = list(score = list(se_link = FALSE))), d)
  expect_identical(no_se$score, full$score)
  expect_true(all(is.na(no_se$se_link)) && all(is.na(no_se$se_total)))
  expect_error(predict(st, d, to = "Z"), class = "kits_error_input")
  expect_error(predict(st), "newdata", class = "kits_error_input")
  expect_error(predict(st, d, foo = 1), class = "kits_error_input")
})

test_that("predict() leaves out scales without a bank, and items not in the bank", {
  st <- query_study()
  d <- query_data()
  motor <- as.data.frame(kitm36$responses)
  motor <- motor[motor$domain == "motor" & motor$wave_m == 36, ]
  expect_message(sc <- predict(st, rbind(d, motor)), "No bank .* motor M36", class = "kits_message_data")
  expect_identical(sc, predict(st, d))
  extra <- d[d$item_id == d$item_id[1], ]
  extra$item_id <- "not_in_bank"
  expect_identical(predict(st, rbind(d, extra)), predict(st, d))
  expect_message(none <- predict(st, motor), "No bank")
  expect_identical(nrow(none), 0L)
  expect_identical(names(none)[1:3], c("visit_id", "domain", "bank_cohort"))
})

test_that("update(x, steps = ) keeps pass steps as kitsUI does", {
  st <- query_study()
  ui <- kitsui_query_env()
  fixed <- list(pass_steps = tibble::tibble(item_id = character(), step = integer(), round = character()))
  x <- update(st, steps = data.frame(item_id = c("lanc02", "lanb01"), step = c(2, 3)))
  f1 <- ui$kitsui_fixed_pass_steps(fixed, c(lanc02 = 2L, lanb01 = 3L), "R1")
  expect_identical(x$pass_steps, as.data.frame(f1$pass_steps))
  expect_identical(x$log$id[x$log$id == "pass_step"], c("pass_step", "pass_step"))
  expect_identical(x$log$item_id[x$log$id == "pass_step"], c("lanc02", "lanb01"))
  expect_identical(nrow(st$pass_steps), 0L)                       # 原物件不變
  # named vector；沒列的題不變；改回 1 的題留一列 step = 1
  x2 <- update(x, steps = c(lanb01 = 1))
  f2 <- ui$kitsui_fixed_pass_steps(f1, ui$kitsui_steps_merge(ui$kitsui_steps_vec(f1$pass_steps), c(lanb01 = 1L)), "R1")
  expect_identical(x2$pass_steps, as.data.frame(f2$pass_steps))
  expect_identical(x2$pass_steps$step, c(2L, 1L))
  # 沒有改：原樣回傳，沒有紀錄
  expect_identical(update(x, steps = c(lanc02 = 2)), x)
})

test_that("pass steps are checked as kitsUI checks them", {
  st <- query_study()
  ui <- kitsui_query_env()
  known <- study_known_steps(st)
  tab <- data.frame(item_id = c("lanc02", " lanb01 ", ""), step = c("2", "3", "9"))
  ours <- study_steps_check(tab, known)
  theirs <- ui$kitsui_steps_check(tibble::as_tibble(tab), tibble::as_tibble(known))
  expect_identical(ours, theirs$steps)
  bad <- data.frame(item_id = c("lanc02", "lanb01"), step = c("2.5", "0"))
  e <- expect_error(update(st, steps = bad), "whole numbers", class = "kits_error_input")
  expect_identical(e$items, c("lanc02", "lanb01"))
  expect_length(ui$kitsui_steps_check(tibble::as_tibble(bad), tibble::as_tibble(known))$errors, 1)
  expect_error(update(st, steps = data.frame(item_id = c("lanc02", "lanc02"), step = c(2, 3))), "two different")
  top <- max(st$bank$item_score[st$bank$item_id == "lanc02"])
  e <- expect_error(update(st, steps = stats::setNames(top + 1, "lanc02")), "no such high", class = "kits_error_items")
  expect_identical(e$items, "lanc02")
  over <- ui$kitsui_steps_check(tibble::tibble(item_id = "lanc02", step = as.character(top + 1)), tibble::as_tibble(known))
  expect_length(over$errors, 1)
  expect_warning(x <- update(st, steps = c(nope01 = 2)), "Not in the bank", class = "kits_warning_data")
  expect_identical(x$pass_steps$item_id, "nope01")
  expect_error(update(st, steps = 2), "named by item", class = "kits_error_input")
  expect_error(update(st, steps = data.frame(item = "a", step = 2)), "item_id and step", class = "kits_error_input")
  expect_error(update(kits(), steps = c(a = 2)), "no round yet", class = "kits_error_input")
  expect_error(update(st, steps = c(lanc02 = 2), foo = 1), class = "kits_error_input")
})

test_that("new versions take the pass step of their original item", {
  st <- query_study()
  # 假的新版本：lanc02 在 lan M36 有一個新版本 lanc02_rX（題庫裡有它的步驟）
  st$versions <- study_table(data.frame(domain = "lan", cohort = "M36", item_id = "lanc02", current_id = "lanc02_rX",
                                        data_cohort = "M36"), "versions")
  new <- st$bank[st$bank$cohort == "M36" & st$bank$item_id == "lanc02", ]
  new$item_id <- "lanc02_rX"
  st$bank <- rbind(st$bank, new)
  known <- study_known_steps(st)
  expect_identical(study_steps_check(data.frame(item_id = "lanc02_rX", step = "2"), known), c(lanc02 = 2L))
  thr <- data.frame(item_id = c("lanc02_rX", "lanc02_rX", "lanb01"), item_score = c(1L, 2L, 1L))
  expect_identical(study_item_step_arg(thr, c(lanc02 = 2L), st$versions), c(lanc02_rX = 2L))
  expect_identical(study_item_step_arg(thr, c(lanb01 = 2L), st$versions), 1)
})

test_that("the item table equals kitsUI's, with pass steps and the thresholds on three scales", {
  st <- update(query_study(), steps = c(lanc02 = 2, lanb01 = 2))
  k <- query_kitsui(st, steps = c(lanc02 = 2L, lanb01 = 2L))
  d <- query_data()
  persons <- k$ui$kitsui_persons(d)
  it <- as.data.frame(st, what = "items", newdata = d)
  expect_identical(names(it), c("domain", "cohort", "item_id", "step", "threshold", "threshold_ref", "threshold_d",
                                "age50"))
  for (s in names(k$round$items)) {
    ui_tab <- k$ui$kitsui_item_table(k$round, d, k$fixed, s, k$links, persons)
    th <- attr(ui_tab, "thresholds")
    ours <- it[paste(it$domain, it$cohort) == s, ]
    expect_identical(ours$item_id, ui_tab$item_id, label = s)
    expect_identical(ours$threshold, ui_tab$D, label = s)
    # kits_item_table() 只有在有題不是 1 時才有 step 欄；容器一定有
    ui_step <- if ("step" %in% names(ui_tab)) as.integer(ui_tab$step) else rep(1L, nrow(ui_tab))
    expect_identical(ours$step, ui_step, label = s)
    expect_identical(ours$age50, ui_tab$age50, label = s)
    expect_identical(ours$threshold_d, th$d_threshold[match(ours$item_id, th$item_id)], label = s)
    if ("ability_linked_threshold" %in% names(th)) {
      expect_identical(ours$threshold_ref, th$ability_linked_threshold[match(ours$item_id, th$item_id)], label = s)
    } else {
      expect_identical(ours$threshold_ref, ours$threshold, label = s)   # 參照世代自己
    }
  }
  expect_identical(it$step[it$item_id == "lanc02"], c(2L, 2L))
  # 沒給 newdata：題庫的每一題，沒有通過月齡
  all <- as.data.frame(st, what = "items")
  expect_identical(nrow(all), length(unique(paste(st$bank$cohort, st$bank$item_id))))
  expect_true(all(is.na(all$age50)))
  expect_identical(all$threshold_d[all$item_id == "lanc02"], it$threshold_d[it$item_id == "lanc02"])
})

test_that("the raw-score table equals kitsUI's", {
  st <- query_study()
  k <- query_kitsui(st)
  d <- query_data()
  persons <- k$ui$kitsui_persons(d)
  rt <- as.data.frame(st, what = "raw_table", newdata = d)
  own <- k$ui$kitsui_score_own(k$round, persons)
  for (s in names(own)) {
    ui_rt <- k$ui$kitsui_raw_table(own[[s]], k$ui$kitsui_path_links(k$fixed, k$links, s, "external"),
                                   k$ui$kitsui_path_links(k$fixed, k$links, s, "internal"))
    ours <- rt[paste(rt$domain, rt$cohort) == s, ]
    map_names <- c(wave_m = "wave_m", n_items = "n_items", raw = "raw", theta = "ability", se = "ability_se",
                   theta_ref = "ability_linked", se_ref = "ability_linked_se", score = "d_score", score_se = "d_score_se",
                   se_link = "se_link", se_total = "se_total", n = "n", pct = "pct", cum_pct = "cum_pct",
                   wave_n = "wave_n", form_pct = "form_pct")
    for (nm in names(map_names)) {
      if (map_names[[nm]] %in% names(ui_rt)) expect_identical(ours[[nm]], ui_rt[[map_names[[nm]]]], label = paste(s, nm))
    }
  }
  m03 <- rt$cohort == "M03"
  expect_identical(rt$theta_ref[m03], rt$theta[m03])
  expect_error(as.data.frame(st, what = "raw_table"), "needs the responses", class = "kits_error_input")
})

test_that("the vertical summary has three stages, from this data and the earlier summaries", {
  st <- query_study()
  d <- query_data()
  va <- as.data.frame(st, what = "vertical", newdata = d)
  # motor 只有一個量尺、也沒有之前的點：只有 none
  expect_identical(unique(va$stage[va$domain == "motor"]), "none")
  v <- va[va$domain == "lan", ]
  expect_identical(names(v), c("domain", "stage", "scale", "cohort", "wave_m", "n", "median", "P25", "P75", "age_med",
                               "source", "round"))
  expect_identical(unique(v$stage), c("none", "internal", "external"))
  expect_identical(unique(v$scale[v$stage == "external"]), "D")
  expect_identical(unique(v$scale[v$stage == "internal"]), "lan M03")
  expect_identical(unique(v$source), "this")
  expect_identical(unique(v$round), "R1")                         # newdata 就是 R1 的資料（md5 相同）
  # 外部連結後的點：分數（predict()）的中位數、四分位數
  sc <- predict(st, d)
  sc <- sc[sc$domain == "lan", ]
  ext <- v[v$stage == "external", ]
  for (i in seq_len(nrow(ext))) {
    s <- sc$score[sc$cohort == ext$cohort[i] & sc$wave_m == ext$wave_m[i]]
    expect_identical(ext$median[i], stats::median(s))
    expect_identical(ext$P25[i], stats::quantile(s, 0.25, names = FALSE))
    expect_identical(ext$n[i], length(s))
  }
  # 未連結：各世代的 theta；和存下來的 wave_summary 相同
  none <- v[v$stage == "none", ]
  ws <- st$wave_summary[st$wave_summary$domain == "lan", ]
  expect_identical(none$median, ws$p50[match(paste(none$cohort, none$wave_m), paste(ws$data_cohort, ws$wave_m))])
  # 沒給 newdata：全部是之前的點（wave_summary），照連結換算
  v0 <- as.data.frame(st, what = "vertical")
  v0 <- v0[v0$domain == "lan", ]
  expect_identical(unique(v0$source), "earlier")
  expect_identical(v0[v0$stage == "none", c("cohort", "wave_m", "median")], none[c("cohort", "wave_m", "median")],
                   ignore_attr = TRUE)
  e0 <- v0[v0$stage == "external", ]
  expect_equal(e0$median, ext$median, tolerance = 1e-12)
  # 不是哪一輪的資料：round 是 NA，同一個世代 × 波次用這份資料的點
  part <- d[d$wave_m %in% c(6, 48), ]
  vp <- as.data.frame(st, what = "vertical", newdata = part)
  vp <- vp[vp$domain == "lan", ]
  expect_true(all(is.na(vp$round[vp$source == "this"])))
  expect_identical(sort(unique(vp$wave_m[vp$source == "this"])), c(6, 48))
  expect_identical(sort(unique(vp$wave_m[vp$source == "earlier"])), c(3, 12, 36))
})

test_that("the plan shows the banks of the round's data, and of new data", {
  st <- query_study()
  d <- query_data()
  p <- as.data.frame(st, what = "plan", newdata = d)
  expect_identical(names(p), c("domain", "cohort", "wave_m", "bank_cohort", "rule_cohort", "borrowed", "manual", "detail"))
  expect_identical(p$domain, rep(c("lan", "motor", "lan"), c(3, 3, 2)))
  expect_identical(p$cohort, rep(c("M03", "M36"), c(6, 2)))
  expect_identical(p$bank_cohort, p$cohort)
  expect_false(any(p$borrowed))
  # 新資料：M03 的 36 月，M03 的題庫沒校準過、M36 的有，而且有內部連結：借 M36 的
  new <- query_data(m03 = 36, m36 = numeric())
  new <- new[new$domain == "lan", ]
  pn <- as.data.frame(st, what = "plan", newdata = new)
  expect_identical(pn$bank_cohort, "M36")
  expect_true(pn$borrowed)
  expect_match(pn$detail, "M03 36 months on lan M36 bank \\(it covers 36-48 months\\)")
  sc <- predict(st, new)
  expect_identical(unique(sc$bank_cohort), "M36")
  expect_identical(unique(sc$cohort), "M03")
  # 一輪開始前的研究：沒有那一輪之後加的題庫、波次、連結
  before <- study_state_before(st, "R1")
  expect_identical(nrow(before$bank), 0L)
  expect_identical(nrow(before$link_info), 0L)
  expect_identical(study_state_before(st, NA_character_), st)
  expect_error(as.data.frame(st, what = "plan", bank = data.frame()), "needs `newdata`", class = "kits_error_input")
  expect_error(as.data.frame(st, what = "bank", newdata = d), "only", class = "kits_error_input")
  expect_error(as.data.frame(st, what = "nope"), class = "kits_error_input")
})

test_that("without newdata, the plan of each round is rebuilt from the stored tables", {
  st <- query_study()
  d <- query_data()
  # 第二輪借題庫（M03 36 月用 M36 的），第三輪手動選自己的題庫（規則會借 M36 的）
  borrow <- query_data(m03 = 36, m36 = numeric())
  borrow <- borrow[borrow$domain == "lan", ]
  st2 <- suppressMessages(update(st, data = borrow, label = "R2"))
  own <- query_data(m03 = 48, m36 = numeric())
  own <- own[own$domain == "lan", ]
  choice <- data.frame(domain = "lan", cohort = "M03", bank_cohort = "M03")
  st3 <- suppressMessages(update(st2, data = own, label = "R3", bank = choice))
  p <- as.data.frame(st3, what = "plan")
  expect_identical(names(p), c("round", "domain", "cohort", "wave_m", "bank_cohort", "rule_cohort", "borrowed",
                               "manual", "detail"))
  expect_identical(unique(p$round), c("R1", "R2", "R3"))
  # 每一輪和「給那一輪的資料」的計畫相同（手動選的再給一次 bank =）
  same <- \(r, data, bank = NULL) {
    expect_identical(p[p$round == r, -1], as.data.frame(st3, what = "plan", newdata = data, bank = bank),
                     ignore_attr = TRUE)
  }
  same("R1", d)
  same("R2", borrow)
  same("R3", own, choice)
  expect_true(p$borrowed[p$round == "R2"])
  expect_true(p$manual[p$round == "R3"])
  expect_identical(p$rule_cohort[p$round == "R3"], "M36")
  # 和那一輪的紀錄相同
  lg <- st3$log[st3$log$id %in% c("borrowed_bank", "bank_choice"), ]
  expect_identical(sort(lg$detail), sort(p$detail[!is.na(p$detail)]))
  # 紀錄的代碼看有沒有借用（借用另一世代的題庫 = borrowed_bank，手動借也是；其他的手動選擇 = bank_choice）
  at <- match(lg$detail, p$detail)
  expect_identical(lg$id, ifelse(p$borrowed[at], "borrowed_bank", "bank_choice"))
  # 空的研究：沒有列，欄位照舊
  p0 <- as.data.frame(kits(), what = "plan")
  expect_identical(names(p0), names(p))
  expect_identical(nrow(p0), 0L)
})

test_that("autoplot(x)：容器的垂直量尺，資料是 as.data.frame(x, what = \"vertical\")；一列一個 stage、一欄一個領域", {
  skip_if_no_ggplot()
  st <- query_study()
  d <- query_data()
  p <- autoplot(st, newdata = d)
  va <- as.data.frame(st, what = "vertical", newdata = d)
  expect_s3_class(p, "ggplot")
  grid_of <- \(p) {
    lay <- ggplot2::ggplot_build(p)$layout$layout
    data.frame(row = as.character(lay$row), col = as.character(lay$col), ROW = lay$ROW, COL = lay$COL)
  }
  g <- grid_of(p)
  labels <- kits:::study_stage_labels(st$design$reference)
  stages <- c("none", "internal", "external")
  # 列照 none、internal、external 的順序；欄是領域的名稱（和 autoplot(kits_vertical) 相同）
  expect_identical(unique(g$row[order(g$ROW)]), unname(labels[stages[stages %in% va$stage]]))
  expect_identical(unique(g$col[order(g$COL)]), unique(kits:::domain_label(va$domain)))
  expect_identical(labels[["internal"]], paste0("Reference cohort scale (", st$design$reference, ")"))
  pts <- layer_input(p, 3)
  expect_equal(sort(pts$median), sort(va$median))
  # 每一格的點就是那個 stage、那個領域的列
  key <- \(stage, domain) paste(stage, domain)
  expect_setequal(unique(key(as.character(pts$row), as.character(pts$col))),
                  unique(key(unname(labels[va$stage]), kits:::domain_label(va$domain))))
  expect_identical(legend_labels(p, "shape"), "This data (newdata)")   # newdata 的點：實心
  p0 <- autoplot(st, stage = "external")
  g0 <- grid_of(p0)
  expect_identical(unique(g0$row), "D scale")   # 沒給 newdata：之前的點
  expect_identical(nrow(g0), 2L)
  expect_identical(legend_labels(p0, "shape"), "Earlier rounds")   # 之前的點：空心
  expect_error(autoplot(st, what = "bank"), "what", class = "kits_error_input")
  expect_error(autoplot(st, stage = "x"), "stage", class = "kits_error_input")
})
