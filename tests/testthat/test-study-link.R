# 容器（1.0 開發中，暫名 kits）第 3 階段：連結。update(x, anchors = )、D 連結延伸、從點重建、換算路線。
# 題庫用 kits_sim() + kits_item() 模擬（兩個世代 M03、M36；lan、cog 兩世代都有、有共同題；soc 只有參照世代、
# 沒有錨題；motor 第二輪才進題庫）。最後和 kitsUI 的連結函數（helper-kitsui-link.R）直接比數字。

# 接上 study.R 之前：新的紀錄代碼和 update(x, anchors = ) 先用 mock 接上
local_study_link <- function(env = parent.frame()) {
  local_mocked_bindings(STUDY_LOG_IDS = c(STUDY_LOG_IDS, STUDY_LINK_LOG_IDS), study_link = study_link_impl,
                        .env = env)
}

# 一個量尺的題庫列（kits_item() 的 beta、beta_se）
sim_bank <- function(betas, theta, domain, cohort, round, seed) {
  X <- kits_sim(theta, betas, seed = seed)
  t <- as.data.frame(kits_item(X, scale = paste(domain, cohort))$thresholds)
  data.frame(domain = domain, cohort = cohort, item_id = t$item_id, item_score = t$item_score, beta = t$beta,
             beta_se = t$beta_se, round = round)
}

# 真的題目參數：lan、cog 的 M03 和 M36 各有 4 題共同題（含多步驟題）
link_betas <- function() {
  set.seed(20261206)
  ids <- \(d, k) sprintf("%s%02d", d, k)
  lan <- stats::setNames(as.list(seq(-3, 3, length.out = 12)), ids("lan", 1:12))
  lan$lan03 <- c(-1.6, -0.6)
  lan$lan06 <- c(-0.7, 0.3)
  cog <- stats::setNames(as.list(seq(-2.5, 2.5, length.out = 9)), ids("cog", 1:9))
  cog$cog05 <- c(-0.4, 0.6)
  soc <- stats::setNames(as.list(seq(-1.5, 1.5, length.out = 5)), ids("soc", 1:5))
  motor <- stats::setNames(as.list(seq(-1, 1, length.out = 5)), ids("motor", 1:5))
  list(lan = lan, cog = cog, soc = soc, motor = motor)
}

# 第一輪的題庫（lan、cog 兩個世代，soc 只有 M03）
link_bank_r1 <- function() {
  b <- link_betas()
  rbind(
    sim_bank(b$lan[1:8], stats::rnorm(500, -1), "lan", "M03", "R1", 1),
    sim_bank(b$lan[5:12], stats::rnorm(500, 1.2, 1.3), "lan", "M36", "R1", 2),
    sim_bank(b$cog[1:6], stats::rnorm(500, -0.8), "cog", "M03", "R1", 3),
    sim_bank(b$cog[4:9], stats::rnorm(500, 1, 1.2), "cog", "M36", "R1", 4),
    sim_bank(b$soc, stats::rnorm(400), "soc", "M03", "R1", 5)
  )
}

# 錨題：參照世代的 lan01-03、cog01-03，tau 在 D 上（D = 50 + 8 x 真的難度 + 誤差）
link_anchors <- function() {
  b <- link_betas()
  ids <- c("lan01", "lan02", "lan03", "cog01", "cog02", "cog03")
  true <- map_dbl(c(b$lan, b$cog)[ids], \(x) x[1])
  set.seed(7)
  data.frame(item_id = ids, tau = 50 + 8 * true + stats::rnorm(6, 0, 0.5))
}

link_rounds <- function(r = "R1") data.frame(round = r, created = "2026-12-06", status = "ok", kits = "0.99.0")

link_cache <- new.env()
link_fixture <- function() {
  if (is.null(link_cache$bank)) {
    link_cache$bank <- link_bank_r1()
    link_cache$anchors <- link_anchors()
  }
  list(bank = link_cache$bank, anchors = link_cache$anchors)
}

study_of <- function(n_boot = 200L, spread = "sd", rounds = link_rounds()) {
  f <- link_fixture()
  kits(settings = list(link = list(n_boot = n_boot, spread = spread)),
            tables = list(rounds = rounds, bank = f$bank))
}

test_that("bank thresholds equal algo_thresholds() with diag(beta_se^2) as the vcov", {
  withr::local_options(kits.quiet_deprecated = TRUE)
  b <- link_fixture()$bank
  thr <- study_bank_thr(b, "lan", "M03")
  part <- b[b$domain == "lan" & b$cohort == "M03", ]
  part <- part[order(part$item_id, part$item_score), ]
  ref <- algo_thresholds(list(coef = data.frame(item_id = part$item_id, item_score = part$item_score, beta = part$beta,
                                                se = part$beta_se),
                              vcov = diag(part$beta_se^2, nrow(part))))
  expect_identical(structure(thr, scale = NULL), ref)
  expect_identical(attr(thr, "scale"), "lan M03")
  expect_error(study_bank_thr(b, "lan", "M99"), class = "kits_error_input")
})

test_that("update(x, anchors = ) makes the internal links and the link to D, once", {
  local_study_link()
  st <- study_of()
  x <- expect_message(update(st, anchors = link_fixture()$anchors), NA)
  expect_identical(x$link_info$link, c("cog M36", "lan M36", "D"))
  expect_identical(x$link_info$kind, c("internal", "internal", "anchors"))
  expect_identical(x$link_info$to_cohort, c("M03", "M03", NA))
  expect_identical(x$link_info$step, c("all", "all", "1"))
  expect_identical(x$link_info$round, rep("R1", 3))
  expect_identical(x$link_info$n_boot, rep(200L, 3))
  d_from <- x$link_from[x$link_from$link == "D", ]
  expect_identical(d_from$domain, c("cog", "lan", "soc"))
  expect_identical(unique(d_from$cohort), "M03")
  # soc 沒有錨題：在 D 連結裡（同一條線），點裡沒有 soc
  expect_false("soc" %in% x$link_points$domain[x$link_points$link == "D"])
  expect_true(all(is.na(x$link_points$domain[x$link_points$link != "D"])))
  expect_identical(sort(unique(x$log$id)), c("link_d", "link_internal"))
  expect_match(x$log$detail[x$log$id == "link_d" & x$log$domain == "soc"], "no anchor items")
  expect_identical(study_links(x)$to, c("cog M03", "lan M03", "D"))

  # 第二次：都已凍結，什麼都不變（改了連結設定也一樣）
  x2 <- update(update(x, settings = list(link = list(cut = 1.5, n_boot = 50L))), anchors = link_fixture()$anchors)
  for (nm in c("link_info", "link_from", "link_points", "log")) expect_identical(x2[[nm]], x[[nm]])
})

test_that("anchors = FALSE makes the internal links only; D can come later", {
  local_study_link()
  x <- update(study_of(), anchors = FALSE)
  expect_identical(x$link_info$kind, c("internal", "internal"))
  x2 <- update(x, anchors = link_fixture()$anchors)
  expect_identical(x2$link_info$link, c("cog M36", "lan M36", "D"))
  expect_identical(x2$link_points[x2$link_points$link != "D", ], x$link_points)
})

test_that("links that cannot be made are logged and said, not fatal", {
  local_study_link()
  st <- study_of()
  few <- link_fixture()$anchors[1:2, ]
  expect_message(x <- update(st, anchors = few), "min_anchors is 3", class = "kits_message_scale")
  expect_false("D" %in% x$link_info$link)
  expect_identical(x$log$id[x$log$id == "link_skipped"], "link_skipped")
  # min_anchors 調高
  st4 <- update(st, settings = list(link = list(min_anchors = 7)))
  expect_message(x4 <- update(st4, anchors = link_fixture()$anchors), "6 anchor item")
  expect_false("D" %in% x4$link_info$link)
  # 共同步驟不到 3 個：kits 的訊息
  b <- link_fixture()$bank
  b <- b[!(b$domain == "cog" & b$cohort == "M36" & b$item_id %in% c("cog04", "cog05", "cog06")), ]
  st5 <- kits(tables = list(rounds = link_rounds(), bank = b), settings = list(link = list(n_boot = 0L)))
  expect_message(x5 <- update(st5, anchors = FALSE), "internal link cog M36 -> cog M03 not made")
  expect_identical(x5$link_info$link, "lan M36")
  # 參照世代沒有這個領域
  b6 <- link_fixture()$bank
  b6 <- b6[!(b6$domain == "cog" & b6$cohort == "M03"), ]
  st6 <- kits(tables = list(rounds = link_rounds(), bank = b6), settings = list(link = list(n_boot = 0L)))
  expect_message(update(st6, anchors = FALSE), "cog M03 is not in the bank yet")
})

test_that("link = makes only the named links; kits_linking(study) rebuilds them", {
  local_study_link()
  st <- study_of()
  a <- link_fixture()$anchors
  pts <- \(x, l) {
    p <- x$link_points[x$link_points$link == l, ]
    rownames(p) <- NULL
    p
  }
  x <- update(st, anchors = FALSE, link = "lan M36")
  expect_identical(x$link_info$link, "lan M36")
  # 和一次全做的那條相同
  all <- update(st, anchors = a)
  expect_identical(pts(x, "lan M36"), pts(all, "lan M36"))
  # 已做過的名字照樣接受，不重做；D 只在點名時做
  x2 <- update(x, anchors = a, link = c("lan M36", "D"))
  expect_identical(x2$link_info$link, c("lan M36", "D"))
  expect_identical(pts(x2, "D"), pts(all, "D"))
  expect_error(update(st, anchors = FALSE, link = "motor M36"), "Links still to make: cog M36, lan M36, D",
               class = "kits_error_input")
  expect_error(update(st, anchors = FALSE, link = "D"), "needs an anchor table", class = "kits_error_input")
  expect_error(update(st, anchors = FALSE, link = 1), "names of links", class = "kits_error_input")

  # kits_linking(study)：和 study_link_objects() 相同，照 link_info 的順序
  links <- kits_linking(all)
  expect_identical(names(links), c("cog M36", "lan M36", "D"))
  expect_identical(links, study_link_objects(all))
  expect_identical(kits_linking(all, "D"), study_link_objects(all, "D"))
  expect_identical(kits_linking(st), stats::setNames(list(), character()))
  expect_error(kits_linking(all, "nope"), "No link named nope", class = "kits_error_input")
  expect_error(kits_linking(all, n_boot = 10), "give only `to`", class = "kits_error_input")
})

test_that("input is checked: a round is needed, anchors must be a table or FALSE", {
  local_study_link()
  expect_error(update(kits(), anchors = FALSE), "no round yet", class = "kits_error_input")
  expect_error(update(study_of(), anchors = TRUE), "anchor table", class = "kits_error_input")
  expect_error(update(study_of(), anchors = data.frame(item_id = "a")), "anchor table", class = "kits_error_input")
  expect_error(update(study_of(), anchors = FALSE, foo = 1), class = "kits_error_input")
})

test_that("links rebuilt from the stored points are identical to the links first built", {
  local_study_link()
  st <- study_of()
  f <- link_fixture()
  x <- update(st, anchors = f$anchors)
  s <- study_link_settings(st$settings$link)
  first <- list(
    "cog M36" = study_try_link(study_bank_thr(f$bank, "cog", "M36"), study_bank_thr(f$bank, "cog", "M03"), s),
    "lan M36" = study_try_link(study_bank_thr(f$bank, "lan", "M36"), study_bank_thr(f$bank, "lan", "M03"), s),
    D = study_try_link(map(c(cog = "cog", lan = "lan", soc = "soc"), \(d) study_bank_thr(f$bank, d, "M03")),
                       f$anchors, s)
  )
  again <- study_link_objects(x)
  expect_identical(names(again), names(first))
  for (nm in names(first)) expect_identical(again[[nm]], first[[nm]])
  expect_identical(again$D$settings$no_anchors, "soc")
  expect_identical(again$`lan M36`$items_total, c(from = 8L, to = 8L))
  expect_gt(again$D$intercept_error, 0)
  expect_identical(names(study_link_objects(x, "D")), "D")
  expect_error(study_link_objects(x, "nope"), "No link named nope", class = "kits_error_input")
  expect_identical(study_link_objects(study_of()), stats::setNames(list(), character()))
})

test_that("links with spread = \"se\" rebuild identically too (the SEs come from the bank)", {
  local_study_link()
  st <- study_of(n_boot = 50L, spread = "se")
  f <- link_fixture()
  x <- update(st, anchors = f$anchors)
  s <- study_link_settings(st$settings$link)
  first_lan <- study_try_link(study_bank_thr(f$bank, "lan", "M36"), study_bank_thr(f$bank, "lan", "M03"), s)
  first_d <- study_try_link(map(c(cog = "cog", lan = "lan", soc = "soc"), \(d) study_bank_thr(f$bank, d, "M03")),
                            f$anchors, s)
  again <- study_link_objects(x, c("lan M36", "D"))
  expect_identical(again$`lan M36`, first_lan)
  expect_identical(again$D, first_d)
  expect_true("se_from" %in% names(again$D$points))
})

test_that("the frozen link to D extends to new reference scales without re-estimation", {
  local_study_link()
  f <- link_fixture()
  x <- update(study_of(), anchors = f$anchors)
  d1 <- study_link_objects(x, "D")$D
  # 第二輪：motor M03 進題庫
  x$rounds <- rbind(x$rounds, link_rounds("R2"))
  x$bank <- rbind(x$bank, study_table(sim_bank(link_betas()$motor, stats::rnorm(300), "motor", "M03", "R2", 9), "bank"))
  expect_identical(attr(study_path(x, "motor", "M03"), "scale"), "motor M03")
  y <- study_extend_d(x, "R2")
  expect_identical(validate_study(y), y)
  expect_identical(y$link_info, x$link_info)
  expect_identical(y$link_points, x$link_points)
  new <- y$link_from[nrow(y$link_from), ]
  expect_identical(c(new$link, new$domain, new$cohort, new$round), c("D", "motor", "M03", "R2"))
  expect_identical(y$log$id[nrow(y$log)], "d_extended")
  d2 <- study_link_objects(y, "D")$D
  for (nm in c("intercept", "slope", "intercept_error", "slope_error", "vcov", "draws", "points", "domains")) {
    expect_identical(d2[[nm]], d1[[nm]])
  }
  expect_identical(d2$from_scale, c(cog = "cog M03", lan = "lan M03", soc = "soc M03", motor = "motor M03"))
  expect_identical(d2$settings$no_anchors, c("soc", "motor"))
  # 再延伸一次：沒有新量尺，不變
  expect_identical(study_extend_d(y, "R2"), y)
  # 新的參照世代量尺用同一條線
  p <- study_path(y, "motor", "M03")
  expect_identical(names(p), "D")
  expect_identical(attr(p, "scale"), "D")
  # 沒有 D 連結時不變；round 要是研究裡的一輪
  x0 <- update(study_of(), anchors = FALSE)
  expect_identical(study_extend_d(x0, "R1"), x0)
  expect_error(study_extend_d(y, "R9"), class = "kits_error_input")
})

test_that("study_path() goes scale -> internal link -> D", {
  local_study_link()
  x <- update(study_of(), anchors = link_fixture()$anchors)
  p <- study_path(x, "lan", "M36")
  expect_identical(names(p), c("lan M36", "D"))
  expect_identical(attr(p, "scale"), "D")
  expect_s3_class(p[[1]], "kits_link")
  expect_identical(coef(p[[2]]), coef(study_link_objects(x, "D")$D))
  p <- study_path(x, "lan", "M03")
  expect_identical(names(p), "D")
  p <- study_path(x, "soc", "M03")
  expect_identical(names(p), "D")
  # 只有內部連結
  x0 <- update(study_of(), anchors = FALSE)
  p <- study_path(x0, "cog", "M36")
  expect_identical(names(p), "cog M36")
  expect_identical(attr(p, "scale"), "cog M03")
  p <- study_path(x0, "cog", "M03")
  expect_length(p, 0)
  expect_identical(attr(p, "scale"), "cog M03")
  # 沒有連結的世代
  p <- study_path(x, "lan", "M72")
  expect_length(p, 0)
  expect_identical(attr(p, "scale"), "lan M72")
  expect_error(study_path(x, c("lan", "cog"), "M03"), class = "kits_error_input")
})

test_that("the links equal kitsUI's, number for number", {
  withr::local_options(kits.quiet_deprecated = TRUE)
  local_study_link()
  ui <- kitsui_env()
  f <- link_fixture()
  # kitsUI 的固定檔（只放連結用到的部分）：量尺是 "lan M03" 這樣的字串
  fixed <- list(
    bank = tibble::tibble(scale = ui$scale_key(f$bank$domain, f$bank$cohort), item_id = f$bank$item_id,
                          item_score = f$bank$item_score, beta = f$bank$beta, beta_se = f$bank$beta_se,
                          round = f$bank$round),
    version = list(reference = "M03", rounds = "R1",
                   scales = c("cog M03", "lan M03", "soc M03", "cog M36", "lan M36")),
    links = NULL, checks = NULL
  )
  first_ui <- list()
  for (co in c("cog", "lan")) {
    res <- ui$kitsui_link_internal(fixed, co, "M36", n_boot = 200, seed = 1)
    expect_true(res$new)
    first_ui[[paste(co, "M36")]] <- res$link
    fixed <- res$fixed
  }
  res_d <- ui$kitsui_link_D(fixed, f$anchors, n_boot = 200, seed = 1)
  expect_true(res_d$new)
  fixed <- res_d$fixed
  ui_links <- ui$kitsui_links(fixed)
  expect_setequal(names(ui_links), c("cog M36", "lan M36", "D"))

  x <- update(study_of(), anchors = f$anchors)
  ours <- study_link_objects(x)
  num <- c("intercept", "slope", "intercept_error", "slope_error", "n_failed", "intercept0", "slope0", "vcov",
           "draws", "dropped", "domains")
  for (nm in names(ours)) {
    for (el in num) expect_identical(ours[[nm]][[el]], ui_links[[nm]][[el]], label = paste(nm, el))
    expect_identical(as.data.frame(ours[[nm]]$points), as.data.frame(ui_links[[nm]]$points), label = nm)
  }
  # kitsUI 第一次建的連結（kits_linking()）也一樣
  first_ui$D <- res_d$link
  for (nm in names(first_ui)) {
    for (el in num) expect_identical(ours[[nm]][[el]], first_ui[[nm]][[el]], label = paste("first", nm, el))
  }
  # 存的點：kitsUI 的 links.csv 和容器的 link_points
  for (nm in names(ours)) {
    ui_rows <- fixed$links[ui$kitsui_link_key(fixed$links) == nm, ]
    our_rows <- x$link_points[x$link_points$link == nm, ]
    expect_identical(our_rows$from, ui_rows$from)
    expect_identical(our_rows$to, ui_rows$to)
    expect_identical(our_rows$id, ui_rows$id)
  }

  # 延伸到 motor M03、換算路線
  motor <- sim_bank(link_betas()$motor, stats::rnorm(300), "motor", "M03", "R2", 9)
  fixed$bank <- rbind(fixed$bank, tibble::tibble(scale = "motor M03", item_id = motor$item_id,
                                                 item_score = motor$item_score, beta = motor$beta,
                                                 beta_se = motor$beta_se, round = "R2"))
  fixed$version$rounds <- c("R1", "R2")
  fixed$version$scales <- c("cog M03", "lan M03", "motor M03", "soc M03", "cog M36", "lan M36")
  fixed <- ui$kitsui_link_D_extend(fixed, "R2")$fixed
  x$rounds <- rbind(x$rounds, link_rounds("R2"))
  x$bank <- rbind(x$bank, study_table(motor, "bank"))
  y <- study_extend_d(x, "R2")
  ui_d <- ui$kitsui_links(fixed, "D")$D
  our_d <- study_link_objects(y, "D")$D
  for (el in num) expect_identical(our_d[[el]], ui_d[[el]], label = paste("extended D", el))
  expect_setequal(unname(our_d$from_scale), ui_d$from_scale)
  expect_setequal(our_d$settings$no_anchors, ui_d$settings$no_anchors)
  for (sc in list(c("lan", "M36"), c("cog", "M03"), c("motor", "M03"), c("lan", "M72"))) {
    expect_identical(names(study_path(y, sc[1], sc[2])), ui$kitsui_link_path(fixed, ui$scale_key(sc[1], sc[2])),
                     label = paste(sc, collapse = " "))
  }
})

test_that("anchors with more than one key are refused before any link", {
  st <- update(kits(), data = local({d <- as.data.frame(kitm03$responses); d[d$domain == "lan" & d$wave_m %in% c(3, 6), ]}))
  expect_error(update(st, anchors = gsed_anchors), "more than one key", class = "kits_error_input")
})
