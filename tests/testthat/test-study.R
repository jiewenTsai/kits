# 容器（1.0 開發中，暫名 study_new()／kits_study）：第 1 階段，建立、設定、從表建物件、檢查、取表

test_that("a new study is empty, valid and holds the default settings", {
  st <- study_new()
  expect_s3_class(st, "kits_study")
  expect_identical(st$design, list(reference = "M03", wave_unit = "months"))
  expect_identical(st$settings, study_default_settings())
  for (nm in names(STUDY_TABLES)) {
    expect_identical(nrow(st[[nm]]), 0L)
    expect_identical(names(st[[nm]]), names(STUDY_TABLES[[nm]]))
  }
  expect_s3_class(st$info, "kits_info")
  expect_identical(validate_study(st), st)
})

test_that("the drift defaults of the study are the defaults of kits_drift()", {
  f <- formals(kits_drift)
  expect_identical(study_default_settings()$drift, list(cut = eval(f$cut), min_n = eval(f$min_n)))
})

test_that("reference and wave unit are checked", {
  expect_identical(study_new("B82", "years")$design, list(reference = "B82", wave_unit = "years"))
  expect_error(study_new(c("A", "B")), class = "kits_error_input")
  expect_error(study_new(wave_unit = "days"), class = "kits_error_input")
})

test_that("settings change only known names, with checked values", {
  st <- study_new(settings = list(drift = list(cut = 2.5)))
  expect_identical(st$settings$drift, list(cut = 2.5, min_n = 30))
  expect_identical(st$settings$link, study_default_settings()$link)
  expect_error(study_new(settings = list(driftt = list(cut = 2))), "Unknown settings group", class = "kits_error_input")
  expect_error(study_new(settings = list(drift = list(cutt = 2))), "Unknown setting", class = "kits_error_input")
  expect_error(study_new(settings = list(drift = list(cut = -1))), class = "kits_error_input")
  expect_error(study_new(settings = list(link = list(spread = "iqr"))), class = "kits_error_input")
  expect_error(study_new(settings = list(link = list(min_anchors = 2))), class = "kits_error_input")
  expect_error(study_new(settings = list(bank = list(borrow = NA))), class = "kits_error_input")
})

test_that("update() does one thing per call", {
  st <- study_new()
  st2 <- update(st, settings = list(round = list(flag_share = 0.3)))
  expect_identical(st2$settings$round$flag_share, 0.3)
  expect_identical(st$settings$round$flag_share, 0.2)   # 原物件不變
  err <- expect_error(update(st), class = "kits_error_update")
  expect_identical(err$given, character())
  err <- expect_error(update(st, data = data.frame(a = 1), settings = list()), class = "kits_error_update")
  expect_identical(err$given, c("data", "settings"))
  expect_error(update(st, settings = list(round = list(flag_share = 0.3)), foo = 1), class = "kits_error_input")
})

bank_example <- function() {
  data.frame(domain = "lan", cohort = c("M03", "M03", "M03", "M36"), item_id = c("a", "a", "b", "a"),
             item_score = c(1, 2, 1, 1), beta = c(-1, 0.5, 0.2, -0.3), beta_se = 0.1, round = "R1")
}

test_that("a study can be built from tables, with types fixed", {
  tables <- list(
    rounds = data.frame(round = "R1", created = "2026-12-06", status = "ok", kits = "0.35.0"),
    bank = bank_example(),
    waves = data.frame(domain = "lan", cohort = c("M03", "M03", "M36"), wave_m = c(3, 6, 36), round = "R1")
  )
  st <- study_new(tables = tables)
  expect_type(st$bank$item_score, "integer")
  expect_identical(st$bank$beta, bank_example()$beta)
  sc <- as.data.frame(st, what = "scales")
  expect_identical(sc$cohort, c("M03", "M36"))   # 參照世代排前面
  expect_identical(sc$items, c(2L, 1L))
  expect_identical(sc$steps, c(3L, 1L))
  expect_identical(sc$wave_from, c(3, 36))
  expect_identical(as.data.frame(st), st$bank)
  expect_identical(as.data.frame(st, what = "rounds"), st$rounds)
  expect_error(as.data.frame(st, what = "nope"), class = "kits_error_input")
})

test_that("tables that break the spec are refused, naming the field", {
  r1 <- data.frame(round = "R1", created = "2026-12-06", status = "ok", kits = "0.35.0")
  expect_error(study_new(tables = list(bank = bank_example()[-1])), class = "kits_error_spec")
  bad <- bank_example()
  bad$item_score[1] <- 1.5
  expect_error(study_new(tables = list(rounds = r1, bank = bad)), "whole numbers", class = "kits_error_spec")
  dup <- rbind(bank_example(), bank_example()[1, ])
  err <- expect_error(study_new(tables = list(rounds = r1, bank = dup)), class = "kits_error_spec")
  expect_identical(err$field, "bank")
  err <- expect_error(study_new(tables = list(bank = bank_example())), "not in `rounds`", class = "kits_error_spec")
  expect_identical(err$field, "bank")
  expect_error(study_new(tables = list(nope = data.frame())), class = "kits_error_input")
  li <- data.frame(link = "x", kind = "internal", to_domain = "lan", to_cohort = "M03", step = "all", cut = 2,
                   spread = "sd", unit = "step", n_boot = 0L, seed = 1L, round = "R1")
  err <- expect_error(study_new(tables = list(rounds = r1, link_info = li)), "without points", class = "kits_error_spec")
  expect_identical(err$field, "link_points")
  st <- study_new()
  st$log <- data.frame(round = NA_character_, domain = NA_character_, cohort = NA_character_,
                       item_id = NA_character_, id = "made_up", detail = "")
  err <- expect_error(validate_study(st), class = "kits_error_spec")
  expect_identical(err$field, "log")
})

test_that("print and summary show the design, scales, links and changed settings", {
  r1 <- data.frame(round = "R1", created = "2026-12-06", status = "flagged", kits = "0.35.0")
  st <- study_new(settings = list(drift = list(cut = 2.5)),
                  tables = list(rounds = r1, bank = bank_example(),
                                link_info = data.frame(link = "lan M36", kind = "internal", to_domain = "lan",
                                                       to_cohort = "M03", step = "all", cut = 2, spread = "sd",
                                                       unit = "step", n_boot = 0L, seed = 1L, round = "R1"),
                                link_from = data.frame(link = "lan M36", domain = "lan", cohort = "M36", round = "R1"),
                                link_points = data.frame(link = "lan M36", id = c("a:1", "b:1", "c:1"),
                                                         item = c("a", "b", "c"), from = c(-1, 0, 1),
                                                         to = c(-0.9, 0.1, 1.2), domain = NA)))
  out <- capture.output(print(st))
  expect_match(out[1], "reference cohort M03")
  expect_match(out[2], "R1 \\(flagged\\)")
  expect_true(any(grepl("lan M36 +lan M03 +3", out)))
  expect_true(any(grepl("drift\\$cut = 2.5", out)))
  s <- summary(st)
  expect_s3_class(s, "summary.kits_study")
  expect_identical(s$links$to, "lan M03")
  expect_identical(s$changed, c("drift$cut" = "2.5"))
  expect_output(print(s), "links")
})

test_that("a study survives saveRDS() and readRDS()", {
  st <- study_new(tables = list(rounds = data.frame(round = "R1", created = "2026-12-06", status = "ok",
                                                    kits = "0.35.0"), bank = bank_example()))
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f))
  saveRDS(st, f)
  back <- readRDS(f)
  expect_identical(back, st)
  expect_identical(validate_study(back), st)
})
