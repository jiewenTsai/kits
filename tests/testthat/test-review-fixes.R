test_that("screening a screened table replaces the old settings", {
  own <- tibble::tibble(id = paste0("p", 1:8), item = paste0("p", 1:8),
                        from = c(-2, -1, 0, 1, 2, 3, 0.5, 1.5), to = c(-1, 0, 1, 2, 3, 4, 1.5, 5.5))
  s1 <- kits_link_screen(own)
  s2 <- kits_link_screen(dplyr::filter(s1, !dropped), cut = 1.5)
  link <- attr(s2, "link")
  expect_equal(sum(names(link) == "cut"), 1)
  expect_equal(link$cut, 1.5)
  expect_equal(c(link$intercept0, link$slope0), c(1, 1))
})

test_that("kits_drift() labels the line with the scale of the ref thresholds", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = c(-0.5, 0.5), a6 = 1.5)
  item_old <- kits_item(kits_sim(seq(-3, 3, length.out = 400), betas, seed = 1), scale = "M03")
  dl <- kits_linking(item_old, tibble::tibble(item_id = names(betas), tau = c(40, 50, 52, 45, 48, 60)))
  new <- kits_sim(seq(-2, 4, length.out = 400), betas, prefix = "n", seed = 2)
  d <- kits_drift(new, kits_convert(item_old, dl))
  expect_equal(d$line_scale, "D")
  expect_equal(d$scale, "M03")
  expect_match(capture.output(print(d))[1], "scale D")
})

test_that("kits_drift() takes max_abs_resid over the judged steps only", {
  betas <- list(a1 = c(0.5, 1.5), a2 = 0, a3 = 0.3, a4 = -0.3, a5 = 0.8, a6 = -0.8)
  old <- kits_item(kits_sim(rnorm(1500, -1), betas, seed = 3))
  d <- kits_drift(kits_sim(rnorm(1500, -1), betas, prefix = "n", seed = 4), old, min_n = 30)
  p <- d$points
  for (i in unique(p$item_id)) {
    j <- p$judged & p$item_id == i
    want <- if (any(j)) max(abs(p$resid[j])) else NA_real_
    expect_equal(d$items$max_abs_resid[d$items$item_id == i], want)
  }
})

test_that("every kits table class has the vctrs methods, so bind_rows() checks the scale", {
  for (cls in KITS_TABLE_CLASSES) {
    expect_false(is.null(utils::getS3method("vec_ptype2", paste(cls, cls, sep = "."),
                                            optional = TRUE, envir = asNamespace("vctrs"))), info = cls)
  }
  a <- kits_table(data.frame(x = 1), "kits_norm_data")
  b <- kits_table(data.frame(x = 2), "kits_norm_data")
  attr(a, "scale") <- "A"
  attr(b, "scale") <- "B"
  expect_error(dplyr::bind_rows(a, b), class = "kits_error_scale")
})

test_that("each class that kits_table() is given in the code is registered", {
  src <- list.files(test_path("..", "..", "R"), "[.]R$", full.names = TRUE)
  skip_if(length(src) == 0, "package sources not available")
  code <- unlist(lapply(src, readLines))
  used <- unique(unlist(regmatches(code, gregexpr('kits_table\\([^"]*"kits_[a-z_]+"', code))))
  used <- sub('.*"(kits_[a-z_]+)"$', "\\1", used)
  expect_true(all(used %in% KITS_TABLE_CLASSES), info = paste(setdiff(used, KITS_TABLE_CLASSES), collapse = ", "))
})

test_that("a wide data.frame with subj_id stops instead of calibrating it as an item", {
  X <- kits_sim(seq(-2, 2, length.out = 200), list(a1 = 0, a2 = 1, a3 = -1), seed = 1)
  d <- data.frame(visit_id = rownames(X), subj_id = rep(0:1, 100), X)
  expect_error(kits_item(d), "person column", class = "kits_error")
  expect_setequal(setdiff(RESP_PERSON_COLS, "visit_id"), KEEP_PERSON_COLS)
})

test_that("kits_norm_z() matches numeric and text groups", {
  set.seed(1)
  age <- runif(1200, 3, 24)
  sex <- rep(1:2, 600)
  D <- 20 + 15 * log(age) + rnorm(1200, 0, 3)
  nb <- suppressWarnings(kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1), by = tibble::tibble(sex = sex)))
  z_text <- suppressMessages(kits_norm_z(50, age_m = 12, norm = nb, by = data.frame(sex = "1")))
  z_num <- suppressMessages(kits_norm_z(50, age_m = 12, norm = nb, by = data.frame(sex = 1L)))
  expect_equal(z_text, z_num)
  expect_false(is.na(z_num))
})

test_that("update() of a norm made step by step says which function takes the setting", {
  set.seed(1)
  age <- runif(600, 3, 36)
  D <- 20 + 15 * log(age) + rnorm(600, 0, 3)
  nd <- kits_norm_data(D, age, ages = seq(3, 36, 3))
  fit <- kits_norm_fit(nd, degrees = c(3, 2, 1, 1))
  nt <- kits_norm_table(fit)
  expect_error(update(nt, degrees = c(2, 1, 1, 1)), "kits_norm_fit", class = "kits_error_input")
})

test_that("logLik() of a norm follows its rows: filtered keeps the groups left, stacked or stripped stops", {
  set.seed(1)
  age <- runif(1200, 3, 24)
  sex <- rep(1:2, 600)
  D <- 20 + 15 * log(age) + rnorm(1200, 0, 3)
  nb <- suppressWarnings(kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1), by = tibble::tibble(sex = sex)))
  boys <- dplyr::filter(nb, sex == 1)
  expect_equal(attr(logLik(boys), "df"), 11)
  expect_equal(nobs(boys), 600)
  expect_equal(as.numeric(logLik(nb)), as.numeric(logLik(boys)) + as.numeric(logLik(dplyr::filter(nb, sex == 2))))
  expect_error(logLik(dplyr::select(nb, sex, age_m, mu)), class = "kits_error_input")
  n1 <- suppressWarnings(kits_norms(D[age < 12], age[age < 12], ages = 3:11, degrees = c(2, 1, 1, 1)))
  n2 <- suppressWarnings(kits_norms(D[age >= 12], age[age >= 12], ages = 12:24, degrees = c(2, 1, 1, 1)))
  stacked <- rbind(dplyr::mutate(n1, segment = 1), dplyr::mutate(n2, segment = 2))
  expect_error(nobs(stacked), class = "kits_error_input")
})

test_that("item$fit carries the left-out fixed items and the scale; print counts the patterns of item$design", {
  betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = -3)
  it0 <- kits_item(kits_sim(seq(-3, 3, length.out = 400), betas, seed = 1), scale = "s")
  X2 <- kits_sim(seq(0, 4, length.out = 400), betas, seed = 2, prefix = "q")
  X2[, "a5"] <- 1L
  X2[seq(1, 400, 2), "a5"] <- NA
  it <- suppressMessages(kits_item(X2, fixed_params = coef(it0)))
  s_item <- kits_subj(X2, it)
  s_fit <- kits_subj(X2, it$fit)
  expect_equal(s_fit$theta, s_item$theta)
  expect_equal(scale_of(s_fit), "s")
  expect_output(print(it), sprintf("%d item pattern", length(unique(it$design$pattern_id))))
})

test_that("the domain check compares the lines at each domain's mean, not at 0", {
  set.seed(5)
  thr <- c(runif(8, 2, 4), runif(8, 3, 5))
  steps <- tibble::tibble(item_id = paste0("a", 1:16), item_score = 1, thr = thr, domain = rep(c("lan", "cog"), each = 8))
  anchors <- dplyr::transmute(steps, item_id, tau = 60 + 7 * thr + rnorm(16, 0, 1))
  l <- kits_linking(steps, anchors, n_boot = 200, seed = 1)
  row <- l$diagnostics[l$diagnostics$check == "max |domain line - line| at domain means", ]
  # one true line: far from 0 the intercepts differ, at the domain means the lines agree
  expect_gt(max(abs(l$domains$intercept - l$intercept)), 2 * row$value)
  expect_lt(row$value, 0.5)
  expect_equal(row$status, "ok")
})

test_that("the linking error of a cohort difference lets the shared link cancel", {
  set.seed(3)
  b <- setNames(as.list(seq(-3, 3, length.out = 16)), paste0("a", 1:16))
  X03 <- kits_sim(rnorm(800, -0.5), b[1:11], seed = 1)
  X36 <- kits_sim(rnorm(800, 0.8), b[6:16], prefix = "q", seed = 2)
  i03 <- kits_item(X03, scale = "M03")
  i36 <- kits_item(X36, scale = "M36")
  co <- kits_linking(i36, i03, n_boot = 100, seed = 1)
  anch <- tibble::tibble(item_id = paste0("a", 1:8), tau = 50 + 8 * unlist(b[1:8]) + rnorm(8, 0, 1.5))
  dl <- kits_linking(i03, anch, n_boot = 100, seed = 2)
  s03 <- kits_convert(kits_subj(X03, i03), dl)
  s36 <- kits_convert(kits_subj(X36, i36), co, dl)
  s03$wave_m <- 36
  s03$cohort <- "M03"
  s36$wave_m <- 36
  s36$cohort <- "M36"
  v <- suppressWarnings(kits_vertical(rbind(s03, s36)))
  got <- attr(v, "cohorts")$se_link
  # by hand: every pair of draws of co and dl; dl is shared, so its intercept cancels
  m03 <- mean(kits_subj(X03, i03)$theta)
  m36 <- mean(kits_subj(X36, i36)$theta)
  g <- expand.grid(i = seq_len(nrow(co$draws)), j = seq_len(nrow(dl$draws)))
  a <- co$draws[g$i, ]
  d <- dl$draws[g$j, ]
  diff <- d[, "slope"] * (a[, "intercept"] + a[, "slope"] * m36) - d[, "slope"] * m03
  expect_equal(got, sd(diff), tolerance = 1e-8)
  expect_lt(got, sqrt(sum(v$se_link^2)))
})

test_that("a pattern too long for the elementary symmetric functions stops with its own message", {
  inp <- list(items = c("a", "b"), m = c(1L, 1L), book_items = list(1:2))
  expect_lt(check_esf_range(list(a = -1, b = 1), inp), 5)
  K <- 220
  betas <- setNames(lapply(seq(-12, 12, length.out = K), \(x) x + c(-0.5, 0.5)), sprintf("i%03d", seq_len(K)))
  long <- list(items = names(betas), m = rep(2L, K), book_items = list(seq_len(K)))
  expect_error(check_esf_range(betas, long), "too long", class = "kits_error_fit")
})

test_that("accessors give the scale, the screening rule and whether a link has its error", {
  betas <- list(a1 = c(-1, 0), a2 = 0.5, a3 = -0.5)
  item <- kits_item(kits_sim(rnorm(300), betas, seed = 1), scale = "demo")
  expect_equal(kits_scale(item), "demo")
  expect_equal(kits_scale(item, "beta"), "demo")
  own <- data.frame(id = paste0("p", 1:6), item = paste0("p", 1:6), from = c(-2, -1, 0, 1, 2, 3),
                    to = c(-1, 0, 1, 2, 3, 4.5))
  expect_equal(kits_screen_rule(kits_link_line(kits_link_screen(own))), "|e| > 2 SD(e)")
  expect_false(kits_link_has_error(kits_link_line(kits_link_screen(own))))
  expect_true(kits_link_has_error(kits_link_error(kits_link_line(kits_link_screen(own)), n_boot = 20, seed = 1)))
  expect_error(kits_screen_rule(item), class = "kits_error_input")
})

test_that("kits_algorithm() moved to jw.tutor: it warns and passes the call on", {
  expect_warning(
    res <- tryCatch(utils::capture.output(kits_algorithm("cml")), kits_error_input = \(e) "no jw.tutor"),
    class = "kits_warning_deprecated"
  )
  if (requireNamespace("jw.tutor", quietly = TRUE)) {
    expect_match(res[1], "<tutor> cml")
  } else {
    expect_equal(res, "no jw.tutor")
  }
})
