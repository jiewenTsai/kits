# tidy() 和 glance()（D9 第 1 點）：tibble、欄名、列數，數字和 coef()、as.data.frame() 相同

tidy_setup <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    betas <- seq(-3, 3, length.out = 8) |> lapply(\(b) b + c(-0.5, 0.5)) |> stats::setNames(paste0("a", 1:8))
    young <- kits_sim(seq(-2, 2, length.out = 500), betas[1:6], prefix = "y", seed = 1)
    old <- kits_sim(seq(-1, 3, length.out = 500), betas[3:8], prefix = "o", seed = 2)
    item_young <- kits_item(young, scale = "young")
    item_old <- kits_item(old, scale = "old")
    link <- kits_linking(item_old, item_young, n_boot = 30)
    X <- kits_sim(rnorm(800), betas[1:5], seed = 3)
    dif <- kits_dif(X, group = rep(c("a", "b"), 400))
    drifted <- modifyList(betas[1:6], list(a3 = c(1.5, 2.5)))
    new <- kits_sim(seq(-2, 2, length.out = 500), drifted, prefix = "n", seed = 4)
    drift <- kits_drift(new, item_young)
    set.seed(1)
    age <- runif(600, 3, 24)
    D <- 20 + 15 * log(age) + rnorm(600, 0, 3)
    norms <- suppressWarnings(kits_norms(D, age, ages = 3:24, degrees = c(3, 2, 1, 1)))
    norms_by <- suppressWarnings(kits_norms(D, age, ages = 3:24, degrees = c(2, 1, 1, 1),
                                            by = data.frame(sex = rep(c("b", "g"), 300))))
    omni <- kits_omni(young, scale = "young")
    cache <<- list(item = item_young, link = link, dif = dif, drift = drift, norms = norms, norms_by = norms_by,
                   omni = omni)
    cache
  }
})

expect_one_row_tibble <- function(g, cols) {
  expect_s3_class(g, "tbl_df")
  expect_equal(nrow(g), 1)
  expect_named(g, cols)
}

test_that("tidy() and glance() are re-exported and work without broom", {
  expect_identical(kits::tidy, generics::tidy)
  expect_identical(kits::glance, generics::glance)
})

test_that("kits_item: tidy() is coef(), glance() one row", {
  o <- tidy_setup()
  td <- tidy(o$item)
  expect_s3_class(td, "tbl_df")
  expect_named(td, c("item_id", "item_score", "beta", "beta_se", "thr", "thr_se"))
  cf <- as.data.frame(coef(o$item))
  expect_equal(nrow(td), nrow(cf))
  for (v in names(td)) expect_identical(td[[v]], cf[[v]])
  expect_null(attr(td, "scale"))
  ci <- tidy(o$item, conf.int = TRUE, conf.level = 0.9)
  ref <- as.data.frame(confint(o$item, level = 0.9))
  expect_equal(ci$conf.low, ref$lower)
  expect_equal(ci$conf.high, ref$upper)
  g <- glance(o$item)
  expect_one_row_tibble(g, c("scale", "nobs", "n_items", "n_steps", "n_patterns", "n_fixed", "n_left_out",
                             "logLik", "df", "convergence", "max_gradient", "n_misfit_items", "checks"))
  expect_equal(g$logLik, as.numeric(logLik(o$item)))
  expect_equal(g$df, attr(logLik(o$item), "df"))
  expect_equal(g$nobs, nobs(o$item))
  expect_equal(g$n_steps, nrow(cf))
  expect_equal(g$n_items, length(unique(cf$item_id)))
  expect_equal(g$scale, "young")
  expect_equal(g$n_misfit_items, sum(o$item$itemfit$flag != "ok"))
})

test_that("kits_omni: tidy() of its calibration, glance() adds the scores", {
  o <- tidy_setup()
  expect_identical(tidy(o$omni), tidy(o$omni$item))
  g <- glance(o$omni)
  expect_one_row_tibble(g, c(setdiff(names(glance(o$omni$item)), "checks"), "theta_mean", "theta_sd", "n_zero",
                             "n_perfect", "n_misfit_persons", "checks"))
  s <- as.data.frame(o$omni)
  expect_equal(g$theta_mean, mean(s$theta))
  expect_equal(g$theta_sd, sd(s$theta))
  expect_equal(g$n_perfect, sum(s$flag == "perfect"))
  expect_equal(g$nobs, nrow(s))
})

test_that("kits_link: tidy() terms are coef(), glance() holds the settings", {
  o <- tidy_setup()
  td <- tidy(o$link)
  expect_s3_class(td, "tbl_df")
  expect_named(td, c("term", "estimate", "std.error"))
  expect_equal(td$term, c("intercept", "slope"))
  expect_equal(td$estimate, unname(coef(o$link)))
  expect_equal(td$std.error, c(o$link$intercept_error, o$link$slope_error))
  ci <- tidy(o$link, conf.int = TRUE)
  ref <- as.data.frame(confint(o$link))
  expect_equal(ci$conf.low, ref$lower)
  expect_equal(ci$conf.high, ref$upper)
  g <- glance(o$link)
  expect_one_row_tibble(g, c("from", "to", "kind", "n_points", "n_dropped", "n_items", "n_failed",
                             "cov_intercept_slope", "cut", "spread", "unit", "step", "n_boot", "seed", "key",
                             "checks"))
  expect_equal(g$n_points, nrow(as.data.frame(o$link)))
  expect_equal(g$from, "old")
  expect_equal(g$to, "young")
  expect_equal(g$cov_intercept_slope, o$link$vcov[1, 2])
})

test_that("kits_dif: tidy() is as.data.frame() with a z test, glance() the two tests", {
  o <- tidy_setup()
  td <- tidy(o$dif)
  expect_named(td, c("item_id", "dif", "se", "statistic", "p.value"))
  d <- as.data.frame(o$dif)
  expect_equal(nrow(td), nrow(d))
  expect_identical(td$dif, d$dif)
  expect_identical(td$se, d$se)
  expect_equal(td$statistic, d$dif / d$se)
  expect_equal(td$p.value, 2 * pnorm(-abs(d$dif / d$se)))
  ci <- tidy(o$dif, conf.int = TRUE)
  expect_equal(ci$conf.low, as.data.frame(confint(o$dif))$lower)
  g <- glance(o$dif)
  expect_one_row_tibble(g, c("scale", "ref", "focal", "n_groups", "nobs", "n_items", "n_steps", "logLik", "df",
                             "lr_statistic", "lr_df", "lr_p.value", "overall_statistic", "overall_df",
                             "overall_p.value", "split", "rule", "anchor_method", "n_left_out", "n_unobserved",
                             "checks"))
  expect_equal(g$logLik, as.numeric(logLik(o$dif)))
  expect_equal(g$nobs, nobs(o$dif))
  expect_equal(g$lr_statistic, o$dif$lrtest$LR)
  expect_equal(g$lr_p.value, o$dif$lrtest$p)
  expect_equal(g$overall_statistic, o$dif$overall$stat)
  expect_equal(c(g$ref, g$focal), c("a", "b"))
})

test_that("kits_drift: tidy() is the item table, glance() the overview", {
  o <- tidy_setup()
  td <- tidy(o$drift)
  d <- as.data.frame(o$drift)
  expect_s3_class(td, "tbl_df")
  expect_named(td, names(d))
  expect_equal(nrow(td), nrow(d))
  for (v in names(td)) expect_identical(td[[v]], d[[v]])
  g <- glance(o$drift)
  expect_one_row_tibble(g, c("scale", "intercept", "slope", "n_items", "n_judged", "n_drift", "n_fix", "n_steps",
                             "n_steps_judged", "n_steps_dropped", "cut", "min_n", "checks"))
  expect_equal(g$intercept, o$drift$intercept)
  expect_equal(g$n_drift, sum(d$drift, na.rm = TRUE))
})

test_that("kits_norms: tidy() the coefficients, glance() the fit", {
  o <- tidy_setup()
  td <- tidy(o$norms)
  expect_named(td, c("group", "parameter", "power", "estimate"))
  expect_equal(nrow(td), sum(o$norms$degrees + 1))
  expect_equal(td$estimate, unname(unlist(o$norms$coef)))
  expect_equal(unique(td$group), "all")
  expect_equal(td$power[td$parameter == "mu"], 0:3)
  g <- glance(o$norms)
  expect_one_row_tibble(g, c("scale", "by", "n_groups", "nobs", "logLik", "AIC", "BIC", "df", "degree_mu",
                             "degree_sigma", "degree_epsilon", "degree_delta", "age_from", "age_to", "checks"))
  ll <- logLik(o$norms)
  expect_equal(g$logLik, as.numeric(ll))
  expect_equal(g$AIC, AIC(ll))
  expect_equal(g$BIC, BIC(ll))
  expect_equal(g$nobs, nobs(o$norms))
  expect_true(is.na(g$by))
  tb <- tidy(o$norms_by)
  expect_equal(nrow(tb), 2 * sum(o$norms_by$degrees + 1))
  expect_equal(unique(tb$group), names(o$norms_by$coef))
  gb <- glance(o$norms_by)
  expect_equal(gb$by, "sex")
  expect_equal(gb$n_groups, 2)
  expect_equal(gb$logLik, as.numeric(logLik(o$norms_by)))
})

test_that("kits study: tidy() is the bank, glance() counts the tables", {
  st <- kits()
  expect_equal(nrow(tidy(st)), 0)
  g0 <- glance(st)
  expect_one_row_tibble(g0, c("reference", "wave_unit", "n_rounds", "last_round", "last_status", "n_flagged_rounds",
                              "n_scales", "n_items", "n_steps", "n_versions", "n_links", "n_link_points", "n_waves",
                              "n_pass_steps", "n_log", "kits_version"))
  expect_equal(g0$n_rounds, 0)
  expect_true(is.na(g0$last_round))
  d <- as.data.frame(kitm03$responses)
  d <- d[d$domain == "lan" & d$wave_m %in% c(3, 6), ]
  st <- suppressMessages(update(st, data = d, label = "R1"))
  td <- tidy(st)
  bank <- as.data.frame(st)
  expect_s3_class(td, "tbl_df")
  expect_named(td, names(bank))
  expect_equal(nrow(td), nrow(bank))
  for (v in names(td)) expect_identical(td[[v]], bank[[v]])
  g <- glance(st)
  sc <- as.data.frame(st, what = "scales")
  expect_equal(g$n_rounds, 1)
  expect_equal(g$last_round, "R1")
  expect_equal(g$n_scales, nrow(sc))
  expect_equal(g$n_items, sum(sc$items))
  expect_equal(g$n_steps, sum(sc$steps))
  expect_equal(g$n_waves, nrow(st$waves))
  expect_equal(g$n_log, nrow(st$log))
})
