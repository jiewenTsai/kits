# 0.34.1：常模的梯度和 Hessian 改用公式。和 RTMB 的自動微分比（包括參數超出界、被夾住的地方）

rtmb_objective <- function(X, y, start) {
  logcosh <- function(a) abs(a) + log1p(exp(-2 * abs(a))) - log(2)
  k <- vapply(X, ncol, integer(1))
  nm <- rep(c("c_mu", "c_sigma", "c_epsilon", "c_delta"), k)
  nll <- function(par) {
    p <- shash_link(X, list(mu = par$c_mu, sigma = par$c_sigma, epsilon = par$c_epsilon, delta = par$c_delta),
                    ad_clamp)
    u <- (y - p$mu) / p$sigma
    arg <- p$delta * asinh(u) + p$epsilon
    -sum(log(p$delta) - log(p$sigma) - 0.5 * log(2 * pi) - 0.5 * log1p(u^2) - 0.5 * sinh(arg)^2 + logcosh(arg))
  }
  RTMB::MakeADFun(nll, split(start, factor(nm, unique(nm))), silent = TRUE)
}

test_that("the closed-form -log L, gradient and Hessian of the shash norm equal RTMB's", {
  set.seed(2)
  for (degrees in list(c(5, 4, 3, 2), c(3, 2, 1, 1), c(2, 1, 0, 0))) {
    for (spread in c(0.05, 0.5, 3)) {   # 3：有些參數超出界（夾住）
      n <- 400
      x <- runif(n, 1, 8)
      y <- 3 * x + rnorm(n) + rexp(n)
      xs <- (x - mean(x)) / stats::sd(x)
      X <- lapply(degrees, \(d) outer(xs, 0:d, "^"))
      names(X) <- c("mu", "sigma", "epsilon", "delta")
      start <- c(mean(y), rep(0, degrees[1]), log(stats::sd(y)), rep(0, degrees[2]), rep(0, degrees[3] + 1),
                 0, rep(0, degrees[4]))
      par <- start + rnorm(length(start), 0, spread)
      a <- shash_objective(X, y, start)
      b <- rtmb_objective(X, y, start)
      expect_equal(a$fn(par), b$fn(par), tolerance = 1e-10)
      expect_equal(a$gr(par), as.vector(b$gr(par)), tolerance = 1e-10)
      expect_equal(a$he(par), b$he(par), tolerance = 1e-10, ignore_attr = TRUE)
    }
  }
})

test_that("the norm fit stops trying delta starts once two converged fits agree, with the same optimum", {
  set.seed(3)
  age <- runif(2000, 3, 48)
  d <- 2 * log(age / 12) + rnorm(2000, 0, 0.9)
  x <- sqrt(age)
  all4 <- map_dbl(c(0.5, 1, 1.5, 2), \(d0) algo_shash(x, d, c(3, 2, 1, 1), d0)$value)
  orig <- algo_shash
  calls <- 0
  local_mocked_bindings(algo_shash = function(...) {
    calls <<- calls + 1
    orig(...)
  })
  best <- best_shash_fit(x, d, c(3, 2, 1, 1), c(0.5, 1, 1.5, 2))
  expect_lt(calls, 4)
  expect_lt(abs(best$value - min(all4)), 1e-6)
})
