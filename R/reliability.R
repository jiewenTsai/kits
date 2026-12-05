#' Marginal reliability of the abilities (corrected for the ability variance)
#'
#' The reliability of the WLE in one group, averaged over its ability distribution: at each theta,
#' the conditional reliability sigma^2 I(theta) / (sigma^2 I(theta) + 1), where I(theta) is the
#' test information of the items answered, then its mean over theta ~ N(mu, sigma^2):
#'
#' rho_m = integral of sigma^2 I(theta) / (sigma^2 I(theta) + 1) * phi(theta; mu, sigma^2) d theta.
#'
#' mu and sigma are estimated from the data by marginal maximum likelihood with the item parameters
#' fixed (a normal ability distribution, 121 quadrature points). Persons who answered different
#' items (missing answers, other item patterns) are handled pattern by pattern: rho_m is the mean
#' over the patterns, weighted by their numbers of persons.
#'
#' This is the marginal reliability (Green et al., 1984) with sigma^2 in its place:
#' `mirt::marginal_rxx()` integrates I / (I + sigma^2) over N(0, 1), which is the same only when
#' mu = 0 and sigma^2 = 1; with fixed item parameters and a free ability distribution it
#' overestimates when sigma^2 < 1 and underestimates when sigma^2 > 1. Averaging the conditional
#' reliability (rather than taking sigma^2 / (sigma^2 + E(1 / I(theta)))) keeps the large errors
#' of zero and perfect scores from pulling it down. With more than 15% zero or perfect scores the
#' normal distribution fits badly; the diagnostics say so.
#'
#' `bechger` is the reliability of the WLE itself (Bechger et al., 2003, Eq. 10-14): with the true
#' score T = E\[WLE | theta\] (the mean WLE over endless retests), rho_B = Var(T) / (Var(T) +
#' E\[Var(WLE | theta)\]), the retest correlation of the WLE. Under the PCM the WLE is a function of
#' the raw score, so both moments are exact sums over the raw scores (WLE(r) and P(r | theta) by
#' Lord-Wingersky), integrated over the same N(mu, sigma^2). The error of the WLE has mean 0 at
#' every theta, so it is uncorrelated with T exactly. Without a ceiling T is close to theta; with
#' many perfect scores T is a flattened theta: rho_B is then higher than cor(WLE, theta)^2, the
#' right reliability of T but not of theta.
#'
#' For a single-indicator reliability correction (SI) in a structural equation model, fix the error
#' variance of the ability to `error_var` = (1 - rho_B) Var(WLE): the latent variable is then T, and
#' its error is uncorrelated with it exactly. Many perfect scores flatten T, which no reliability
#' repairs: screen such waves out (the diagnostics note more than 15%).
#'
#' @param data Responses of one group (for example one wave), as in [kits_subj()].
#' @param item The item parameters: a [kits_item()] result (or its `fit`), a [kits_omni()], or a
#'   data.frame with `item_id`, `item_score`, `beta`.
#' @param ... Not used: an argument the function does not have stops with an error (class
#'   `kits_error_input`).
#' @return A one-row data.frame (class `kits_marginal_rel`):
#'   * `n`: persons; `n_items`: items answered by anyone; `n_patterns`: item patterns;
#'   * `mean`, `sd`: the estimated ability distribution (logits, the scale of `item`);
#'   * `marginal`: the marginal reliability rho_m;
#'   * `bechger`: the reliability of the WLE itself, rho_B (Bechger et al., 2003; see below);
#'   * `var_wle`: the variance of the WLE; `error_var`: (1 - rho_B) `var_wle`, for SI;
#'   * `zero`, `perfect`: the shares of zero and perfect scores (on the items answered);
#'   * `converged`: whether the estimate of mu and sigma converged.
#'
#'   `attr(, "diagnostics")` notes more than 15% zero or perfect scores and no convergence.
#' @references
#' Green, B. F., Bock, R. D., Humphreys, L. G., Linn, R. L., & Reckase, M. D. (1984). Technical
#' guidelines for assessing computerized adaptive tests. *Journal of Educational Measurement,
#' 21*(4), 347-360. \doi{10.1111/j.1745-3984.1984.tb01039.x}
#'
#' Bechger, T. M., Maris, G., Verstralen, H. H. F. M., & Béguin, A. A. (2003). Using classical
#' test theory in combination with item response theory. *Applied Psychological Measurement,
#' 27*(5), 319-334. \doi{10.1177/0146621603257518}
#'
#' Kim, S. (2012). A note on the reliability coefficients for item response model-based ability
#' estimates. *Psychometrika, 77*(1), 153-162. \doi{10.1007/s11336-011-9238-0}
#'
#' Savalei, V. (2019). A comparison of several approaches for controlling measurement error in
#' small samples. *Psychological Methods, 24*(3), 352-370. \doi{10.1037/met0000181}
#' @seealso `predict(item, theta, type = "info")` (I(theta)), [kits_subj()] (the WLE and its SE).
#' @examples
#' betas <- list(a1 = c(-1, 0), a2 = c(0, 1), a3 = 0.5, a4 = -0.5, a5 = c(-0.5, 0.5))
#' X <- kits_sim(rnorm(500, 0.5, 0.8), betas, seed = 1)
#' item <- kits_item(X)
#' kits_marginal_rel(X, item)
#'
#' # One row per wave
#' library(dplyr)
#' library(purrr)
#' resp <- kitm03$responses |>
#'   filter(domain == "lan", wave_m <= 12) |>
#'   kits_resp()
#' item_lan <- kits_item(resp, scale = "lan M03")
#' resp |>
#'   split(~wave_m) |>
#'   map(\(r) kits_marginal_rel(r, item_lan)) |>
#'   list_rbind(names_to = "wave_m")
#' @export
kits_marginal_rel <- function(data, item, ...) {
  no_extra_args(..., fun = "kits_marginal_rel")
  call <- call_text(sys.call())
  resp <- resp_long(data, gaps = FALSE)
  parms <- param_frame(item)
  need_items(resp, parms)
  persons <- add_wle(person_sets(resp, parms), parms)
  abort_if(nrow(persons) < 3, "`data` needs at least 3 persons for a marginal reliability.")
  dist <- latent_normal(resp, parms, persons)
  mu <- dist[["mean"]]
  sigma <- dist[["sd"]]
  patterns <- summarise(persons, n = n(), .by = set)
  rel <- marginal_rel_of(mu, sigma, parms, map(patterns$set, set_items))
  marginal <- sum(patterns$n * rel) / sum(patterns$n)
  bechger <- bechger_rel_of(mu, sigma, parms, map(patterns$set, set_items), patterns$n)
  var_wle <- stats::var(persons$theta)
  out <- data.frame(n = nrow(persons), n_items = length(unique(resp$item_id)), n_patterns = nrow(patterns),
                    mean = mu, sd = sigma, marginal = marginal, bechger = bechger, var_wle = var_wle,
                    error_var = (1 - bechger) * var_wle,
                    zero = mean(persons$raw == 0), perfect = mean(persons$raw == persons$raw_max),
                    converged = dist[["convergence"]] == 0)
  out <- kits_table(out, "kits_marginal_rel")
  attr(out, "scale") <- beta_scale_of(item)
  attr(out, "diagnostics") <- marginal_rel_diagnostics(out)
  settings <- list(scale = beta_scale_of(item),
                   distribution = "normal, mean and SD by MML with the item parameters fixed (121-point grid)",
                   marginal = "the conditional reliability integrated over mean +/- 10 SD (midpoint rule, 201 points)",
                   bechger = "801-point grid over mean +/- 8 SD; WLE by raw score, P(r | theta) by Lord-Wingersky")
  attr(out, "info") <- make_info(call, settings, data_fingerprint(resp),
                                 item_data = source_of(item))
  out
}

# 題目組合的邊際信度：sigma^2 I / (sigma^2 I + 1) 在 N(mu, sigma^2) 上的積分（I 是這些題的測驗訊息）。
# items 是一組題（字串向量）或很多組（list），回傳每組一個數。
# 積分用固定的格點：mu +/- 10 sigma 切 201 段的中點法（TMB::SR() 的做法）。被積函數平滑、兩端趨近 0，
# 中點法的誤差很小：635 個組合和 integrate(rel.tol = 1e-10) 最多差 2e-14。每題在格點上的 Var 只算一次，
# 所有組合一起用「組合 x 題」的 0/1 矩陣加起來（以前每個組合各做一次 integrate()）
marginal_rel_of <- function(mu, sigma, parms, items) {
  sets <- if (is.list(items)) items else list(items)
  br <- seq(mu - 10 * sigma, mu + 10 * sigma, length.out = 202)
  theta <- utils::head(br, -1) + diff(br) / 2
  w <- diff(br) * stats::dnorm(theta, mu, sigma)
  betas <- betas_by_item(parms)
  used <- unique(unlist(sets))
  V <- do.call(rbind, map(betas[used], \(beta) algo_pcm(theta, beta)$Var))   # 題 x 格點
  A <- matrix(vapply(sets, \(s) used %in% s, logical(length(used))), ncol = length(used), byrow = TRUE)
  info <- A %*% V
  s2 <- sigma^2
  drop((s2 * info / (s2 * info + 1)) %*% w)
}

# WLE 本身的信度 rho_B（Bechger et al., 2003, 式 10-14）：真分數 T = E[WLE | theta, 題目組合]，
#   rho_B = Var(T) / (Var(T) + E[Var(WLE | theta, 題目組合)])。
# 每個題目組合：每個原始分的 WLE（algo_jme()）和 P(r | theta)（algo_lw()），在 N(mu, sigma^2) 的格點上取動差；
# 幾個題目組合時，T 的變異數用混合分配（權重是人數）
bechger_rel_of <- function(mu, sigma, parms, sets, n) {
  z <- seq(-8, 8, length.out = 801)
  w <- stats::dnorm(z) / sum(stats::dnorm(z))
  theta <- mu + sigma * z
  betas <- betas_by_item(parms)
  # 所有組合的 WLE 一次算（algo_jme() 一次），每題在格點上的類別機率也只算一次
  top <- map_dbl(sets, \(items) sum(lengths(betas[items])))
  of_set <- rep(seq_along(sets), top + 1)
  raw <- unlist(map(top, \(t) 0:t))
  wle_of <- split(algo_jme(betas, raw, sets[of_set])$theta, of_set)
  P_of <- map(betas[unique(unlist(sets))], \(beta) algo_pcm(theta, beta)$P)
  dist_of <- lw_of_sets(P_of, sets, length(theta))   # 每個組合 P(r | theta)，格點 x 原始分
  moments <- map(seq_along(sets), \(j) {
    wle <- wle_of[[j]]
    p <- dist_of[[j]]
    t <- as.vector(p %*% wle)                       # E[WLE | theta]
    c(m1 = sum(w * t), m2 = sum(w * t^2), err = sum(w * (as.vector(p %*% wle^2) - t^2)))
  })
  m <- do.call(rbind, moments)
  share <- n / sum(n)
  var_true <- sum(share * m[, "m2"]) - sum(share * m[, "m1"])^2
  var_true / (var_true + sum(share * m[, "err"]))
}

# 很多題目組合的 Lord-Wingersky：組合之間共用前面相同的題。題目照出現在幾個組合裡排序（多的先乘），
# 組合照這個順序的題目序列排成字典順序，依序走一遍：和前一個組合相同的前綴留在堆疊上，只乘不同的題。
# 20 題、600 個組合時，乘法從約 10,500 次降到約 3,000 次；堆疊最多和題數一樣深，所以記憶體不增加。
# 乘的順序和 lw_of_probs() 不同，所以結果只差捨入誤差。回傳的 list 和 sets 同順序
lw_of_sets <- function(probs, sets, n_theta) {
  freq <- table(unlist(sets))
  order_items <- names(freq)[order(-as.vector(freq), names(freq))]
  seqs <- map(sets, \(s) match(order_items[order_items %in% s], order_items))
  key <- map_chr(seqs, \(x) paste(sprintf("%04d", x), collapse = " "))
  out <- vector("list", length(sets))
  stack <- list(matrix(1, n_theta, 1))   # stack[[d + 1]]：前 d 題乘起來
  prev <- integer(0)
  for (j in order(key, method = "radix")) {
    s <- seqs[[j]]
    n_common <- 0
    while (n_common < min(length(s), length(prev)) && s[n_common + 1] == prev[n_common + 1]) n_common <- n_common + 1
    stack <- stack[seq_len(n_common + 1)]
    for (d in seq_along(s)[seq_along(s) > n_common]) {
      p <- probs[[order_items[s[d]]]]
      stack[[d + 1]] <- poly_times(stack[[d]], map(seq_len(ncol(p)), \(k) p[, k]))
    }
    out[[j]] <- stack[[length(s) + 1]]
    prev <- s
  }
  out
}

# 診斷：0 分、滿分超過 15%（常態的能力分配不合），以及 mu、sigma 沒有收斂
marginal_rel_diagnostics <- function(x) {
  share <- function(v, what) {
    diag_flag(paste("share of", what), 100 * v, v > 0.15, "note",
              sprintf("%.1f%% %s scores (above 15%%): the normal ability distribution fits badly, so the marginal reliability is rough",
                      100 * v, what),
              sprintf("%.1f%% %s scores", 100 * v, what))
  }
  diag_table(list(
    share(x$zero, "zero"), share(x$perfect, "perfect"),
    diag_flag("convergence", as.numeric(x$converged), !x$converged, "warn",
              "the estimate of the ability mean and SD did not converge", "converged")
  ))
}
