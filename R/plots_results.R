#' @include style.R
NULL

# autoplot() 的方法（ggplot2）：校準的類別機率、性別 DIF、題目適配、偏移、篩波次。
# 換一種圖用 type =（第一個是預設），選題用 items =（題號）。

# 要畫的題：items 是題號；沒給時全部
pick_items <- function(all, items) {
  if (is.null(items)) {
    return(all)
  }
  abort_if(!is.character(items) || length(items) == 0, "`items` must be item ids, e.g. items = c(\"a1\", \"a2\").")
  miss <- setdiff(items, all)
  abort_if(length(miss) > 0, "Item(s) not in the result: ", paste(utils::head(miss, 10), collapse = ", "), ".")
  intersect(all, items)
}

#' @rdname kits_item
#' @param type What `autoplot()` draws (ggplot2): `"category"` (the default; the probability of
#'   each score against theta, one panel per item), `"expected"` (the expected score of each item),
#'   `"wright"` (a Wright map; needs `scores`, on the scale of the thresholds; needs patchwork),
#'   `"fit"` (`x$itemfit`) or `"observed"` (needs `data`: the share of children who pass each item
#'   against their theta, one line per group, in bins of 0.5 logits with at least 10 children; the
#'   ticks at the top are the thetas of those who pass, at the bottom of those who fail; dashed:
#'   the model; bottom right: infit and outfit of `summary(x, data = )$fit` on `data`). The data of
#'   each plot is `as.data.frame(x, what = type)`.
#' @param scores For `type = "wright"`: the scores of the children ([kits_subj()], or a data.frame
#'   with `theta`). For `type = "observed"`: optional, a data.frame with `visit_id` and `theta` on
#'   the scale of the betas; by default `kits_subj(data, x)`.
#' @param data For `type = "observed"`: the responses (as in [kits_item()]).
#' @param group For `type = "observed"`: the groups, one line each, as in [kits_dif()] (for
#'   example `"wave"`, `"sex"` or one value per row of `data`); by default one line.
#' @param step For `type = "observed"`: pass is `item_score >= step`, as in `as.data.frame(item, what = "table")`
#'   (one number, or numbers named by item).
#' @param persons For `type = "observed"`: optional data.frame with `visit_id` and the column named
#'   by `group`, as in [kits_dif()].
#' @param items Which items to draw (item ids); by default all of them, or the first 9 when there
#'   are more (with a message).
#' @param theta The grid of theta (on the calibration scale); by default the range of the thresholds
#'   plus 3 logits on each side.
#' @examples
#'
#' # Plots (ggplot2): the probability of each score of each item
#' library(ggplot2)
#' autoplot(item)
#' autoplot(item, items = c("a1", "a2"))
#' # The expected score of each item
#' autoplot(item, type = "expected")
#' # A Wright map: the children beside the thresholds (needs patchwork)
#' if (requireNamespace("patchwork", quietly = TRUE)) {
#'   autoplot(item, type = "wright", scores = kits_subj(X, item))
#' }
#' # Item fit: infit and outfit of each item (x$itemfit)
#' autoplot(item, type = "fit")
#' # Observed share passing against theta, by a group, beside the model (dashed)
#' autoplot(item, type = "observed", data = X, group = rep(c("a", "b"), length.out = nrow(X)))
#' @exportS3Method ggplot2::autoplot
autoplot.kits_item <- function(object, type = c("category", "expected", "wright", "fit", "observed"),
                               items = NULL, theta = NULL, scores = NULL, data = NULL, group = NULL,
                               step = 1, persons = NULL, ...) {
  need_ggplot(patchwork = identical(type, "wright"))
  x <- object
  type <- match_option(type, ITEM_PLOT_TYPES, "type")
  if (type == "observed") {
    return(item_observed_plot(x, items, data, group, step, persons, scores))
  }
  if (type == "wright") {
    return(item_wright_plot(x, items, scores))
  }
  if (type == "fit") {
    return(item_fit_plot(x, items))
  }
  parms <- param_frame(x)
  shown <- pick_items(sort(unique(parms$item_id)), items)
  if (is.null(items) && length(shown) > 9) {
    kits_inform("Drawing the first 9 of ", length(shown), " items; choose others with `items =`.",
                class = "kits_message_data")
    shown <- shown[1:9]
  }
  d <- item_plot_data(x, type, items = shown, theta = theta)   # as.data.frame(x, what = type)
  d$item_id <- factor(d$item_id, levels = shown)
  x_title <- sprintf("theta (%s)", scale_label(beta_scale_of(x)))
  if (type == "expected") {
    return(draw_item_expected(d, x_title))
  }
  draw_item_category(d, x_title)
}

# 校準的圖的種類（autoplot(item, type = ) 和 as.data.frame(item, what = ) 共用）
ITEM_PLOT_TYPES <- c("category", "expected", "wright", "fit", "observed")

# 校準的圖的資料（as.data.frame(item, what = )）：和 autoplot(item, type = ) 畫的數字相同；題目預設全部（不限 9 題）
item_plot_data <- function(x, what, items = NULL, theta = NULL, scores = NULL, data = NULL, group = NULL, step = 1,
                           persons = NULL, ...) {
  if (what == "fit") {
    abort_if(is.null(x$itemfit), "This calibration has no item fit (x$itemfit is NULL; see summary(x)).")
    d <- drop_table_class(as.data.frame(x$itemfit))
    return(d[d$item_id %in% pick_items(d$item_id, items), , drop = FALSE])
  }
  if (what == "wright") {
    abort_if(is.null(scores) || !is.data.frame(scores) || !"theta" %in% names(scores),
             "what = \"wright\" needs the children: as.data.frame(item, what = \"wright\", scores = scores).")
    need_same_scale(scale_of(x), scale_of(scores),
                    sprintf("The scores are on scale %s, the thresholds on %s; ", scale_of(scores), scale_of(x)),
                    "convert one of them first.")
    thr <- as.data.frame(x$thresholds)
    thr <- thr[thr$item_id %in% pick_items(unique(thr$item_id), items), , drop = FALSE]
    return(rbind(data.frame(kind = "threshold", item_id = thr$item_id, item_score = as.integer(thr$item_score),
                            value = thr$thr),
                 data.frame(kind = rep("person", length(scores$theta)), item_id = NA_character_,
                            item_score = NA_integer_, value = scores$theta)))
  }
  if (what == "observed") {
    return(item_observed_data(x, items, data, group, step, persons, scores))
  }
  parms <- param_frame(x)
  shown <- pick_items(sort(unique(parms$item_id)), items)
  if (is.null(theta)) theta <- seq(min(parms$beta) - 3, max(parms$beta) + 3, by = 0.05)
  abort_if(!is.numeric(theta) || length(theta) < 2 || any(!is.finite(theta)),
           "`theta` must be a grid of at least 2 finite numbers.")
  beta_of <- betas_by_item(parms)
  rows <- lapply(shown, \(it) {
    pc <- algo_pcm(theta, beta_of[[it]])
    if (what == "expected") {
      return(data.frame(item_id = it, theta = theta, expected = pc$E))
    }
    data.frame(item_id = it, theta = rep(theta, ncol(pc$P)), item_score = rep(seq_len(ncol(pc$P)) - 1L, each = length(theta)),
               p = as.vector(pc$P))
  })
  do.call(rbind, rows)
}

# 實際的通過率（type = "observed" 的點）：每題、每組、每段 0.5 logit 至少 10 人
item_observed_data <- function(x, items, data, group, step, persons, scores) {
  abort_if(is.null(data), "what = \"observed\" needs the responses: as.data.frame(item, what = \"observed\", data = X).")
  need_pass_step(step)
  d <- observed_data(x, data, group, persons, scores)
  beta_of <- betas_by_item(param_frame(x))
  shown <- pick_items(intersect(names(beta_of), unique(d$item_id)), items)
  unknown <- setdiff(names(step), names(beta_of))
  abort_if(length(unknown) > 0, "`step` names item(s) not in the parameters: ", some_ids(unknown, 10), ".")
  observed_points(d, shown, step)
}

# 一段的通過率：每題、每組、每段 0.5 logit，至少 OBS_MIN_N 人才留
observed_points <- function(d, shown, step) {
  d |>
    filter(item_id %in% shown) |>
    mutate(step = step_of(item_id, step), pass = item_score >= step, bin = (floor(theta / OBS_BIN) + 0.5) * OBS_BIN) |>
    summarise(n = n(), n_pass = sum(pass), theta = mean(theta), .by = c(item_id, group, step, bin)) |>
    filter(n >= OBS_MIN_N) |>
    mutate(pct = 100 * n_pass / n) |>
    arrange(match(item_id, shown), group, bin) |>
    select(item_id, group, step, bin, theta, n, n_pass, pct) |>
    as.data.frame()
}

# Wright map：孩子的分數和門檻要在同一條量尺上（兩邊都有記錄時檢查）
item_wright_plot <- function(x, items, scores) {
  abort_if(is.null(scores) || !is.data.frame(scores) || !"theta" %in% names(scores),
           "A Wright map needs the children: autoplot(item, type = \"wright\", scores = scores).")
  thr_scale <- scale_of(x)
  need_same_scale(thr_scale, scale_of(scores),
                  sprintf("The scores are on scale %s, the thresholds on %s; ", scale_of(scores), thr_scale),
                  "convert one of them first.")
  thresholds <- as.data.frame(x$thresholds)
  shown <- pick_items(unique(thresholds$item_id), items)
  wright_plot(thresholds[thresholds$item_id %in% shown, , drop = FALSE], scores$theta)
}

# 題目適配的圖：x$itemfit 畫成 autoplot(kits_itemfit()) 的圖；算不出來（NULL）或舊的物件時停下來
item_fit_plot <- function(x, items) {
  abort_if(is.null(x$itemfit), "This calibration has no item fit (x$itemfit is NULL; see summary(x)). ",
           "Compute it on data with summary(x, data = d, type = \"fit\")$fit, then autoplot() it.")
  autoplot.kits_itemfit(x$itemfit, items = items)
}

# 類別的顏色：0 分灰色，再來藍、橘、綠……
CATEGORY_COLS <- c(PAL$gray, PAL$blue, PAL$orange, "#009E73", "#CC79A7", "#E69F00", "#56B4E9",
                   PAL$black)

# 類別機率曲線（autoplot(item)、autoplot(kits_pcm_prob)）：d 是 item_id、theta、item_score、p；
# 每個分數一條線（灰、藍、橘……），一題一格（facet = FALSE 時只有一格）
draw_item_category <- function(d, x_title, title = LAB$title_item_curves, y_title = LAB$prob, facet = TRUE) {
  force(d)
  scores <- sort(unique(d$item_score))
  d$score <- factor(sprintf("Score %d", d$item_score), levels = sprintf("Score %d", scores))
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$theta, .data$p, colour = .data$score)) +
    ggplot2::geom_line(linewidth = LW$main) +
    ggplot2::scale_colour_manual(values = stats::setNames(cycle_cols(length(scores), CATEGORY_COLS),
                                                          levels(d$score)), name = NULL) +
    ggplot2::coord_cartesian(ylim = c(0, 1)) +
    ggplot2::labs(x = x_title, y = y_title, title = title)
  if (facet) p <- p + ggplot2::facet_wrap("item_id", ncol = 3)
  p
}

# 每題的期望分數：一題一條線，在同一格
draw_item_expected <- function(d, x_title) {
  force(d)
  ggplot2::ggplot(d, ggplot2::aes(.data$theta, .data$expected, colour = .data$item_id)) +
    ggplot2::geom_line(linewidth = LW$main) +
    ggplot2::scale_colour_manual(values = cycle_cols(nlevels(d$item_id)), name = NULL) +
    ggplot2::labs(x = x_title, y = LAB$expected_item, title = LAB$title_item_expected)
}

# 實際的通過率對 theta（D-score 書的等化組經驗曲線）：一題一格、一組一條線，虛線是模型的 P(X >= step)。
# theta 分成 0.5 logit 一段，一段至少 10 人才畫；上方的短線是通過的人的 theta，下方是沒通過的。
OBS_BIN <- 0.5
OBS_MIN_N <- 10

item_observed_plot <- function(x, items, data, group, step, persons, scores) {
  layers <- item_observed_layers(x, items, data, group, step, persons, scores)
  draw_item_observed(layers, sprintf("theta (%s)", scale_label(beta_scale_of(x))))
}

# type = "observed" 畫的四樣東西（內部用；kitsUI 自己畫互動圖時也可以用）：
# points（每組每段的通過率，as.data.frame(x, what = "observed") 的列）、model（模型的 P(X >= step)，100 倍）、
# ticks（上下的短線：通過與否和 theta 取到 0.05，重複的只留一次）、fit（每題的 infit、outfit；算不出來時沒有列），
# 和 levels（組的順序）、label（組的名字）。沒給 items 而且題多於 9 時只留前 9 題（說一聲）
item_observed_layers <- function(x, items, data, group, step, persons, scores) {
  abort_if(is.null(data), "type = \"observed\" needs the responses: ",
           "autoplot(item, type = \"observed\", data = X).")
  need_pass_step(step)
  d <- observed_data(x, data, group, persons, scores)
  beta_of <- betas_by_item(param_frame(x))
  shown <- pick_items(intersect(names(beta_of), unique(d$item_id)), items)
  if (is.null(items) && length(shown) > 9) {
    kits_inform("Drawing the first 9 of ", length(shown), " items; choose others with `items =`.",
                class = "kits_message_data")
    shown <- shown[1:9]
  }
  unknown <- setdiff(names(step), names(beta_of))
  abort_if(length(unknown) > 0, "`step` names item(s) not in the parameters: ",
           some_ids(unknown, 10), ".")
  too_high <- shown[step_of(shown, step) > lengths(beta_of[shown])]
  abort_if(length(too_high) > 0, "`step` is above the highest step of item(s) ",
           some_ids(too_high, 10), ".")
  levels <- attr(d, "levels")
  label <- attr(d, "label")
  points <- observed_points(d, shown, step)
  d <- d[d$item_id %in% shown, , drop = FALSE]
  d$pass <- d$item_score >= step_of(d$item_id, step)
  ticks <- distinct(data.frame(item_id = d$item_id, group = d$group, pass = d$pass, theta = round(d$theta / 0.05) * 0.05))
  # 適配算不出來時（例如題太少）不寫適配
  fit <- tryCatch(as.data.frame(kits_itemfit(data, x)), error = \(e) NULL)
  fit <- if (is.null(fit)) data.frame(item_id = character(), infit = double(), outfit = double()) else
    fit[fit$item_id %in% shown, c("item_id", "infit", "outfit"), drop = FALSE]
  theta <- seq(floor(min(d$theta)), ceiling(max(d$theta)), by = 0.05)
  model <- do.call(rbind, lapply(shown, \(it) {
    P <- algo_pcm(theta, beta_of[[it]])$P
    data.frame(item_id = it, theta = theta, pct = 100 * rowSums(P[, -seq_len(step_of(it, step)), drop = FALSE]))
  }))
  panel <- stats::setNames(ifelse(step_of(shown, step) > 1, sprintf("%s (score >= %d)", shown, step_of(shown, step)),
                                  shown), shown)
  list(points = points, model = model, ticks = ticks, fit = fit, levels = levels, label = label, panel = panel)
}

draw_item_observed <- function(layers, x_title) {
  force(layers)
  panel_of <- \(d) factor(layers$panel[d$item_id], levels = unname(layers$panel))
  group_of <- \(d) factor(d$group, levels = layers$levels)
  pts <- layers$points
  pts$panel <- panel_of(pts)
  pts$group <- group_of(pts)
  model <- layers$model
  model$panel <- panel_of(model)
  model$line <- LAB$model
  ticks <- layers$ticks
  ticks$panel <- panel_of(ticks)
  ticks$group <- group_of(ticks)
  ticks$y <- ifelse(ticks$pass, 104, -4)
  fit <- layers$fit
  fit$panel <- panel_of(fit)
  fit$text <- sprintf("infit %.2f\noutfit %.2f", fit$infit, fit$outfit)
  cols <- stats::setNames(group_colours(length(layers$levels)), layers$levels)
  ggplot2::ggplot() +
    ggplot2::geom_line(ggplot2::aes(.data$theta, .data$pct, linetype = .data$line), data = model, colour = PAL$gray,
                       linewidth = LW$main) +
    ggplot2::scale_linetype_manual(values = stats::setNames("dashed", LAB$model), name = NULL) +
    ggplot2::geom_point(ggplot2::aes(.data$theta, .data$y, colour = .data$group), data = ticks, shape = "|",
                        size = 2.5, alpha = 0.6, show.legend = FALSE) +
    ggplot2::geom_line(ggplot2::aes(.data$theta, .data$pct, colour = .data$group), data = pts, linewidth = LW$main) +
    ggplot2::geom_point(ggplot2::aes(.data$theta, .data$pct, colour = .data$group), data = pts, size = 1.5) +
    ggplot2::geom_text(ggplot2::aes(x = Inf, y = 6, label = .data$text), data = fit, hjust = 1.05, vjust = 0,
                       size = 2.8) +
    ggplot2::scale_colour_manual(values = cols, name = layers$label, drop = FALSE) +
    ggplot2::scale_y_continuous(breaks = seq(0, 100, 20)) +
    ggplot2::coord_cartesian(ylim = c(-9, 109)) +
    ggplot2::facet_wrap("panel", ncol = 3) +
    ggplot2::labs(x = x_title, y = LAB$pass_pct, title = sprintf(LAB$title_item_observed, layers$label))
}

# 長格式的作答，每列接上組和 theta（沒有組或 theta 的列不用）
observed_data <- function(x, data, group, persons, scores) {
  resp <- resp_long(data, gaps = FALSE)
  if (is.null(scores)) {
    scores <- subj_theta(resp, param_frame(x))   # 只要 theta：kits_subj() 的 WLE，不算個人適配
  } else {
    abort_if(!is.data.frame(scores) || !all(c("visit_id", "theta") %in% names(scores)),
             "`scores` must be a data.frame with `visit_id` and `theta`, ",
             "e.g. kits_subj(data, item).")
    need_same_scale(beta_scale_of(x), scale_of(scores),
                    sprintf("The scores are on scale %s, the betas on %s; ", scale_of(scores),
                            beta_scale_of(x)), "use kits_subj(data, item).")
  }
  sp <- if (is.null(group)) {
    all <- LAB$all_children
    list(group = rep(all, nrow(resp)), levels = all, label = "all children")
  } else {
    lrt_split(group, data, resp, persons)
  }
  d <- as.data.frame(resp)[c("visit_id", "item_id", "item_score")]
  d$group <- sp$group
  d$theta <- scores$theta[match(d$visit_id, scores$visit_id)]
  lrt_n_na(d)   # 沒有組的人次說一聲
  d <- filter(d, !is.na(group), !is.na(theta), !is.na(item_score))
  abort_if(nrow(d) == 0, "No responses with both a group and a theta.")
  structure(d, levels = sp$levels[sp$levels %in% d$group], label = sp$label)
}

# 組的顏色：6 組以內照 COL_MANY；更多組（例如波次）從藍經灰到橘，照組的順序
group_colours <- function(n) {
  if (n <= length(COL_MANY)) COL_MANY[seq_len(n)] else
    grDevices::colorRampPalette(c(PAL$blue, PAL$gray, PAL$orange))(n)
}


#' @rdname kits_dif
#' @param type What `autoplot()` draws (ggplot2): `"items"` (the default with two groups; each
#'   item's `dif` with its 95% CI, beyond +/- `cut` in colour) or `"steps"` (the graphical model
#'   check, the default with more groups: with two groups the beta of each step in the second group
#'   against the first, orange beyond Wald |z| 1.96; with more groups one panel per group against
#'   the joint calibration; the points are `as.data.frame(x, what = "steps")`).
#' @param items Which items to draw (item ids); by default all of them.
#' @param cut For `type = "items"`: the size of DIF highlighted (logits; default `0.64`).
#' @param ref For `type = "items"`: optional secondary reference line (logits; default `0.43`,
#'   drawn as dotted lines at `+/- ref`; set `NULL` to omit).
#' @examples
#'
#' # Each item with its 95% CI; beyond +/- cut in colour; then each step in both groups
#' library(ggplot2)
#' autoplot(dif)
#' autoplot(dif, type = "steps")
#' @exportS3Method ggplot2::autoplot
autoplot.kits_dif <- function(object, type = c("items", "steps"), items = NULL, cut = 0.64, ref = 0.43, ...) {
  need_ggplot()
  x <- object
  if (identical(type, c("items", "steps")) && is.null(x$groups)) type <- "steps"
  type <- match_option(type, c("items", "steps"), "type")
  if (type == "steps") {
    return(dif_steps_plot(x, items))
  }
  abort_if(is.null(x$groups), "type = \"items\" needs the item DIF of two groups; use type = \"steps\".")
  need_dif_cut(cut)
  if (!is.null(ref)) need_dif_cut(ref, "ref")
  show_ref <- !is.null(ref) && !isTRUE(all.equal(ref, cut))
  title <- if (show_ref) {
    gg_text(sprintf(LAB$title_dif_ref, x$groups$ref, x$groups$focal, ref, cut))
  } else {
    gg_text(sprintf(LAB$title_dif, x$groups$ref, x$groups$focal, cut))
  }
  d <- dif_items_plot_data(x, pick_items(x$items$item_id, items), cut)
  draw_dif_items(d, cut, title, ref = if (show_ref) ref else NULL)
}

# 每題 DIF 的圖的資料（內部用）：as.data.frame(dif) 的這些題，照 dif 排，加上 side（up、down、none：
# 超過 +cut 對 focal 組有利、低於 -cut 對 ref 組有利、在 cut 之內）、legend（圖例的字）、lower、upper（95% CI）
dif_items_plot_data <- function(x, shown, cut) {
  focal <- x$groups$focal
  ref <- x$groups$ref
  labels <- dif_labels(focal, ref)
  d <- as.data.frame(x$items)
  d <- d[d$item_id %in% shown, , drop = FALSE]
  side <- names(labels)[match(dif_direction(d$dif, cut, focal, ref), labels)]
  d$side <- ifelse(is.na(side), "none", side)
  legend <- c(up = sprintf("Favors %s (> %g)", focal, cut), down = sprintf("Favors %s (< -%g)", ref, cut),
              none = "Within the cut")
  d$legend <- factor(legend[d$side], levels = legend[intersect(c("up", "down", "none"), d$side)])
  d$lower <- d$dif - 1.96 * d$se
  d$upper <- d$dif + 1.96 * d$se
  d <- d[order(d$dif), , drop = FALSE]
  d$item_id <- factor(d$item_id, levels = d$item_id)
  rownames(d) <- NULL
  drop_table_class(d)
}

draw_dif_items <- function(d, cut, title, ref = NULL) {
  force(d)
  cols <- stats::setNames(c(up = PAL$orange, down = PAL$blue, none = PAL$gray)[
    vapply(levels(d$legend), \(l) d$side[match(l, as.character(d$legend))], "")], levels(d$legend))
  if (!is.null(ref)) {
    v_x <- c(-cut, -ref, 0, ref, cut)
    v_lt <- c("dashed", "dotted", "solid", "dotted", "dashed")
  } else {
    v_x <- c(-cut, 0, cut)
    v_lt <- c("dashed", "solid", "dashed")
  }
  ggplot2::ggplot(d, ggplot2::aes(.data$dif, .data$item_id, colour = .data$legend)) +
    ggplot2::geom_vline(xintercept = v_x, colour = PAL$gray, linewidth = LW$thin,
                        linetype = v_lt) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$lower, xmax = .data$upper), width = 0, orientation = "y",
                           na.rm = TRUE) +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::scale_colour_manual(values = cols, name = NULL) +
    ggplot2::labs(x = LAB$dif_axis, y = LAB$item, title = title)
}

# 圖形的模型檢查的點（as.data.frame(dif, what = "steps") 也用）：兩組時一張表（第二組對第一組），
# 多組時每組一張（這組對全部一起的校準）。欄：group、against、step、x、x_se、y、y_se、z、flag（|z| > 1.96）
dif_steps_points <- function(x, shown) {
  full <- as.data.frame(x$full)
  steps <- as.data.frame(x$group_steps)
  steps <- steps[steps$item_id %in% shown, ]
  groups <- x$lrtest$groups$group
  step_id <- function(d) sprintf("%s:%s", d$item_id, d$item_score)   # 沒有列時是空的（不是 ":"）
  if (length(groups) == 2) {
    d <- as.data.frame(x$steps)
    d <- d[d$item_id %in% shown, ]
    s1 <- steps[steps$group == groups[1], ]
    s2 <- steps[steps$group == groups[2], ]
    j1 <- match(step_id(d), step_id(s1))
    j2 <- match(step_id(d), step_id(s2))
    pts <- data.frame(group = rep(groups[2], nrow(d)), against = rep(groups[1], nrow(d)), step = step_id(d),
                      x = s1$beta[j1], x_se = s1$se[j1], y = s2$beta[j2], y_se = s2$se[j2], z = d$z,
                      flag = abs(d$z) > 1.96)
    return(stats::setNames(list(pts), groups[2]))
  }
  pts <- map(groups, \(g) {
    s <- steps[steps$group == g, ]
    j <- match(step_id(s), step_id(full))
    data.frame(group = rep(g, nrow(s)), against = rep("joint", nrow(s)), step = step_id(s), x = full$beta[j],
               x_se = full$se[j], y = s$beta, y_se = s$se) |>
      mutate(z = (y - x) / y_se, flag = abs(z) > 1.96)
  })
  stats::setNames(pts, groups)
}

# 圖形的模型檢查：兩組是組對組（|Wald z| > 1.96 橘），多組是每組對全部一起的校準，一組一格
dif_steps_plot <- function(x, items) {
  shown <- pick_items(unique(as.data.frame(x$full)$item_id), items)
  groups <- x$lrtest$groups$group
  pts <- dif_steps_points(x, shown)
  two <- length(groups) == 2
  d <- do.call(rbind, unname(pts))
  if (two) {
    flags <- c("|Wald z| <= 1.96", "|Wald z| > 1.96")
    axes <- c(paste("Beta in group", groups[1]), paste("Beta in group", groups[2]))
    title <- sprintf(paste0("Graphical model check: beta in group %s against group ",
                            "%s\nbars = +/- 1.96 SE; gray line = identity"), groups[2], groups[1])
  } else {
    flags <- c("Within 1.96 SE of the joint beta", "Beyond 1.96 SE")
    axes <- c("Beta, joint calibration", "Beta, group")
    title <- paste0("Graphical model check: each group against the joint calibration\n",
                    "bars = +/- 1.96 SE; gray line = identity")
  }
  d$kind <- factor(flags[ifelse(d$flag %in% TRUE, 2, 1)], levels = flags)
  d$panel <- factor(paste("Group", d$group), levels = paste("Group", groups[if (two) 2 else seq_along(groups)]))
  draw_dif_steps(d, flags, axes, title, facet = !two)
}

draw_dif_steps <- function(d, flags, axes, title, facet) {
  force(d)
  shown <- flags[flags %in% d$kind]
  cols <- stats::setNames(c(PAL$blue, PAL$orange), flags)
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_abline(intercept = 0, slope = 1, colour = PAL$gray, linewidth = LW$main) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$x - 1.96 * .data$x_se, xmax = .data$x + 1.96 * .data$x_se,
                                        colour = .data$kind), width = 0, orientation = "y", na.rm = TRUE) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$y - 1.96 * .data$y_se, ymax = .data$y + 1.96 * .data$y_se,
                                        colour = .data$kind), width = 0, na.rm = TRUE) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$kind, shape = .data$kind), size = 2, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = cols[shown], name = NULL) +
    ggplot2::scale_shape_manual(values = stats::setNames(c(16, 4), flags)[shown], name = NULL) +
    ggplot2::labs(x = axes[1], y = axes[2], title = title)
  if (facet) p <- p + ggplot2::facet_wrap("panel", scales = "free")
  p
}


#' @noRd
#' @param object A `kits_itemfit`.
#' @param type What `autoplot()` draws: `"both"` (the default; infit and outfit), `"infit"` or
#'   `"outfit"`.
#' @param items Which items to draw (item ids); by default all of them.
#' @param range The acceptable range of the mean squares, shaded (default 0.6 to 1.4); the points
#'   are coloured by the flag against it (circles infit, squares outfit).
#' @exportS3Method ggplot2::autoplot
autoplot.kits_itemfit <- function(object, type = c("both", "infit", "outfit"), items = NULL,
                                  range = c(0.6, 1.4), ...) {
  need_ggplot()
  type <- match_option(type, c("both", "infit", "outfit"), "type")
  abort_if(!is.numeric(range) || length(range) != 2 || any(!is.finite(range)) || range[1] >= range[2],
           "`range` must be two increasing numbers, e.g. c(0.6, 1.4).")
  d <- itemfit_plot_data(object, if (type == "both") c("infit", "outfit") else type, items, range)
  draw_itemfit(d, range, sprintf(LAB$title_itemfit, itemfit_label(object), range[1], range[2]))
}

# 題目適配的圖的資料（內部用）：一列一題一種統計量（stat：infit、outfit），value，
# flag（這張圖的範圍算的：underfit、overfit、ok）；item_id 是 factor，照表的順序。值是 NA 的不留
itemfit_plot_data <- function(x, stats, items = NULL, range = c(0.6, 1.4)) {
  d <- as.data.frame(x)
  d <- d[d$item_id %in% pick_items(x$item_id, items), , drop = FALSE]
  flag <- itemfit_flag(d$infit, d$outfit, range)
  out <- do.call(rbind, lapply(stats, \(st) {
    data.frame(item_id = d$item_id, stat = st, value = d[[st]], n = d$n, flag = flag)
  }))
  out$item_id <- factor(out$item_id, levels = unique(d$item_id))
  out$stat <- factor(out$stat, levels = stats)
  out$flag <- factor(out$flag, levels = intersect(c("underfit", "overfit", "ok"), flag))
  out[!is.na(out$value) & !is.na(out$flag), , drop = FALSE]
}

draw_itemfit <- function(d, range, title) {
  force(d)
  ggplot2::ggplot(d, ggplot2::aes(.data$item_id, .data$value)) +
    ggplot2::annotate("rect", xmin = -Inf, xmax = Inf, ymin = range[1], ymax = range[2], fill = PAL$gray,
                      alpha = 0.15) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$flag, shape = .data$stat), size = 2.5) +
    ggplot2::scale_colour_manual(values = c(underfit = PAL$orange, overfit = PAL$blue, ok = PAL$gray), name = NULL,
                                 drop = TRUE) +
    ggplot2::scale_shape_manual(values = c(infit = 16, outfit = 15), name = NULL, drop = TRUE) +
    ggplot2::scale_x_discrete(drop = FALSE) +
    ggplot2::labs(x = LAB$item, y = LAB$mean_square, title = title)
}


#' @rdname kits_drift
#' @param object A `kits_drift`, for `autoplot()`.
#' @param type What `autoplot()` draws (ggplot2): `"scatter"` (the default; the new threshold of
#'   each step against the old one, with the line of the judged steps) or `"difference"` (the
#'   distance of each step from that line). The points are `as.data.frame(x, what = type)`.
#' @param items Which items to draw (item ids); by default all of them.
#' @examples
#'
#' # New against old thresholds; the steps of the drifted item in orange
#' library(ggplot2)
#' autoplot(drift)
#' autoplot(drift, type = "difference")
#' @exportS3Method ggplot2::autoplot
autoplot.kits_drift <- function(object, type = c("scatter", "difference"), items = NULL, ...) {
  need_ggplot()
  type <- match_option(type, c("scatter", "difference"), "type")
  d <- drift_plot_data(object, pick_items(object$items$item_id, items))   # as.data.frame(drift, what = type)
  looks <- data.frame(status = c("fix", "drift", "other", "not judged"),
                      name = c("Suggested to fix", "Drift (step dropped)", "Not suggested", "Not judged"),
                      col = c(PAL$blue, PAL$orange, PAL$black, PAL$gray), shape = c(16, 4, 15, 1))
  looks <- looks[looks$status %in% d$status, , drop = FALSE]
  d$legend <- factor(looks$name[match(d$status, looks$status)], levels = looks$name)
  if (type == "scatter") {
    return(draw_drift_scatter(d, drift_plot_lines(object, d), looks))
  }
  d$step <- factor(d$step, levels = unique(d$step))
  draw_drift_difference(d, looks)
}

# 偏移的圖的線（內部用）：最後的線、判斷用的線、帶子（判斷用的線 +/- band）。和 link_plot_lines() 同一個形狀：
# 一列一個端點，name（圖例的字）、kind（final、first、band）、part（帶子的上、下）、x、y。
# 1.0 以前存的 kits_drift 沒有 intercept0、slope0、band：只畫最後的線
drift_plot_lines <- function(x, d) {
  ends <- range(c(d$thr_new, d$thr_ref), na.rm = TRUE)
  out <- data.frame(name = sprintf(LAB$final_line, x$intercept, x$slope), kind = "final", part = "line",
                    x = ends, y = line_apply(x, ends))
  if (is.null(x$intercept0) || is.null(x$slope0) || is.null(x$band)) {
    return(out)
  }
  first <- x$intercept0 + x$slope0 * ends
  rbind(out,
        data.frame(name = sprintf(LAB$judging_line, x$intercept0, x$slope0), kind = "first", part = "line",
                   x = ends, y = first),
        data.frame(name = sprintf(LAB$drift_band, x$info$settings$cut), kind = "band",
                   part = rep(c("upper", "lower"), each = 2), x = c(ends, ends),
                   y = c(first + x$band, first - x$band)))
}

draw_drift_scatter <- function(d, lines, looks) {
  force(d); force(lines); force(looks)
  line_looks <- data.frame(kind = c("final", "first", "band"), col = c(PAL$black, PAL$gray, PAL$orange),
                           lty = c("solid", "dotted", "dashed"), lw = c(LW$main, LW$thin, LW$thin))
  names_of <- unique(lines[c("name", "kind")])
  line_looks <- line_looks[match(names_of$kind, line_looks$kind), , drop = FALSE]
  lines$group <- paste(lines$kind, lines$part)
  ggplot2::ggplot() +
    ggplot2::geom_line(ggplot2::aes(.data$x, .data$y, group = .data$group, colour = .data$name,
                                    linetype = .data$name, linewidth = .data$name), data = lines) +
    ggplot2::geom_point(ggplot2::aes(.data$thr_new, .data$thr_ref, colour = .data$legend, shape = .data$legend),
                        data = d, size = 2.5, na.rm = TRUE) +
    mixed_colour_scale(points = stats::setNames(looks$col, looks$name),
                       lines = stats::setNames(line_looks$col, names_of$name), shapes = looks$shape,
                       linetypes = line_looks$lty) +
    ggplot2::scale_linetype_manual(values = stats::setNames(line_looks$lty, names_of$name), guide = "none") +
    ggplot2::scale_linewidth_manual(values = stats::setNames(line_looks$lw, names_of$name), guide = "none") +
    ggplot2::scale_shape_manual(values = stats::setNames(looks$shape, looks$name), guide = "none") +
    ggplot2::labs(x = LAB$drift_new, y = LAB$drift_old, title = LAB$title_drift)
}

draw_drift_difference <- function(d, looks) {
  force(d); force(looks)
  ggplot2::ggplot(d, ggplot2::aes(.data$step, .data$resid)) +
    ggplot2::geom_hline(yintercept = 0, colour = PAL$gray, linewidth = LW$thin) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$legend, shape = .data$legend), size = 2.5, na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = stats::setNames(looks$col, looks$name), name = NULL) +
    ggplot2::scale_shape_manual(values = stats::setNames(looks$shape, looks$name), name = NULL) +
    ggplot2::labs(x = LAB$step, y = LAB$drift_resid, title = LAB$title_drift_diff)
}


#' @rdname kits_norm_screen
#' @param object A `kits_norm_screen`, for `autoplot()`.
#' @examples
#'
#' # The share at the lowest score of each wave; the waves left out in orange
#' library(ggplot2)
#' autoplot(screen)
#' @exportS3Method ggplot2::autoplot
autoplot.kits_norm_screen <- function(object, ...) {
  need_ggplot()
  d <- norm_screen_plot_data(object)
  looks <- c("In the norms" = PAL$blue, "Left out" = PAL$orange)
  draw_norm_screen(d, looks[names(looks) %in% d$legend], object$cut)
}

# 篩波次的圖的資料（內部用）：as.data.frame(screen) 加上 wave（"世代 波次" 或波次，factor 照表的順序）、legend
norm_screen_plot_data <- function(x) {
  d <- as.data.frame(x)
  has_cohort <- "cohort" %in% names(d) && !all(is.na(d$cohort))
  wave <- if (has_cohort) paste(d$cohort, d$wave_m) else as.character(d$wave_m)
  d$wave <- factor(wave, levels = unique(wave))
  d$legend <- factor(ifelse(d$normed, "In the norms", "Left out"), levels = c("In the norms", "Left out"))
  d
}

draw_norm_screen <- function(d, looks, cut) {
  force(d)
  ggplot2::ggplot(d, ggplot2::aes(.data$wave, .data$floor_pct, fill = .data$legend)) +
    ggplot2::geom_col() +
    ggplot2::geom_hline(yintercept = cut, colour = PAL$gray, linewidth = LW$thin, linetype = "dashed") +
    ggplot2::scale_fill_manual(values = looks, name = NULL, drop = TRUE) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(x = LAB$wave_axis, y = LAB$floor_pct, title = sprintf(LAB$title_screen, cut))
}
