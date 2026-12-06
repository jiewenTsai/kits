#' @include style.R
NULL

# 圖的顏色與符號（PAL、COL_MANY 在 style.R）
# DIF 的樣式照方向：up = 對 focal 組有利（橘、朝上的三角），down = 對 ref 組有利（藍、朝下）；
# 男女的標籤固定：favors girls 是 up、favors boys 是 down（和以前相同）。
# 符號是 ggplot2 有填色的形狀（21 圓、24 上三角、25 下三角、22 方）：實心是經驗的通過月齡，空心（白）是常模中位數到達的月齡
COL_DIF <- c(none = PAL$gray, up = PAL$orange, down = PAL$blue, inconsistent = PAL$black)
SHAPE_DIF <- c(none = 21, up = 24, down = 25, inconsistent = 22)
# 兩個世代：圓、方（實心）
SHAPE_TWO <- c(16, 15)

#' Age ticks for plots
#'
#' The default `age_ticks` of the plots against age: `autoplot()` of a `as.data.frame(item, what = "table")`, of a
#' [kits_norms()] by group and of a `summary(scores, by = c("cohort", "wave_m"))`.
#'
#' @format A numeric vector: 3, 6, 12, 18, 24, 36, 48, 60, 72, 84, 96.
#' @examples
#' AGE_TICKS
#' @noRd
AGE_TICKS <- c(3, 6, 12, 18, 24, 36, 48, 60, 72, 84, 96)


# 題幹的短版（內部用，給成長階梯）：拿掉括號裡的例子；中文留前 14 個字；
# 英文留前 36 個字元，在字和字之間切，切掉的加刪節號。
short_stem <- function(stem) {
  stem <- ifelse(is.na(stem), "", stem)
  stem <- trimws(gsub("[\uff08(].*$", "", stem))
  english_short <- function(x) {
    if (nchar(x) <= 36) return(x)
    paste0(sub("\\s+\\S*$", "", substr(x, 1, 36)), "\u2026")
  }
  is_zh <- grepl("[\u4e00-\u9fa5]", stem)
  ifelse(is_zh, substr(stem, 1, 14), map_chr(stem, english_short))
}


# 檢查題目表的 DIF 欄。NA 當成 "none"。
clean_dif <- function(dif) {
  dif[is.na(dif)] <- "none"
  bad <- unique(dif[!dif %in% c("none", "inconsistent") & !startsWith(dif, "favors ")])
  abort_if(length(bad) > 0, "Unknown DIF value(s): ", paste(bad, collapse = ", "),
           ". Use: none, inconsistent, or \"favors \" and a group (e.g. favors girls).")
  dif
}

# 每個 DIF 的值是哪一種樣式（none、up、down、inconsistent），照 dif_direction() 的方向：
# sides 是題目表記下的兩個標籤（up、down；kits_item_table() 的 attr "dif_labels"）。
# favors girls、favors boys 固定（up、down）；沒有記錄的其他組照名字排，第一個是 up
dif_style_keys <- function(values, sides = NULL) {
  values <- unique(values)
  keys <- stats::setNames(rep(NA_character_, length(values)), values)
  keys[values %in% c("none", "inconsistent")] <- values[values %in% c("none", "inconsistent")]
  keys[values == "favors girls"] <- "up"
  keys[values == "favors boys"] <- "down"
  if (!is.null(sides)) {
    for (k in c("up", "down")) keys[is.na(keys) & values == sides[[k]]] <- k
  }
  rest <- sort(values[is.na(keys)])
  keys[rest] <- c("up", "down", rep("up", max(0, length(rest) - 2)))[seq_along(rest)]
  keys
}

# 圖例的文字：男女和 none、inconsistent 用 LAB$dif；其他組例如 "Favors F"
dif_legend <- function(value) {
  if (value %in% names(LAB$dif)) return(LAB$dif[[value]])
  paste0(toupper(substr(value, 1, 1)), substring(value, 2))
}

# 畫的順序：none、up、down、inconsistent
dif_draw_order <- function(keys) {
  keys[order(match(keys, names(COL_DIF)), names(keys))]
}

# D 軸的範圍：有給就用；沒給就用所有格的資料算一個共同範圍（取到 10 的倍數）
shared_range <- function(values, y_range) {
  if (!is.null(y_range)) return(y_range)
  values <- values[is.finite(values)]
  abort_if(length(values) == 0, "No finite values to plot.")
  r <- range(values)
  c(floor(r[1] / 10) * 10, ceiling(r[2] / 10) * 10)
}

# 檢查領域的代碼在資料裡（domain 欄）
need_domains <- function(domains, data = NULL, arg = "data") {
  abort_if(length(domains) == 0, "`scores` is empty.")
  if (!is.null(data)) {
    none <- setdiff(domains, data$domain)
    abort_if(length(none) > 0, "No rows in `", arg, "` for domain(s): ", paste(none, collapse = ", "), ".")
  }
}

# 常模的百分位曲線變成長的表（畫線用）：一列一個月齡 x 百分位；group 分開每一段、每一格、每一個百分位
# （有 segment 欄時每段各畫一條，段和段之間不連起來）。keys 是格子的欄（例如 domain、sex），留下來
norm_lines_data <- function(norm, cols, keys = character()) {
  norm <- as.data.frame(norm)
  seg <- if ("segment" %in% names(norm)) as.character(norm$segment) else rep("all", nrow(norm))
  out <- lapply(cols, \(q) {
    d <- norm[keys]
    d$segment <- seg
    d$q <- rep(q, nrow(norm))
    d$age_m <- norm$age_m
    d$value <- norm[[q]]
    d
  })
  out <- do.call(rbind, out)
  out$q <- factor(out$q, levels = cols)
  out$group <- do.call(paste, c(unname(as.list(out[c(keys, "segment")])), list(as.character(out$q), sep = "\r")))
  out <- out[order(out$group, out$age_m), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# 百分位線的粗細和線型：P50 粗；外面的兩條（不只一條時）虛線
pct_linewidth <- function(cols) stats::setNames(ifelse(cols == "P50", LW$bold, LW$thin), cols)
pct_linetype <- function(cols, outer_dotted = TRUE) {
  outer <- if (outer_dotted && length(cols) > 1) cols[c(1, length(cols))] else character()
  stats::setNames(ifelse(cols %in% outer, "dotted", "solid"), cols)
}

# 成長曲線和題目（內部用，給 autoplot(as.data.frame(item, what = "table", norms = ), type = "growth")）：
# 一個領域一格，灰色的線是常模的 P10、P50、P90，點是題目（顏色和形狀是 DIF；實心是經驗的通過月齡）
# 畫的資料：常模 attr(table, "norm") 和題目表本身（x、D、DIF、empirical）
growth_plot <- function(norm, items, domains, age_ticks = AGE_TICKS, y_range = NULL) {
  rp <- rp_of(items)
  need_cols(norm, c("domain", "age_m", "P10", "P50", "P90"), "norm")
  need_cols(items, c("item_id", "domain", "x", "D", "empirical", "DIF", "stem", age_col(rp),
                     "age_reach"), "items")
  need_domains(domains, norm, "norm")
  items$DIF <- clean_dif(items$DIF)
  keys <- dif_draw_order(dif_style_keys(items$DIF, attr(items, "dif_labels")))
  norm <- as.data.frame(norm)
  norm <- norm[norm$domain %in% domains, , drop = FALSE]
  items <- as.data.frame(items)
  items <- items[items$domain %in% domains, , drop = FALSE]
  shared_range(c(norm$P10, norm$P90, items$D), y_range)   # 檢查：要有可以畫的值
  no_x <- items$item_id[is.na(items$x)]
  if (length(no_x) > 0) {
    kits_inform(sprintf("Not drawn (no age on the chart; harder than the highest norm median and no age at %g%% passing): ",
                        100 * rp), paste(no_x, collapse = ", "), class = "kits_message_data")
  }
  panel_of <- \(sc) factor(domain_label(sc), levels = unique(domain_label(domains)))
  lines <- norm_lines_data(norm, c("P10", "P50", "P90"), "domain")
  lines$panel <- panel_of(lines$domain)
  drawn <- items[!is.na(items$x), c("item_id", "domain", "x", "D", "DIF", "empirical"), drop = FALSE]
  drawn$panel <- panel_of(drawn$domain)
  keys <- keys[names(keys) %in% drawn$DIF]   # 圖例只列畫出來的
  drawn$legend <- factor(vapply(drawn$DIF, dif_legend, ""), levels = vapply(names(keys), dif_legend, ""))
  drawn$fill <- ifelse(drawn$empirical, unname(COL_DIF[keys[drawn$DIF]]), "#FFFFFF")
  notes <- lapply(domains, \(sc) {
    ids <- items$item_id[items$domain %in% sc & is.na(items$x)]
    if (length(ids) == 0) return(NULL)
    data.frame(panel = panel_of(sc), text = paste0(LAB$not_drawn, paste(ids, collapse = ", ")))
  })
  notes <- do.call(rbind, notes)
  title <- sprintf(LAB$title_growth, 100 * rp, if (rp != 0.5) sprintf(" (items at RP%g)", 100 * rp) else "")
  labels <- vapply(names(keys), dif_legend, "")
  styles <- list(colour = stats::setNames(unname(COL_DIF[keys]), labels), shape = stats::setNames(unname(SHAPE_DIF[keys]), labels))
  draw_growth(lines, drawn, notes, styles, age_ticks, y_range, facet = !all(is.na(domains)), title = gg_text(title))
}

draw_growth <- function(lines, drawn, notes, styles, age_ticks, y_range, facet, title) {
  force(lines); force(drawn); force(notes); force(styles)
  p <- ggplot2::ggplot() +
    ggplot2::geom_line(ggplot2::aes(.data$age_m, .data$value, group = .data$group, linewidth = .data$q),
                       data = lines, colour = PAL$gray) +
    ggplot2::scale_linewidth_manual(values = pct_linewidth(levels(lines$q)), name = NULL) +
    ggplot2::geom_point(ggplot2::aes(.data$x, .data$D, colour = .data$legend, shape = .data$legend, fill = .data$fill),
                        data = drawn, size = 2.5, stroke = 0.8) +
    ggplot2::scale_colour_manual(values = styles$colour, name = LAB$hover_dif) +
    ggplot2::scale_shape_manual(values = styles$shape, name = LAB$hover_dif,
                                guide = ggplot2::guide_legend(override.aes = list(fill = unname(styles$colour)))) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(breaks = age_ticks) +
    ggplot2::labs(x = LAB$age, y = LAB$D, title = title)
  if (!is.null(notes)) {
    p <- p + ggplot2::geom_text(ggplot2::aes(x = Inf, y = -Inf, label = .data$text), data = notes, hjust = 1.02,
                                vjust = -0.6, size = 2.8, colour = PAL$gray)
  }
  if (!is.null(y_range)) p <- p + ggplot2::coord_cartesian(ylim = y_range)
  if (facet) p <- p + ggplot2::facet_wrap("panel", ncol = 2)
  p
}

# 領域的名稱（NA 時 NA）
domain_label <- function(sc) ifelse(is.na(sc), NA_character_, lab_name("domain", sc))

# 成長階梯（內部用，給 autoplot(table, type = "ladder")）：
# 一欄一個領域，每題一條橫線在它的 D；右邊的刻度是常模中位數到達這個 D 的月齡（ladder_marks()）
ladder_plot <- function(items, columns, marks) {
  rp <- rp_of(items)
  need_cols(items, c("item_id", "domain", "column", "D", "DIF", "stem", age_col(rp), "age_reach"),
            "items")
  need_cols(marks, c("age_m", "D"), "marks")
  it <- as.data.frame(items)
  it <- it[it$column %in% columns, , drop = FALSE]
  abort_if(nrow(it) == 0, "No items in `items` have a `column` in `columns`.")
  it$DIF <- clean_dif(it$DIF)
  keys <- dif_draw_order(dif_style_keys(it$DIF, attr(items, "dif_labels")))
  labels <- vapply(names(keys), dif_legend, "")
  rungs <- data.frame(item_id = it$item_id, x = match(it$column, columns), D = it$D,
                      legend = factor(vapply(it$DIF, dif_legend, ""), levels = labels),
                      label = paste0(sprintf("%.1f", it$D), "  ", short_stem(it$stem)))
  rungs$width <- ifelse(it$DIF == "none", LW$main, LW$bold + 0.4)
  marks <- data.frame(age_m = marks$age_m, D = marks$D)
  draw_ladder(rungs, marks, stats::setNames(COL_DIF[keys], labels), columns,
              y_title = paste0(LAB$D_step, if (rp != 0.5) sprintf(", RP%g", 100 * rp) else ""))
}

draw_ladder <- function(rungs, marks, colours, columns, y_title) {
  force(rungs); force(marks); force(colours)
  n <- length(columns)
  ten <- \(l) seq(floor(l[1] / 10) * 10, ceiling(l[2] / 10) * 10, by = 10)
  ggplot2::ggplot() +
    ggplot2::geom_segment(ggplot2::aes(x = 0.5, xend = n + 0.6, y = .data$D, yend = .data$D), data = marks,
                          colour = PAL$light, linewidth = LW$thin, linetype = "dotted") +
    ggplot2::geom_text(ggplot2::aes(x = n + 0.62, y = .data$D, label = paste0(.data$age_m, LAB$month)), data = marks,
                       hjust = 0, size = 2.8, colour = PAL$gray) +
    ggplot2::geom_segment(ggplot2::aes(x = .data$x - 0.2, xend = .data$x + 0.02, y = .data$D, yend = .data$D,
                                       colour = .data$legend, linewidth = I(.data$width)), data = rungs) +
    ggplot2::geom_text(ggplot2::aes(x = .data$x + 0.05, y = .data$D, label = .data$label, colour = .data$legend),
                       data = rungs, hjust = 0, size = 2.8, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = colours, name = LAB$hover_dif, drop = TRUE) +
    ggplot2::scale_x_continuous(breaks = seq_len(n), labels = lab_name("column", columns)) +
    ggplot2::scale_y_continuous(breaks = ten) +
    ggplot2::coord_cartesian(xlim = c(0.4, n + 0.9)) +
    ggplot2::labs(x = NULL, y = y_title, title = gg_text(LAB$title_ladder))
}


# 常模的格子（內部用，給照組的常模的 autoplot()）：一列一個領域，一欄一組（facet_wrap，ncol = 組數）。
# norms 有 domain、sex 兩欄（沒有時 NA）和百分位的欄；最外面的兩條百分位畫虛線，P50 畫粗線；一組一個顏色
norm_grid_plot <- function(norms, scores, sexes, pct, age_ticks, y_range, title, y_title,
                           overlay = NULL) {
  if (is.null(scores)) scores <- unique(norms$domain)
  need_domains(scores, norms, "norms")
  norms <- as.data.frame(norms)
  empty <- expand_grid(sex = sexes, domain = scores) |>   # 領域變得最快，和錯誤訊息的順序相同
    anti_join(norms, by = c("domain", "sex"))
  abort_if(nrow(empty) > 0, "No rows in `norms` for: ", paste(empty$domain, empty$sex, collapse = ", "), ".")
  cols <- paste0("P", pct)
  shown <- norms[norms$domain %in% scores & norms$sex %in% sexes, , drop = FALSE]
  shared_range(c(shown[[cols[1]]], shown[[cols[length(cols)]]]), y_range)   # 檢查：要有可以畫的值
  grid <- expand_grid(sc = scores, sx = sexes)
  panels <- unique(norm_panel_title(grid$sc, grid$sx))
  panel_of <- \(d) factor(norm_panel_title(d$domain, d$sex), levels = panels)
  lines <- norm_lines_data(shown, cols, c("domain", "sex"))
  lines$panel <- panel_of(lines)
  group_names <- norm_group_label(sexes)
  lines$colour <- factor(norm_group_label(lines$sex), levels = group_names)
  bins <- NULL
  if (!is.null(overlay$children)) {   # 每一格是自己那一組的孩子，畫在曲線後面
    bins <- lapply(seq_len(nrow(grid)), \(i) {
      own <- overlay$children[overlay$children$domain %in% grid$sc[i] & overlay$children$sex %in% grid$sx[i], ,
                              drop = FALSE]
      b <- children_layer_data(own, overlay$persons, overlay$min_cell)
      if (nrow(b) == 0) return(NULL)
      b$panel <- factor(norm_panel_title(grid$sc[i], grid$sx[i]), levels = panels)
      b
    })
    bins <- do.call(rbind, bins)
  }
  draw_norms(lines, bins, overlay$persons, stats::setNames(cycle_cols(length(sexes)), group_names), age_ticks,
             y_range, gg_text(title), y_title, facet = !all(is.na(panels)), ncol = length(sexes))
}

# 組的圖例：性別的名稱；沒有組時 "All"
norm_group_label <- function(sx) ifelse(is.na(sx), LAB$all_children, lab_name("sex", sx))

# 常模的圖（一個常模和照組的共用）：lines 是 norm_lines_data()（加上 panel、colour），children 是孩子
# （persons = "bins"：每格的人數；"points"：每個孩子一點），畫在曲線後面
draw_norms <- function(lines, children, persons, colours, age_ticks, y_range, title, y_title, facet, ncol = 1,
                       dotted = NULL) {
  force(lines); force(children); force(colours)
  cols <- levels(lines$q)
  p <- ggplot2::ggplot()
  if (!is.null(children) && nrow(children) > 0) {
    if (identical(persons, "points")) {
      p <- p + ggplot2::geom_point(ggplot2::aes(.data$age_m, .data$theta), data = children, colour = PAL$light,
                                   size = 0.8)
    } else {
      p <- p + ggplot2::geom_tile(ggplot2::aes(.data$age_m, .data$theta, width = .data$width,
                                               height = .data$height, fill = .data$n), data = children) +
        ggplot2::scale_fill_gradient(low = PAL$light, high = PAL$gray, guide = "none")
    }
  }
  p <- p +
    ggplot2::geom_line(ggplot2::aes(.data$age_m, .data$value, group = .data$group, colour = .data$colour,
                                    linewidth = .data$q, linetype = .data$q), data = lines) +
    ggplot2::scale_colour_manual(values = colours, name = NULL, guide = if (length(colours) > 1) "legend" else "none") +
    ggplot2::scale_linewidth_manual(values = pct_linewidth(cols), name = NULL) +
    ggplot2::scale_linetype_manual(values = if (is.null(dotted)) pct_linetype(cols) else
                                     stats::setNames(ifelse(cols %in% dotted, "dotted", "solid"), cols), name = NULL) +
    ggplot2::labs(x = LAB$age, y = y_title, title = title)
  if (!is.null(age_ticks)) p <- p + ggplot2::scale_x_continuous(breaks = age_ticks)
  if (!is.null(y_range)) p <- p + ggplot2::coord_cartesian(ylim = y_range)
  if (facet) p <- p + ggplot2::facet_wrap("panel", ncol = ncol)
  p
}

# 一格的標題：「領域 (性別)」；只有一個常模（沒有領域、性別）時 NA
norm_panel_title <- function(sc, sx) {
  sc_name <- ifelse(is.na(sc), NA_character_, lab_name("domain", sc))
  sx_name <- ifelse(is.na(sx), NA_character_, lab_name("sex", sx))
  ifelse(is.na(sc), sx_name, ifelse(is.na(sx), sc_name, paste0(sc_name, " (", sx_name, ")")))
}
