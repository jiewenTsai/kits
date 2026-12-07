# kits

English | [中文](README.zh-TW.md)

kits puts children of different ages, who answered different items, on one scale, and builds same-age norms.
It is the measurement workflow of the KIT (Kids in Taiwan) developmental scales: calibration, cohort linking, linking to the GSED D-score, scoring, norms, and checks.
A study object, `kits()`, that holds the item bank and grows one round at a time is coming in kits 1.0; this README covers the functions it is built on.
Each model is written once, and RTMB automatic differentiation gives all derivatives (CML calibration, WLE scoring, threshold SEs, shash norms).
Closed-form steps use base R.
Data handling uses dplyr, tidyr and purrr from the tidyverse.

First time: install as below, run "A first example", then read the getting-started vignette `vignette("kits-flow", package = "kits")`.

## Installation

First install the packages kits needs:

```r
install.packages(c("RTMB", "dplyr", "tidyr", "purrr", "psychotools", "plotly", "htmlwidgets"))
```

On Linux, RTMB compiles from source.
The first install can take several minutes.

Then install kits from GitHub:

```r
remotes::install_github("jiewenTsai/kits")
```

Or install a downloaded source package:

```r
install.packages("kits_0.25.2.tar.gz", repos = NULL, type = "source")
```

If you cannot write to the system library (for example, on a school computer), install into your own folder:

```r
dir.create("~/R/mylib", recursive = TRUE)
install.packages("kits_0.25.2.tar.gz", repos = NULL, type = "source", lib = "~/R/mylib")
.libPaths(c("~/R/mylib", .libPaths()))
library(kits)
```

The tar.gz already contains the built vignettes.
You need `R CMD build kits` first only when you install from the source folder and it has no built vignettes.

Plots are plotly figures.
Save one with `htmlwidgets::saveWidget(p, "a.html")`; a single html file needs pandoc.
RStudio and Quarto both ship pandoc. Outside RStudio, set `Sys.setenv(RSTUDIO_PANDOC = "<folder that contains pandoc>")`.
A png needs webshot2 and a Chromium-based browser (Chrome, Edge, Chromium).

## A first example

Two cohorts and one link.
You can paste and run it as is.
The last line printed is `Checks: OK`.

```r
library(kits)
set.seed(1)
betas <- list(i1 = -2, i2 = -1, i3 = c(-0.5, 0.5), i4 = 0, i5 = c(0.5, 1.5), i6 = 2, i7 = 3)
# 0 data: the young cohort answers i1–i5, the old cohort answers i3–i7; i3–i5 are common items
young <- kits_sim(rnorm(500, 0), betas[1:5], prefix = "y")
old <- kits_sim(rnorm(500, 2), betas[3:7], prefix = "o")
# 1 calibration: once per cohort
item_y <- kits_item(young, scale = "young")
item_o <- kits_item(old, scale = "old")
# 2 cohort link: the old scale -> the young scale
link <- kits_linking(item_o, item_y)
# 4 scoring and conversion: convert old to young first, then stack
s_young <- kits_subj(young, item_y)
s_old <- kits_subj(old, item_o) |>
  kits_convert(link)
s <- rbind(s_young, s_old)
# the stacked scale is still "young"
attr(s, "scale")
# 6 checks
kits_check(item_y, item_o, link)
plot(link)
```

The numbers in the comments are the steps of the pipeline (see "Pipeline").
This example has no step 3 (link to D) and no step 5 (norms).

How to read the results:

* `item_y`: each row is one step of one item; `thr` is the threshold.
* `link`: `intercept` and `slope` define a line; `dropped` lists the points the screen removed.
* `s`: `theta` is the ability, `se` is the standard error, and `flag` marks a zero score, a perfect score or misfit.

Next steps:

* Link to D and build norms: sections 3 and 5 of the getting-started vignette, `vignette("kits-flow", package = "kits")`.
* Add a new wave: section 8 of the advanced vignette, `vignette("kits-advanced", package = "kits")`.
* Write the methods section of a paper: `jw.tutor::tutor(link)` (package jw.tutor) lists the steps, formulas and references. LaTeX you can copy is in `tutorial_algorithms/03_linking.html`.

## Quick reference

| Step | I want to … | Function | Minimum input | Output | Notes |
|---|---|---|---|---|---|
| 0 | Simulate responses | `kits_sim(theta, betas, prefix)` | Abilities, step parameters per item | Matrix | ids from two calls do not clash; give `prefix` for readable ids |
| 0 | Response table (optional) | `kits_resp(long)` | Long-format responses + child columns | One row per person-wave | One domain at a time; afterwards `kits_item(resp)` and `kits_subj(resp, item)` need no alignment |
| 1 | One cohort in one step | `kits_omni(X, scale = )` | Responses, scale name | `$item`, `$subj` | Cannot go straight into `kits_convert()`; use `$subj` |
| 1 | Calibrate | `kits_item(X, scale = )` | Responses, scale name | Threshold table (`coef()`) | Scores must start at 0 with no gaps |
| 2 | Cohort link | `kits_linking(from, to)` | Two calibrations | Line intercept + slope × θ | `from` is converted, `to` is the target |
| 2 | Link error | `kits_linking(..., n_boot = 200)` | Same as above | `intercept_error`, `slope_error` | Every link needs it to get `se_link` |
| 2 | Screen again | `update(link, cut = 3)` | A link | The link with other screening settings | Also `spread`, `unit`, `n_boot`, `seed`; the points are not computed again |
| 3 | Link to D | `kits_linking(item, filter(gsed_anchors, key == "gsed2406"))` | Calibration, anchor table (`item_id`, `tau`) | Line | At least 3 anchor items; one key per link |
| 4 | Ability | `kits_subj(X, item, persons)` | Responses, calibration | One row per person-wave | `persons` column names: `visit_id`, `wave_m`, `age_m`, `sex`, `cohort` |
| 4 | Change scale | `x \|> kits_convert(link1) \|> kits_convert(link2)` | Scores or thresholds, links | Same table, new scale | One link per line, in order |
| 4 | Stack tables | `rbind(a, b)` or `list_rbind(list(a, b))` | Tables on the same scale | One table | Stops if the scales differ; convert first, then stack; `bind_rows()` warns |
| 4 | Raw-score table | `as.data.frame(s, what = "raw_table")` | Scores (with `wave_m`) | One row per wave per raw score | Uses only children who answered the full booklet; counts stay correct after `filter()` |
| 4 | Raw-score table per response combination | `as.data.frame(item, what = "raw_table")` | Calibration | One row per response combination per raw score | Needs no data |
| 5 | Norms | `kits_norm_screen()` → `kits_norms()` → `predict(norm, s)` | Scores + `wave_m`, `age_m` | Percentile table; same-age z (`type = "pct"`: percentile) | Without `ages`, the ages run from the 1st percentile of the first wave to the 99th of the last (`ages = list(probs = , by = )` changes the rule); with few waves use `degrees = c(3, 2, 1, 1)` |
| 5 | Norms by group | `kits_norms(s, by = "sex")` | Scores + group column | One table, group column first | Each group equals norms fitted to that group alone; `plot(norm, scores = s)` draws one panel per group |
| 6 | Item fit, item-restscore, reliability | `summary(item, data = X)` | Calibration, responses | `$fit` (infit, outfit, flag), `$restscore`, `$reliability` (per wave: the reliability of the estimated abilities `bechger`, and from 1.0.2 `alpha` and `omega` of the raw total score on the `n_complete` persons who answered every item) | `type =` picks some of them; item fit is conditional by default (on the raw score within the booklet), so it is not too low with few items; `fit_type = "wle"` falls below 1 with few items |
| 6 | All checks | `kits_check(...)` | Several results | Warnings and notes | Stacked tables work too |
| 6 | Provenance | `summary(x)`; `x$info` (list results) or `attr(x, "info")` (tables) | Any result | Call, version, settings, md5 | |
| 6 | One-row summary | `summary(x)$overview` | Link, calibration, drift, one-shot run | A one-row data.frame | Stack several results with `bind_rows()` to compare |
| 6 | Are the steps equal across groups? | `kits_dif(X, "raw")`, `kits_dif(resp, "wave")` | Responses, grouping | `print(d)` prints the LR test; `d$steps` holds the Wald z per step | `"raw"` is Andersen's median split; `plot(d, type = "steps")` |
| 7 | Sex DIF | `kits_dif(X, sex, ref = )` | Responses, sex | Difference per item (`d$items`) | Give `ref` when sex is not boy/girl; for a response table use `kits_dif(resp, by = "sex")` |
| 7 | Item table, growth curves, ladder | `as.data.frame(item_d, what = "table", norms = norm, data = resp, dif = , stems = )` | Calibration converted to D, norms | One row per item; with `data`, the pass age `age50` | `plot(tab)` draws growth curves, `plot(tab, type = "ladder")` draws the ladder |
| 8 | Drift check | `kits_drift(X_new, item_old)` | New responses, old calibration (or a table with only `item_id`, `item_score`, `beta`) | `$fix`, `$items` | New items are not judged; items whose top score exceeds the old calibration are not judged, but fixing them is advised |
| 8 | Fixed parameters for a new wave | `kits_item(X_new, fixed_params = drift$fix)` | Result of `kits_drift()` | Calibration on the original scale | Run drift against the **original** calibration; for an item bank built wave after wave see `?kits_item` |
| 9 | Algorithm | `jw.tutor::tutor(x)` (package jw.tutor) | Any result, or a topic (`"cml"`, `"link"`, etc.) | About 30 lines: steps and formulas, functions, references, tutorials and scripts | The algorithms in pieces (`algo_` functions) are in jw.tutor too |
| — | Plot | `plot(x)`, `plot(x, type = )`, `plot(x, items = )` | Calibration, link, norms, DIF, fit, item table, drift, wave screen, etc. | plotly figure | `type` picks another plot (the first is the default); `items` picks item ids |
| — | Confidence intervals, etc. | `confint()`, `vcov()`, `logLik()`, `AIC()`, `nobs()`, `update()`, `simulate()`, `predict()` | Calibration, link, DIF, norms | Standard R results | `?kits_methods` |

## Pipeline

```text
0 data    1 calibration                2 cohort link, 3 link to D
X03 ──kits_item()──▶ item03 ──kits_linking(item03, anchors)──▶ d_link: lan M03 → D
X36 ──kits_item()──▶ item36 ──kits_linking(item36, item03)───▶ co:     lan M36 → lan M03

4 scoring and conversion
kits_subj(X36, item36, persons) ──kits_convert(co)──▶ ──kits_convert(d_link)──▶ s36 (D)

5 norms
kits_norm_screen() ──▶ kits_norms() ──▶ predict(norm, s36)

6 checks
kits_check(item03, item36, co, d_link, s36, ...)
```

M36 scores pass through two links, because only the M03 scale links directly to D.

| Step | Functions | Where to read |
|---|---|---|
| 0 Data | Response matrix or data.frame, `persons`; `kits_sim()`; `kits_resp()` | Getting started, section 0 |
| 1 Calibration | `kits_item()`; `kits_omni()` for a single cohort | Getting started, section 1 |
| 2 Cohort link | `kits_linking(item36, item03)` | Getting started, section 2 |
| 3 Link to D | `kits_linking(item03, anchors)` (`to` is the anchor table; KIT anchor items: the data `gsed_anchors`) | Getting started, section 3 |
| 4 Scoring and conversion | `kits_subj()`, `kits_convert()`, `as.data.frame(s, what = "raw_table")` | Getting started, section 4 |
| 5 Norms | `kits_norm_screen()`, `kits_norms()` (`ages =`), `predict(norm, s)` | Getting started, section 5 |
| 6 Checks | `kits_check()`, `summary()`, `summary(item, data = )`, `plot()` | Getting started, section 6 |
| 7 Item analysis and report figures | `kits_dif()`, `kits_dif_combine()`, `as.data.frame(item, what = "table")` and its `plot()` | Advanced, section 7 |
| 8 New waves | `kits_drift()`, `kits_item(fixed_params = )`, `summary(s, by = c("cohort", "wave_m"))` | Advanced, section 8 |
| 9 Algorithms and code | `jw.tutor::tutor()`, the `algo_` functions and the teaching scripts (package jw.tutor) | Advanced, section 9 |
| 10 Scale properties (Kolen & Brennan) | `se_link` from `kits_convert()`, `summary(s, by = )`, `summary(item, forms = )`, `predict(item, theta)`, `kits_link_check()`, `summary(link, theta = )` | Advanced, section 10 |

The getting-started vignette is `vignette("kits-flow", package = "kits")`.
The advanced vignette is `vignette("kits-advanced", package = "kits")`.
Every help page (for example `?kits_linking`) has examples you can run as is.

## Glossary

| English | 中文 | Column / function | In one sentence |
|---|---|---|---|
| PCM (partial credit model) | 部分給分模型 | `kits_item()` | Each item scores 0, 1, …, m, with one step parameter per step; with only scores 0 and 1 it is the Rasch model. |
| step parameter | 步驟參數 | `beta` | The PCM parameter for moving from score k − 1 to score k; the `beta` values of one item need not increase. |
| CML (conditional maximum likelihood) | 條件最大概似 | `kits_item()` | Estimates item parameters conditional on the raw score, with no assumption about the ability distribution. |
| ENORM | ENORM | — | dexter's name for the same model. |
| ability, logit | 能力、logit | `theta` | The child's position on the scale; each calibration's own scale uses the logit as its unit. |
| WLE (weighted likelihood estimate) | 加權概似估計 | `theta` from `kits_subj()` | The ability estimate of each child; zero and perfect scores also get finite values. For the PCM it equals the Jeffreys modal estimate: the maximum of log L + ½ log I. |
| SE of the WLE | WLE 的標準誤 | `se` | 1/√I(θ̂), where I is the test information (the asymptotic SE of Warm, 1989). |
| threshold | 門檻 | `thr` (thr_ik in formulas) | At this ability, the probability of scoring k or higher is .5. |
| Thurstonian threshold | Thurstonian 門檻 | `thr` | The literature's name for the threshold: the ability where the cumulative probability (k or higher) is .5. |
| RP50 | RP50 | `coef(item, rp = )` | The threshold uses probability .5; RP80 uses .8 and places items higher. |
| milestone step | milestone step | `item_score == 1`, `step = 1` | The first step of each item, that is, a "pass" (score at least 1); passing an item is like reaching a developmental milestone. |
| cohort: M03, M36 | 世代 | `cohort` | The two KIT samples: one followed from 3 months, one followed from 36 months. |
| wave, age in months | 波次、月齡 | `wave_m`, `age_m` | The wave is the planned test age in months; the age is the actual age in months; `_m` means months. |
| person-wave | 人次 | A row of a table | One child at one wave is one person-wave. |
| response combination (item pattern) | 作答組合 | `pattern_id` | The set of items a child actually answered (which items have responses). |
| booklet (standard form, "form" for short) | 題本 | `as.data.frame(s, what = "raw_table")`, `form_pct` | The set of items most children in a wave answered. |
| scale label | 量尺標籤 | `scale`, `attr(x, "scale")` | Each calibration defines a scale; the label travels with the results and is checked during conversion. |
| cohort link | 世代連結 | `co`, `kits_linking(item36, item03)` | Uses common items to convert one cohort's scale to another's; the variable is usually called `co`. |
| mean/sigma | mean/sigma | `kits_linking()` | Finds the line intercept + slope × θ from the mean and SD of the common-item thresholds. |
| anchor item | 錨題 | `anchors` (`item_id`, `tau`); `gsed_anchors` | An item shared with the GSED, used to link to D. |
| GSED | GSED | — | Global Scales for Early Development: the WHO scales of early child development and the source of the D-score. |
| D-score | D 分數 | `theta` after conversion | The GSED developmental score; after linking to D, KIT scores can be compared with other countries. |
| GSED difficulty | GSED 難度 | `tau` in the anchor table | The difficulty of an anchor item in the GSED, in D units; it is not the KIT threshold `thr`. |
| shash | sinh-arcsinh distribution | `mu`, `sigma`, `epsilon`, `delta` from `kits_norms()` | A distribution that can be skewed and heavy-tailed; each of the four parameters is a polynomial in age. |
| same-age z | 同齡 z | `predict(norm, s)` | The child's position in the norms for the same age in months; the percentile rank is `100 * pnorm(z)`. |
| md5 | md5 | `x$info`, `attr(x, "info")` | A fingerprint of the data: if the data change, the md5 changes. |
| Lord-Wingersky recursion | Lord-Wingersky 遞迴 | `summary(item, forms = )` | Computes the raw-score distribution at a given ability. |
| algorithm functions | 演算法函數 | `algo_cml()` and 11 others (package jw.tutor) | The algorithms themselves: numbers in, numbers out, no scale label; the teaching versions of what kits computes. |

## Common errors

* **Scores start at 1** (for example 1, 2, 3): kits needs scores that start at 0. Subtract 1 first: `X <- X - 1`.
* **Scores have gaps** (for example only 0 and 2): recode them to 0, 1 first.
* **Column names of the anchor table**: the anchor table needs `item_id` and `tau`; the threshold table is the one with `item_id`, `item_score`, `thr`.
* **Direction of the link**: in `kits_linking(from, to)`, `from` is the calibration to convert and `to` is the target. A reversed call does not stop; check the printed `scales:` line.
* **Different scales** (`kits_error_scale`): convert to the same scale with `kits_convert()` first, then stack the tables; give the links in order.
* **Column names of `persons`**: they must be `visit_id`, `wave_m`, `age_m`, `sex`, `cohort`. Other names are ignored, and the error appears only at the norms step.
* **No `scale` given**: the scale takes the name of the data object. If the data are not a named object, the scale is called `"scale 1"` and kits tells you. Always give `scale`.
* **Sex is not coded boy, girl**: use `kits_dif(X, sex, ref = "M")`; the error message lists the values in the data.
* **Norms do not converge, or percentiles jump**: with few waves, lower the polynomial degrees: `kits_norms(..., degrees = c(3, 2, 1, 1))`.
  When `nlminb()` stops just short of convergence, the norms (like `kits_item()`) take a few more Newton steps on the free coefficients; results that already converged do not change.
* **Saving html fails**: pandoc is missing; set `RSTUDIO_PANDOC` (see "Installation").
* **Messages do not list ids**: messages and errors give counts only, not person ids. To see the ids, set `options(kits.show_ids = TRUE)`.
* **`Checks: 1 note`**: this is not necessarily an error; `summary(x)` shows which check it is. A `note` is for your information; a `warn` needs action or a remark in your report.
* **`nlminb code 1 (singular convergence)`**: this is normal when the status is `ok`; its stopping rule is strict, and the gradient is already small enough.
* **Reliability of one wave is very low or negative**: usually the booklet is too easy or too hard for that wave; check the share of `perfect` and `zero` in `summary()`.

## My data are not KIT data

* **Scores start at 1**: subtract 1 first.
* **Sex is coded differently**: give the reference group with `kits_dif(..., ref = )`.
  `kits_norms(s, ages, by = "sex")` groups by the values of the `sex` column; any codes work.
* **Cohorts are not called M03, M36**: `kits_dif_combine(d1, d2, cohorts = c("A", "B"))` (without `cohorts`, the argument names are used).
  `plot(v, type = "median", cohorts = c("A", "B"))` picks the cohorts to plot; `v` is `summary(s, by = c("cohort", "wave_m"))$vertical`.
* **Only one cohort**: no link is needed; `kits_omni(X, scale = "my scale")` calibrates and scores in one step.
* **No anchor items**: skip "link to D" and stay on the logit scale. The norm functions also accept logit scores (kits tells you the scores are not on D).
* **Few waves**: `kits_norms(..., degrees = c(3, 2, 1, 1))`. The default `c(5, 4, 3, 2)` is for KIT: 3 to 72 months, more than ten waves.
* **A different age range**: `kits_norms(s)` sets the range from the data, so nothing changes; `ages = list(probs = , by = )` changes the rule, and `ages = 6:48` gives the ages yourself. Plot ticks use the `age_ticks` argument of `plot()`.
* **Other percentiles**: `kits_norms(..., pct = )`; the default is 3, 5, 10, …, 97.

## Details

### Data: pass it directly

As in mirt and TAM, you pass the data straight to the function.
The model is fixed (PCM), so there is no wrapper object to build first.
Every function that takes responses accepts three forms:

* Matrix: one row per person-wave, with visit_id as the row name; one column per item; NA means not administered.
* Wide data.frame: the same shape. visit_id is the column named `visit_id` (or the row names if there is none); all other columns are items.
* Long data.frame: `visit_id`, `item_id`, `item_score`.

kits stops (`kits_error_data`) on duplicated person-waves or item ids, on scores that are not non-negative integers, and on scores with gaps.
It also stops when the response combinations fall into groups with no common items between them: such data are not on one scale.
Items and person-waves with no responses are removed, and kits tells you.

Without visit_id (a matrix without row names, a data.frame without a `visit_id` column), rows are numbered 1, 2, 3, … in order, and kits tells you.

Id columns (renamed in 0.23.0):

| Column | Meaning | Before 0.22.0 |
|---|---|---|
| `visit_id` | One test session of one child (a person-wave); in long format, one person-wave has many rows | `person_id` |
| `subj_id` | The child; the same at every wave | `pid` |
| `pattern_id` | Response combination (item pattern): which items a person-wave answered | `booklet_id` |
| `raw`, `raw_max` | Raw score, maximum score of this response combination | `booklet_score`, `booklet_max` |

If the data still use the old names `person_id` or `pid`, this version still accepts them and tells you (`kits_message_data`); the next version removes this.

Child data come in through arguments:

* `kits_subj(X, item, persons = persons)`: `persons` has `visit_id` and some of `subj_id`, `wave_m`, `age_m`, `sex`, `cohort`, joined by `visit_id`.
  `subj_id` is the child's id, the same at every wave.
  Other columns are dropped; use `left_join()` yourself when you need them.
  The norm functions then use the result directly: `kits_norm_screen(s)`, `kits_norms(s)`, `predict(norm, s)`.
* `as.data.frame(item_d, what = "table", norms = norm, data = )`: `data` holds responses with `age_m` and `wave_m`. A score of at least 1 counts as a pass; the `age50` column is the age at which 50% pass.
  When the pass differs by item, use `step =`. For example, a reversed 0–4 item that passes at 3 or more: `step = c(cogD01 = 3)` (items not listed use 1).
  Observed pass rates of each item against θ̂ (one line per group, the grey line is the model): `plot(item, type = "observed", data = X, group = "wave")`.
* `kits_dif(X, sex)`: one sex per row.

You can also put the responses and the child data in one table first (optional):

```r
library(dplyr)
resp <- kitm03$responses |>
  filter(domain == "lan") |>
  kits_resp()
# the scale is called "lan M03" (domain and cohort)
item <- kits_item(resp)
# the child columns come along
s <- kits_subj(resp, item)
```

* `kits_resp()` takes long format (one row per response, plus the child columns), or wide format plus `persons =`.
* One table holds one domain only.
* `as.data.frame(item_d, what = "table", norms = norm, data = resp)`, `kits_dif(resp, by = "sex")` and `summary(item, data = resp)` also take it directly.
* `print(resp)` shows the counts per wave, `summary(resp)` shows the booklet of each wave, and `plot(resp)` shows which items each wave answered.

### Linking: two uses of `kits_linking()`

| Use | `to` is | Points used | Name on the help page |
|---|---|---|---|
| Cohort link | A calibration (`kits_item()`) | All steps of the common items; `step = 1` uses only the milestone step | between two calibrations |
| Link to D | An anchor table (`item_id`, `tau`) | The pass step of each anchor item (default `step = 1`) | to anchors |

The link error is not computed by default.
To get it, give `n_boot` (for example 200; 2000 for a report).
The bootstrap seed defaults to `seed = 1`, so results are the same every time.
Comparing children within one cohort needs no link error, because everyone uses the same line.
You need it to compare across cohorts or to report the uncertainty on D.
`from` can be a named list with one calibration per domain; the domains then share one line.
Domains with no anchor items (for example social-emotional) also use this line.
The printout says `same line, no anchors: social`, and `link$info` records it.
The KIT scale scores of these domains are in D units, but they are not the GSED D.

The KIT anchor table is the package data `gsed_anchors`, one row per anchor item and key.
The `key` column is the dscore key: gsed2406 has 29 items, and `note` records how KIT matched each item.
The `domain` column is the domain of the anchor item (lan, motor, cog), taken from the GSED item id.
Take one key first: `filter(gsed_anchors, key == "gsed2406")`.
gsed2510 has only 8 items (2 language, 6 motor, no cognitive), and its D scale differs, so linking with it warns.
D values from the two keys are not interchangeable.
One link uses one key: `kits_linking()` stops when the two keys are mixed, and the link records the key it used.

### Scales: `scale` and `kits_convert()`

Each calibration defines a scale with the label `scale` (for example `"lan M03"`).
The label travels with the results: `kits_subj()`, threshold tables and `drift$fix` all know their scale.
A link knows both ends: `link$from_scale`, `link$to_scale`.
`kits_convert()` changes the scale.
Use the pipe with one link per line, in the order they apply:

```r
s36 <- kits_subj(X36, item36, persons = persons) |>
  kits_convert(co) |>        # lan M36 -> lan M03
  kits_convert(d_link)       # lan M03 -> D
```

`kits_convert(s36, co, d_link)` does the same in one call and gives the same result.
A wrong link or a wrong order stops with `kits_error_scale`.
Each link is a line: new value = intercept + slope × old value (the SE is multiplied by slope).
intercept is the intercept, and slope is the slope.

**From kits 0.23.0, the names a and b are not used.**
The same letters mean different things in different places:

| Source | Intercept | Slope |
|---|---|---|
| kits 0.22.0 and earlier, the kit_five link table `02_link_table.csv` | `a` | `b` |
| Kolen & Brennan, TAM, plink, equateIRT | B (or b) | A (or a) |
| kits 0.23.0 | `intercept` | `slope` |

Other names: `a_error` and `b_error` are now `intercept_error` and `slope_error`; `a0` and `b0` are now `intercept0` and `slope0`.
The columns of `draws` are `intercept` and `slope`; `ab_cov` is the off-diagonal cell of `vcov` (a 2 × 2 matrix).
The numbers do not change.
Old code that uses `link$a` or `link$b` stops and gives the new names (0.24.0 removes this check).
`coef(link)` gives `c(intercept = , slope = )`.

### Stacking tables and dplyr

Result tables are data.frames (not tibbles), so dplyr verbs work directly.
After `filter()`, `mutate()` or `arrange()`, the class and the scale stay; diagnostics and provenance that describe the whole table are dropped (the same as `x[i, ]`).
To stack two kits tables, use `rbind()` or `purrr::list_rbind()`.
Both check the scale and merge the records of the two tables (conversions, raw-score tables).
Different scales stop with `kits_error_scale`, so convert first and then stack.
`dplyr::bind_rows()` keeps only the records of the first table, so it warns when you stack kits tables that have records (`kits_warning_scale`).
Stacking with a plain data.frame also warns (`kits_warning_scale`).
`summary()` and `kits_check()` still work on stacked tables: `kits_subj()` tables get fresh diagnostics, and other tables get a note.

### Printed tables

Tables print 2 decimal places; the numbers in the object are not rounded.
Tables with more than 30 rows print the first 10 rows, and the last line says how many rows remain.
`print(x, n = 50)` prints more rows (calibrations too); `as.data.frame(x)` gives all rows.
Items with fixed parameters are marked in the printout (their SE is 0).

### Checks: `summary()` and `kits_check()`

Every result checks itself.
The last printed line is `Checks: OK`, or the number of warnings and notes.
`summary(x)` lists all checks.
`kits_check(...)` puts the warnings and notes of several results in one table.
Objects without diagnostics get a row too; they do not stop it.

### Provenance and privacy: `info`

Each result records the call, the kits version, the settings, and a fingerprint of the data (md5).
`summary(x)` prints it; in code, use `x$info` for list results and `attr(x, "info")` for tables.
The call records names only; data passed as values (for example with `do.call()`) are recorded as `<data>`.
There is no timestamp, so the same input gives an identical object.
Messages and errors give counts only and do not list person ids; `options(kits.show_ids = TRUE)` lists them.

### Algorithms and code: `tutor()` and the `algo_` functions in jw.tutor

`jw.tutor::tutor(x)`, in the companion package [jw.tutor](https://github.com/jiewenTsai/jw.tutor) (kits keeps the computation, jw.tutor the teaching), writes out the algorithm behind a result in about 30 lines:
the steps, one formula per step; the functions that run them, joined with `|>`; 2 to 4 references; and where to read more.
When you give a result, the `This result` line shows its own numbers and scale, for example the line of a link and "from -> to".
You can also give a topic: `"cml"`, `"wle"`, `"link"`, `"norms"`, `"norm_screen"`, `"dif"`, `"drift"`, `"information"`.

The 12 `algo_` functions moved to jw.tutor in kits 1.0: numbers in, numbers out, no scale label, no input checks.
They are the teaching versions; jw.tutor tests them against the kits results.

* Calibration: `algo_pcm()`, `algo_esf()`, `algo_cml()`, `algo_thresholds()`; scores: `algo_jme()`.
* Linking: `algo_screen()`, `algo_mean_sigma()`, `algo_link_error()`, `algo_line()`.
* Norms: `algo_shash()`, `algo_shash_z()`; raw-score distribution: `algo_lw()`.

The scores are still called WLE.
For the PCM, the WLE equals the Jeffreys modal estimate argmax log L + ½ log I (Warm, 1989; Firth, 1993; Magis, 2015); kits computes it with RTMB.
When there are two peaks, kits takes the higher one; the SE is 1/√I(θ̂).

The last line of `jw.tutor::tutor()` points to two places:

* Tutorials (six in `tutorial_algorithms/`: `01_calibration`, `02_scoring`, `03_linking`, `04_norms`, `05_checks`, `06_scale`):
  each formula appears typeset and as LaTeX you can copy, for the methods section of a paper; paste the pipeline into R to recompute it.
* Teaching scripts and their sections (in jw.tutor, `system.file("scripts", package = "jw.tutor")`: `cml.R`, `wle.R`, `link.R`, `norm_screen.R`, `norms.R`, `dif.R`, `drift.R`, `information.R`).
  Each script computes the result once on the example data without kits (RTMB, base R, dplyr, tidyr, purrr), then compares it with the kits result.
  Replace the first section, `inputs`, with your own data to use it.

```r
# calibration: steps, formulas, references (package jw.tutor)
jw.tutor::tutor(item_y)
# this line and "from -> to"
jw.tutor::tutor(link)
# scores: WLE and person fit
jw.tutor::tutor(s)
# give a topic
jw.tutor::tutor("norms")
system.file("scripts", "cml.R", package = "jw.tutor")
```

A calibration also gives three functions of θ through `predict()`: `predict(item_y, theta)` (expected raw score), `predict(item_y, theta, type = "info")` (test information) and `predict(item_y, theta, type = "prob")` (category probabilities P(X = x | θ), one row per item and score).
CML goes the other way: it conditions on the raw score r (`jw.tutor::tutor_esf()`).

For item fit, use the conditional infit and outfit of `kits_item()` (`item$itemfit`, or `summary(item, data = )$fit` on other data).
The dexter interaction model is in `kitsPreview::kits_inter()`.

### Removed functions (1.0)

kits 1.0 keeps 15 functions; the rest became generics, arguments, fields or data.
The numbers do not change.

| Before 1.0 | In 1.0 |
|---|---|
| `kits(X, scale = )` (one cohort in one step) | `kits_omni(X, scale = )`; the name `kits()` goes to the study object |
| `kits_item_table(thr, norm, data = )` | `as.data.frame(item_d, what = "table", norms = norm, data = )` |
| `kits_subj_table(s)`, `kits_subj_table(item)` | `as.data.frame(s, what = "raw_table")`, `as.data.frame(item, what = "raw_table")` |
| `kits_vertical(s)` | `summary(s, by = c("cohort", "wave_m"))$vertical` |
| `kits_anchors()` | the data `gsed_anchors` (one key per link: `filter(key == )`) |
| `kits_provenance(x)`, `kits_info(x)` | `summary(x)`; `x$info` or `attr(x, "info")` |
| `kits_norm_z(s, norm)` | `predict(norm, s)` (`type = "pct"` for the percentile) |
| `kits_norm_table(fit)` | `as.data.frame(norm)` |
| `kits_norm_ages(s)` | the default of `kits_norms(s)`; `ages = list(probs = , by = )` changes it |
| `kits_norm_data()`, `kits_norm_fit()` | `kits_norms()` |
| `kits_expected_score(item, theta)`, `kits_information(item, theta)`, `kits_pcm_prob(item, theta)` | `predict(item, theta)`, `type = "info"`, `type = "prob"` |
| `kits_itemfit(X, item)` | `item$itemfit` on the calibration data; `summary(item, data = X)$fit` on other data |
| `kits_item_restscore(X, item)` | `summary(item, data = X, type = "restscore")$restscore` |
| `kits_marginal_rel(X, item)` | `summary(item, data = X, type = "reliability")$reliability`; `summary(s)$reliability` gives the empirical reliability from `theta` and `se` |
| `kits_precision(item, forms)` | `summary(item, forms = forms)$precision` |
| `kits_link_points()`, `kits_link_screen()`, `kits_link_line()`, `kits_link_error()` | `kits_linking()`; screen again with `update(link, cut = )` |
| `kits_link_has_error(link)`, `kits_screen_rule(link)` | `is.null(link$draws)`, `link$settings` |
| `kits_stats()`, `kits_cml()`, `kits_thresholds()` | `kits_item()` |
| `kits_esf(item)` | `jw.tutor::tutor_esf()` |
| `algo_*()` | package jw.tutor |
| `kits_save_plot(p, file)` | `htmlwidgets::saveWidget(p, file)` |
| `AGE_TICKS`, `NORM_PCT` | the defaults of the `age_ticks` and `pct` arguments |

Older removals (0.23.0, 0.25.0), in their 1.0 form:

| Removed usage | Current usage |
|---|---|
| `kits_age50(X, age_m, wave_m)`, `kits_age_pass()` | The `age50` column of `as.data.frame(item_d, what = "table", norms = norm, data = )` |
| `kits_mean_sigma(from, to, id)` | `kits_linking(from, to)` |
| `kits_link_se(co, d_link, theta = x)` | `tibble(theta = x) \|> kits_convert(co, d_link, from = "lan M36")` |
| `kits_link_screening(link, theta)` | `summary(link, theta = )$screening` |
| `kits_wle_table(item)` | `as.data.frame(item, what = "raw_table")` |
| `kits_plot_cohort(your own table, scores)` | `plot(summary(s, by = c("cohort", "wave_m"))$vertical, type = "median")` |
| `kits_plot_norms(your own stacked table, scores)` | `kits_norms(s, by = "sex") \|> plot(scores = s)` |
| `kits_item_positions()`, `kits_ladder_marks()`, `kits_plot_growth()`, `kits_plot_ladder()` | `as.data.frame(item_d, what = "table", norms = norm)` and its `plot()`, `plot(tab, type = "ladder")` |
| `kits_code(x)`, `kits_equations(x)`, `kits_rtmb_code(x)` | `jw.tutor::tutor(x)`; LaTeX you can copy is in `tutorial_algorithms/` |
| `kits_lrtest(X, item, split = "raw")` | `kits_dif(X, "raw")` (prints the LR test; it can also group by `"wave"` or sex) |
| `kits_inter()` | `kitsPreview::kits_inter()` |

`kits_norms(s)` dispatches on the class (S3) of the first argument: given a `kits_subj()` result, the ages come from its `age_m` column.
In the teaching script `norms.R`, the score variable is called `D`, as in the formulas.

### Plots (0.22.0)

Plot any result with `plot()`.
`type =` picks another plot; the first one is the default.
`items =` picks the items to plot, by item id.
New plots: category probability curves and the Wright map of a calibration, sex DIF, item fit, drift, wave screen, the response table, and the item table.
Norms by group draw one panel per group; with `scores =`, each panel shows the children of its own group.
Extra data go in by name, for example `plot(norm, scores = s)`, `plot(item, type = "wright", scores = s)`.

### Standard R methods (0.22.0)

You use names R users already know, not new functions (`?kits_methods`):

* `confint()`: thresholds of a calibration, the intercept and slope of a link (bootstrap quantiles when there is a bootstrap), DIF.
* `coef(link)`: `c(intercept = , slope = )` of a link, in the same order as `lm()`.
* `vcov()`: the covariance matrix of the step parameters of a calibration.
* `logLik()`, `nobs()`, and so also `AIC()`, `BIC()`: calibrations and norms; compare only fits to the same data.
* `update()`: refit with one setting changed, for example `update(norm, degrees = c(4, 3, 2, 1))`.
* `simulate(item, theta = )`: simulate responses from the parameters of a calibration.

### Errors, warnings, messages

Every error, warning and message has a class, so you can catch it by class, for example `tryCatch(..., kits_error_scale = function(e) ...)`.
The list of classes is in `?"kits-package"`.

## Advanced

### Sex DIF: `kits_dif()`, `kits_dif_combine()`

The method is the same as dexter's `DIF()` (Bechger & Maris, 2015), but it does not use dexter: kits calibrates boys and girls separately with CML, then compares the relative item parameters.
With `ref = "boy"`, positive values favour girls.
`group` can also be `"raw"` (Andersen's median split), `"wave"` or a column name: `print(d)` prints the LR test that the steps are equal across groups, `d$steps` holds the Wald z of each step, and `plot(d, type = "steps")` plots them.
`kits_dif_combine(d1, d2)` combines two cohorts; give the cohort names with `cohorts`, or the argument names are used.
The `DIF` column colours the growth-curve and ladder plots: none is grey, favours girls is orange, favours boys is blue, inconsistent is black.

### Scale properties (Kolen & Brennan, 2014)

These methods come from Kolen and Brennan (2014), *Test Equating, Scaling, and Linking* (3rd ed.).
Examples and page numbers are in section 10 of the advanced vignette.

* **Link error at each θ**: a link with `n_boot > 0` keeps its bootstrap lines.
  When every link has a bootstrap, `kits_convert()` adds `se_link` and `se_total`; when one link has none, it adds no columns.
  Chosen θ values work the same way: `tibble(theta = x) |> kits_convert(co, d_link, from = "lan M36")`.
  The bootstraps of a chain of links are independent, so the moments are computed directly.
* **Slope versus 1**: a PCM link needs only a shift; kits keeps the free slope of mean/sigma and adds a note when the slope is far from 1.
* **Wording for the link to D**: linking to D with anchor items is calibration (aligning scales), not equating; use this wording in the methods section (advanced vignette, section 10.3).
* **Vertical scale**: `summary(s, by = c("cohort", "wave_m"))$vertical` gives one row per cohort × wave: mean, SD, median, P25, P75, `sd_true` (measurement error removed), growth, effect size, `p_sup`.
  `plot(v)` draws mean ± SD, and `plot(v, type = "median")` draws the median with P25 to P75.
  For several domains, stack them with `list_rbind(names_to = "domain")`; each domain gets one panel.
  In waves with many zero or perfect scores, read `sd_true` as a lower bound.
* **Precision**: `summary(item, forms = )$precision` shows how precisely each booklet measures at each point of the scale (bias, SD, RMSE); the raw-score distribution uses the Lord-Wingersky recursion.
* **Raw-score concordance**: put the θ of `as.data.frame(item, what = "raw_table")` into `predict(item, theta, items = )` for another item set. In the PCM the raw score is a sufficient statistic, so the raw score → θ table is the scoring (§6.4).
* **Independent check of the cohort link**: `kits_link_check()` estimates the same line twice, once from two same-age groups and once from a concurrent calibration (concurrent CML), and compares them.
  Convergence of the same-age line is checked like `kits_item()`: by the gradient and the Hessian.
  When person ids repeat across the two cohorts, use `persons_from` and `persons_to`, one table per cohort.
* **Screening rules**: `spread` (`"sd"`, `"mad"`, `"se"`) and `unit` (`"step"`, `"item"`) of `kits_linking()`.
  `summary(link, theta = )` shows how much the screen moves the converted values.
  `"se"` suits small samples only: KIT's `thr_se` is very small, so too many points are dropped.
* **Response probability**: `coef(item, rp = 0.8)` gives RP80 thresholds; `as.data.frame(item_d, what = "table", norms = norm, data = , rp = 0.8)` gives the age at which 80% of children pass (`age80`); the link to D always uses RP50.
  Items with complete separation (no young child passes, every older child passes) are listed in the diagnostics of the item table; their age is known only to lie between `age_last_fail` and `age_first_pass`.
* **Quality control**: kits adds a note when a response combination is too small, the share of common items is too low, the anchor items sit in one domain, or two cohorts disagree at the same age.
  The checklist for a new wave is in `?kits_check` and section 10.10 of the advanced vignette.

`summary(s, by = )` and `kits_link_check()` have no `jw.tutor::tutor()` topic; the topic for `summary(item, forms = )` is `"information"`.

### Numbers compared with kitsPreview

The sister package kitsPreview computes the same results with dexter and cNORM, for validation; beginners do not need it.
The kits PCM is dexter's ENORM (scores 0..m).
On the same simulated data (the package tests):

* β, thresholds, θ: within 1e-6; so are the SEs of β and the thresholds.
* SE of θ: from kits 0.25.0, kits uses 1/√I and dexter uses Warm's formula, so the kits SE is slightly smaller (about 0.2% smaller for middle scores, about 20% smaller for zero and perfect scores).
* infit, outfit (kits `type = "wle"`; kitsPreview has only this type): within 1e-5.
* Links, wave screening, age range: identical.
* The P columns of the norms: within 1e-4.
* Sex DIF: `dif` within 1e-6; the decisions of `kits_dif_combine()` are identical.
  The overall test is the same when every item is kept; when items are removed, the kits test does not depend on the origin, unlike dexter's `DIF()`.
