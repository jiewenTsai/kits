#' Simulated KIT data for teaching
#'
#' Simulated versions of the two Kids in Taiwan (KIT) cohorts, language and motor only, for
#' examples and tutorials. No row comes from a real child.
#' The response columns are those of the real KIT response file, renamed as everywhere in kits:
#' `visit_id` (KIT: `person_id`), `subj_id` (KIT: `pid`) and `cohort` (KIT: `sample`). On the real data,
#' run `rename(visit_id = person_id, subj_id = pid, cohort = sample)` once and the same code runs.
#'
#' Each cohort is a list of two tables:
#'
#' * `responses`: the responses, in long format (see below).
#' * `anchors`: the anchor key for the items of this cohort, from [gsed_anchors] (key `gsed2406`):
#'   KIT items matched to GSED items, with their GSED difficulty `tau`. Use it to link to D with
#'   `kits_linking(items, anchors)`. `kitm03` has 27 anchors, `kitm36` 12.
#'
#' The data were simulated from aggregates of the real KIT data (`data-raw/kit_demo.R`), each wave
#' from its own cohort: `kitm03` at 3 to 72 months, `kitm36` at 36 to 96 months.
#' Details: tutorial_algorithms/01_calibration.html.
#'
#' @format Each is a list with two elements.
#'
#' `responses` is a tibble with one row per child x wave x item answered:
#' \describe{
#'   \item{visit_id}{Visit (person-wave) id: one child at one wave, for example `"M03_c55df9b_M12"`.}
#'   \item{subj_id}{Child id: 7 random hex characters, like a short git hash, for example `"c55df9b"`.}
#'   \item{cohort}{Cohort: `"M03"` (3 to 72 months) or `"M36"` (36 to 96 months).}
#'   \item{sex}{`"boy"` or `"girl"`.}
#'   \item{wave_m}{Wave, in months.}
#'   \item{age_m}{Age at the visit, in months.}
#'   \item{item_id}{Item id, as in KIT.}
#'   \item{item_score}{Score, 0 to the maximum of the item.}
#'   \item{domain}{`"lan"` (language) or `"motor"`.}
#' }
#'
#' `anchors` is a data.frame with the columns of [gsed_anchors]: `item_id`, `gsed_item`, `key`,
#' `tau`, `note`, `domain`.
#' @examples
#' library(dplyr)
#' kitm03$responses |>
#'   distinct(visit_id, wave_m) |>
#'   count(wave_m)
#' kitm03$anchors |>
#'   count(key)
#' @name kitm03
"kitm03"

#' @rdname kitm03
"kitm36"

#' The anchor items of the link to D (GSED)
#'
#' The anchor items of KIT for the link to the D score of the Global Scales for Early Development
#' (GSED): each row is a KIT item, the GSED item it is matched to, and the difficulty `tau` of that
#' GSED item in a key of the dscore package (van Buuren et al., 2025). The table holds every key;
#' keep the rows of one key (`filter(gsed_anchors, key == "gsed2406")`) and give them to
#' [kits_linking()] as `to`. A link uses one key and records it; anchors of several keys stop
#' [kits_linking()] (class `kits_error_input`).
#' Details: `vignette("kits-flow", package = "kits")`, section 3.
#'
#' The keys:
#' * `"gsed2406"`: 29 anchors.
#' * `"gsed2510"`: 8 anchors (2 language, 6 motor, no cognitive). Its D is on another metric than
#'   gsed2406, so the two are not interchangeable; [kits_linking()] with these anchors gives a
#'   warning of class `kits_warning_anchors`.
#'
#' Until kits 1.0 this table came from `kits_anchors(key)`, one key at a time.
#'
#' @format A data.frame with one row per anchor and key (37 rows):
#' \describe{
#'   \item{item_id}{The KIT item.}
#'   \item{gsed_item}{The GSED item it is matched to.}
#'   \item{key}{The dscore key: `"gsed2406"` or `"gsed2510"`.}
#'   \item{tau}{The difficulty of the GSED item in that key, on the D scale.}
#'   \item{note}{The matching decision.}
#'   \item{domain}{`"lan"`, `"motor"` or `"cog"`, from the KIT item id.}
#' }
#' @source The dscore keys (van Buuren et al., 2025) and the KIT matching decisions;
#'   `data-raw/gsed_anchors.R`. No child's data.
#' @references
#' van Buuren, S., Eekhout, I., McCray, G., Lancaster, G. A., Waldman, M. R., McCoy, D. C., Gladstone, M., et al. (2025).
#' Enhancing comparability in early child development assessment with the D-score.
#' *International Journal of Behavioral Development, 49*(4), 348-364. \doi{10.1177/01650254241294033}
#'
#' van Buuren, S., Eekhout, I., Huizing, A., & Seiden, J. (2025). *dscore: D-score for child development*.
#' R package. <https://CRAN.R-project.org/package=dscore>
#' @seealso [kits_linking()]
#' @examples
#' library(dplyr)
#' anchors <- gsed_anchors |>
#'   filter(key == "gsed2406")
#' anchors |>
#'   head()
#' gsed_anchors |>
#'   count(key, domain)
#'
#' # A link to D from a simulated calibration whose items carry KIT item ids
#' tau <- anchors |>
#'   slice(1:8) |>
#'   pull(tau, name = item_id)
#' betas <- as.list((tau - 55) / 10)
#' X <- kits_sim(rnorm(600, 0, 1.5), betas, seed = 1)
#' item <- kits_item(X, scale = "sim M03")
#' kits_linking(item, anchors)
"gsed_anchors"
