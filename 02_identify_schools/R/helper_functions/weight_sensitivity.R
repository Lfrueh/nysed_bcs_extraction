#' Re-score building-school pairs with different component weights
#' Used by 08_weight_sensitivity.R. Works on the saved score components in
#' building_school_candidates.csv, so the matching itself is not re-run.
#' ================================================

COMPONENTS <- c(
  "s_name", "s_num", "s_level", "s_addr", "s_grade", "s_dist", "s_enr",
  "s_closed", "s_other_year"
)

#' Best school and confidence tier per building under a set of weights
#'
#' Applies the same acceptance rules as `pick_best_candidates()`
#' (building_matching.R): high = score >= 60 and 10 ahead of the runner-up, or
#' the only candidate with score >= 45; medium >= 40; low >= 20; none below.
#' The rule for non-school names (bus garages) is not applied because that
#' column is not in the candidates file.
#'
#' @param pairs Candidate pairs with `bcs_id`, `ncessch` and the `COMPONENTS`.
#' @param weights Named numeric vector, one multiplier per component (1 = as
#'   coded). Names must match `COMPONENTS`.
#' @return One row per building: `ncessch`, `score`, `margin`, `tier`.
rescore_best <- function(pairs, weights) {
  score <- as.vector(as.matrix(pairs[COMPONENTS]) %*% weights[COMPONENTS])

  pairs |>
    dplyr::select(bcs_id, ncessch) |>
    dplyr::mutate(score = score) |>
    dplyr::arrange(bcs_id, dplyr::desc(score)) |>
    dplyr::mutate(
      margin = score - dplyr::lead(score),
      n_cand = dplyr::n(),
      .by = bcs_id
    ) |>
    dplyr::slice(1, .by = bcs_id) |>
    dplyr::mutate(tier = assign_tier(score, margin, n_cand)) |>
    dplyr::select(bcs_id, ncessch, score, margin, n_cand, tier)
}

#' Confidence tier from a best score
#'
#' Same rule as `pick_best_candidates()` (building_matching.R); the cutoffs
#' are arguments so they can be moved.
#'
#' @param score,margin,n_cand Best score, its lead over the runner-up, and the
#'   number of candidates of the building.
#' @param accept_min Lowest score that is accepted at all (low tier).
#' @param medium_min Lowest score of the medium tier.
#' @param high_min,high_margin High tier: score at least `high_min` and
#'   `high_margin` ahead of the runner-up.
#' @param single_min High tier for a building with one candidate.
#' @return Character vector: high, medium, low or none.
assign_tier <- function(score, margin, n_cand, accept_min = 20,
                        medium_min = 40, high_min = 60, high_margin = 10,
                        single_min = 45) {
  dplyr::case_when(
    (score >= high_min & (is.na(margin) | margin >= high_margin)) |
      (n_cand == 1 & score >= single_min) ~ "high",
    score >= medium_min ~ "medium",
    score >= accept_min ~ "low",
    .default = "none"
  )
}

#' Compare a scenario with the baseline
#'
#' @param base,scenario Outputs of `rescore_best()`.
#' @return One-row tibble of shares of buildings (percent).
compare_scenarios <- function(base, scenario) {
  k <- dplyr::inner_join(
    base, scenario, by = dplyr::join_by(bcs_id), suffix = c("_0", "_1")
  )
  was_matched <- k$tier_0 != "none"
  now_matched <- k$tier_1 != "none"

  tibble::tibble(
    pct_school_changed = 100 * mean(k$ncessch_0 != k$ncessch_1),
    pct_school_changed_among_matched = 100 * mean(
      (k$ncessch_0 != k$ncessch_1)[was_matched & now_matched]
    ),
    pct_tier_changed = 100 * mean(k$tier_0 != k$tier_1),
    pct_matched_to_unmatched = 100 * mean(was_matched & !now_matched),
    pct_unmatched_to_matched = 100 * mean(!was_matched & now_matched)
  )
}
