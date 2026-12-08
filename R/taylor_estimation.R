#' Taylor-series estimator for election vote shares
#'
#' Estimate party vote shares and participation from a stratified sample of
#' polling stations. Variances use Taylor-series linearization from the
#' \code{survey} package. Each row is one sampled station and the sampling
#' design is simple random sampling without replacement within strata.
#'
#' The full sampling frame supplies the number of stations in each stratum and
#' the \code{ln} nominal-list values. When every stratum in the frame has at
#' least one observed station, estimates and standard errors use standard
#' Taylor-series linearization directly on the stratified design. When one or
#' more strata have no observed stations, a warning is emitted: point estimates
#' are computed deterministically from the observed strata (matching
#' \code{ratio_estimation()}), and standard errors combine \code{n_collapses}
#' uniform random stratum merges using Rubin's rules (average within-collapse
#' Taylor variance plus between-collapse variance of the ratio estimates).
#' Provide \code{seed} to make the multiple-collapse variance repeatable.
#' Singleton strata use the \code{survey} package's adjusted variance policy;
#' non-census samples with only a single observed station return an error
#' because variance cannot be estimated from one unit. If \code{data_tbl} is an
#' early snapshot, its rows are analyzed as observed; this function does not
#' apply a separate coverage adjustment.
#'
#' Party shares are ratios of estimated party-vote totals to the estimated
#' total across the selected party columns. Participation is the ratio of the
#' estimated vote total to the estimated nominal total, using \code{ln} from
#' the sampling frame joined to observed stations by ID. It does not use a
#' sample-side \code{LISTA_NOMINAL} column. Stations with \code{ln == 0} (such
#' as special polling stations) are kept as-is, contributing their votes to the
#' numerator and \code{0} to the denominator, matching \code{ratio_estimation()}.
#' Estimates and confidence bounds are expressed in percentage points. Bounds
#' use a t reference distribution when design degrees of freedom are positive
#' and a normal approximation when they are zero. If the Taylor standard error
#' is not finite, the function returns an error instead of bounds.
#'
#' @param data_tbl Tibble of sampled polling stations. It must contain the
#'   station ID, stratum, and selected party vote-count columns.
#' @param stratum Unquoted variable identifying each station's stratum. It must
#'   have the same name in \code{data_tbl} and \code{sampling_frame}.
#' @param id_station Unquoted variable identifying each polling station. IDs
#'   must be unique in both inputs and use the same values in the sample and
#'   frame.
#' @param sampling_frame Tibble containing the full station frame, including
#'   \code{id_station}, \code{stratum}, and a numeric \code{ln} column with
#'   nominal-list counts.
#' @param parties Unquoted variables or tidyselect expression identifying the
#'   party vote-count columns in \code{data_tbl}.
#' @param conf_level Confidence level for the reported bounds. A t
#'   reference distribution is used when design degrees of freedom are
#'   positive; a normal approximation is used when they are zero if the
#'   adjusted Taylor standard error is finite. Defaults to \code{0.95}.
#' @param seed Optional non-negative integer used to make empty-stratum
#'   multiple-collapse variance repeatable. Ignored when all frame strata are
#'   observed. If \code{NULL}, the current random-number state is used.
#' @param n_collapses Integer (\code{>= 2}) giving the number of random
#'   empty-stratum merges combined via Rubin's rules when empty strata are
#'   present. Ignored when all frame strata are observed. Defaults to
#'   \code{30L}.
#' @return A tibble with one row per party plus a \code{part} row, and columns
#'   \code{party}, \code{prop}, \code{std_error}, \code{inf}, and \code{sup}.
#' @examples
#' frame <- tibble::tibble(
#'   station = 1:8,
#'   stratum = rep(c("A", "B"), each = 4),
#'   ln = rep(100, 8),
#'   party_a = c(10, 30, 50, 70, 20, 40, 60, 80),
#'   party_b = c(90, 70, 50, 30, 80, 60, 40, 20)
#' )
#' sample <- frame[c(1, 2, 5, 6), ]
#' taylor_estimation(
#'   sample, stratum = stratum, id_station = station,
#'   sampling_frame = frame, parties = party_a:party_b, seed = 1
#' )
#' @export
taylor_estimation <- function(data_tbl, stratum, id_station, sampling_frame,
                              parties, conf_level = 0.95, seed = NULL,
                              n_collapses = 30L) {
  if (length(conf_level) != 1L || !is.numeric(conf_level) ||
      is.na(conf_level) || !is.finite(conf_level) ||
      conf_level <= 0 || conf_level >= 1) {
    stop("'conf_level' must be a single number between 0 and 1.",
         call. = FALSE)
  }
  if (!is.null(seed) && (length(seed) != 1L || !is.numeric(seed) ||
                         is.na(seed) || !is.finite(seed) || seed < 0 ||
                         seed > .Machine$integer.max ||
                         seed != floor(seed))) {
    stop("'seed' must be NULL or a single non-negative integer.",
         call. = FALSE)
  }
  if (length(n_collapses) != 1L || !is.numeric(n_collapses) ||
      is.na(n_collapses) || !is.finite(n_collapses) || n_collapses < 2 ||
      n_collapses > .Machine$integer.max ||
      n_collapses != floor(n_collapses)) {
    stop("'n_collapses' must be a single integer >= 2.", call. = FALSE)
  }
  n_collapses <- as.integer(n_collapses)

  sample_data <- data_tbl |>
    dplyr::ungroup() |>
    dplyr::select({{ id_station }}, {{ stratum }}, {{ parties }}) |>
    dplyr::rename(.qc_id = {{ id_station }},
                  .qc_stratum = {{ stratum }})
  party_names <- setdiff(names(sample_data), c(".qc_id", ".qc_stratum"))
  if (length(party_names) == 0L) {
    stop("Select at least one party vote-count column.", call. = FALSE)
  }
  if ("part" %in% party_names) {
    stop("A party column cannot be named 'part'.", call. = FALSE)
  }
  if (!all(vapply(sample_data[party_names], is.numeric, logical(1)))) {
    stop("All selected party vote-count columns must be numeric.",
         call. = FALSE)
  }
  party_values <- as.matrix(sample_data[party_names])
  if (any(!is.finite(party_values)) || any(party_values < 0)) {
    stop("Party vote counts must be finite, non-missing, and non-negative.",
         call. = FALSE)
  }

  vote_columns <- paste0(".qc_vote_", seq_along(party_names))
  names(sample_data)[match(party_names, names(sample_data))] <- vote_columns

  frame_data <- sampling_frame |>
    dplyr::ungroup() |>
    dplyr::select({{ id_station }}, {{ stratum }}, ln) |>
    dplyr::rename(.qc_id = {{ id_station }},
                  .qc_stratum = {{ stratum }},
                  .qc_ln = ln)

  if (nrow(frame_data) == 0L) {
    stop("'sampling_frame' must contain at least one station.", call. = FALSE)
  }
  if (nrow(sample_data) == 0L) {
    stop("'data_tbl' must contain at least one observed station.",
         call. = FALSE)
  }
  if (anyNA(frame_data$.qc_id) || anyNA(frame_data$.qc_stratum)) {
    stop("Frame station IDs and strata cannot be missing.", call. = FALSE)
  }
  if (anyNA(sample_data$.qc_id) || anyNA(sample_data$.qc_stratum)) {
    stop("Sample station IDs and strata cannot be missing.", call. = FALSE)
  }
  if (anyDuplicated(frame_data$.qc_id)) {
    stop("Station IDs must be unique in 'sampling_frame'.", call. = FALSE)
  }
  if (anyDuplicated(sample_data$.qc_id)) {
    stop("Station IDs must be unique in 'data_tbl'.", call. = FALSE)
  }
  if (!is.numeric(frame_data$.qc_ln) || any(!is.finite(frame_data$.qc_ln)) ||
      any(frame_data$.qc_ln < 0)) {
    stop("'sampling_frame$ln' must be numeric, finite, and non-negative.",
         call. = FALSE)
  }

  frame_data$.qc_id <- as.character(frame_data$.qc_id)
  sample_data$.qc_id <- as.character(sample_data$.qc_id)
  frame_data$.qc_stratum <- as.character(frame_data$.qc_stratum)
  sample_data$.qc_stratum <- as.character(sample_data$.qc_stratum)
  if (anyDuplicated(frame_data$.qc_id) ||
      anyDuplicated(sample_data$.qc_id)) {
    stop("Station IDs must remain unique after converting them to character.",
         call. = FALSE)
  }

  sample_data <- dplyr::left_join(
    sample_data,
    frame_data |>
      dplyr::select(.qc_id, .qc_frame_stratum = .qc_stratum, .qc_ln),
    by = ".qc_id"
  )
  if (anyNA(sample_data$.qc_frame_stratum)) {
    stop("Every sampled station must be present in 'sampling_frame'.",
         call. = FALSE)
  }
  if (any(sample_data$.qc_stratum != sample_data$.qc_frame_stratum)) {
    stop("Sample and frame strata must agree for every station.",
         call. = FALSE)
  }

  frame_sizes <- frame_data |>
    dplyr::count(.qc_stratum, name = ".qc_N")
  observed_strata <- sort(unique(sample_data$.qc_stratum))
  empty_strata <- sort(setdiff(frame_sizes$.qc_stratum, observed_strata))

  base_sample <- sample_data |>
    dplyr::select(.qc_id, .qc_stratum, .qc_ln, dplyr::all_of(vote_columns))
  base_sample$.qc_total_votes <- rowSums(
    as.matrix(base_sample[vote_columns])
  )
  if (sum(base_sample$.qc_total_votes) <= 0) {
    stop("The observed sample has zero total votes across selected parties.",
         call. = FALSE)
  }
  if (sum(base_sample$.qc_ln) <= 0) {
    stop("The observed sample has zero total nominal-list count.",
         call. = FALSE)
  }

  stratum_sample_sizes <- base_sample |>
    dplyr::count(.qc_stratum, name = ".qc_n") |>
    dplyr::left_join(frame_sizes, by = ".qc_stratum")
  if (any(stratum_sample_sizes$.qc_n > stratum_sample_sizes$.qc_N)) {
    stop("Sample size cannot exceed the frame size in any stratum.",
         call. = FALSE)
  }

  is_census <- length(empty_strata) == 0L &&
    all(stratum_sample_sizes$.qc_n == stratum_sample_sizes$.qc_N)
  if (is_census) {
    party_totals <- vapply(
      vote_columns,
      function(column) sum(base_sample[[column]]),
      numeric(1)
    )
    total_votes <- sum(party_totals)
    party_estimates <- tibble::tibble(
      party = party_names,
      prop = 100 * party_totals / total_votes,
      std_error = 0,
      inf = 100 * party_totals / total_votes,
      sup = 100 * party_totals / total_votes
    )
    participation_estimate <- tibble::tibble(
      party = "part",
      prop = 100 * total_votes / sum(base_sample$.qc_ln),
      std_error = 0,
      inf = 100 * total_votes / sum(base_sample$.qc_ln),
      sup = 100 * total_votes / sum(base_sample$.qc_ln)
    )
    return(
      dplyr::bind_rows(party_estimates, participation_estimate) |>
        dplyr::arrange(dplyr::desc(prop))
    )
  }

  if (nrow(base_sample) == 1L) {
    stop(
      "Cannot estimate Taylor standard errors from a single observed station in a non-census sample.",
      call. = FALSE
    )
  }

  old_survey_options <- options("survey.lonely.psu")
  on.exit(do.call(options, old_survey_options), add = TRUE)
  options(survey.lonely.psu = "adjust")

  observed_design_data <- base_sample |>
    dplyr::left_join(frame_sizes, by = ".qc_stratum")
  observed_design <- survey::svydesign(
    id = ~.qc_id,
    strata = ~.qc_stratum,
    fpc = ~.qc_N,
    data = observed_design_data,
    nest = TRUE
  )
  design_df <- survey::degf(observed_design)
  if (!is.finite(design_df) || design_df < 0) {
    stop("The sample design has invalid degrees of freedom for Taylor intervals.",
         call. = FALSE)
  }
  interval_df <- if (design_df == 0) Inf else design_df

  ratio_specs <- tibble::tibble(
    numerator = c(vote_columns, ".qc_total_votes"),
    denominator = c(rep(".qc_total_votes", length(vote_columns)), ".qc_ln"),
    party = c(party_names, "part")
  )

  fit_design_ratios <- function(design) {
    purrr::pmap_dfr(ratio_specs, function(numerator, denominator, party) {
      ratio_fit <- survey::svyratio(
        numerator = stats::as.formula(paste0("~", numerator)),
        denominator = stats::as.formula(paste0("~", denominator)),
        design = design
      )
      estimate <- as.numeric(stats::coef(ratio_fit)[1])
      standard_error <- as.numeric(survey::SE(ratio_fit)[1])
      if (!is.finite(estimate) || !is.finite(standard_error)) {
        stop("The Taylor estimate or standard error is not finite for party '",
             party, "'.",
             call. = FALSE)
      }
      tibble::tibble(
        party = party,
        estimate = estimate,
        se = standard_error
      )
    })
  }

  observed_fits <- fit_design_ratios(observed_design)
  critical_value <- stats::qt(1 - (1 - conf_level) / 2, df = interval_df)

  if (length(empty_strata) == 0L) {
    return(
      tibble::tibble(
        party = observed_fits$party,
        prop = 100 * observed_fits$estimate,
        std_error = 100 * observed_fits$se,
        inf = 100 * (observed_fits$estimate - critical_value * observed_fits$se),
        sup = 100 * (observed_fits$estimate + critical_value * observed_fits$se)
      ) |>
        dplyr::arrange(dplyr::desc(prop))
    )
  }

  if (length(observed_strata) == 1L) {
    warning(
      sprintf(
        paste0(
          "%d of %d frame strata have no observed stations and only 1 stratum ",
          "is observed; using collapsed-stratum Taylor variance (between-stratum ",
          "variance cannot be estimated)."
        ),
        length(empty_strata), nrow(frame_sizes)
      ),
      call. = FALSE
    )
    collapsed_design_data <- base_sample |>
      dplyr::mutate(.qc_N = sum(frame_sizes$.qc_N))
    collapsed_design <- survey::svydesign(
      id = ~.qc_id,
      strata = ~.qc_stratum,
      fpc = ~.qc_N,
      data = collapsed_design_data,
      nest = TRUE
    )
    collapsed_fits <- fit_design_ratios(collapsed_design)
    return(
      tibble::tibble(
        party = observed_fits$party,
        prop = 100 * observed_fits$estimate,
        std_error = 100 * collapsed_fits$se,
        inf = 100 * (observed_fits$estimate - critical_value * collapsed_fits$se),
        sup = 100 * (observed_fits$estimate + critical_value * collapsed_fits$se)
      ) |>
        dplyr::arrange(dplyr::desc(prop))
    )
  }

  warning(
    sprintf(
      paste0(
        "%d of %d frame strata have no observed stations; ",
        "using unmerged point estimates with Rubin's multiple-collapse ",
        "Taylor variance (%d collapses)."
      ),
      length(empty_strata), nrow(frame_sizes), n_collapses
    ),
    call. = FALSE
  )

  merge_draws <- draw_empty_stratum_targets(
    empty_strata, observed_strata, n_draws = n_collapses, seed = seed
  )
  base_stratum_map <- stats::setNames(frame_sizes$.qc_stratum,
                                      frame_sizes$.qc_stratum)
  collapse_results <- purrr::map(seq_len(n_collapses), function(draw_idx) {
    stratum_map <- base_stratum_map
    stratum_map[empty_strata] <- merge_draws[[draw_idx]]
    collapsed_sizes <- frame_sizes |>
      dplyr::mutate(.qc_collapsed_stratum = unname(stratum_map[.qc_stratum])) |>
      dplyr::group_by(.qc_collapsed_stratum) |>
      dplyr::summarise(.qc_N = sum(.qc_N), .groups = "drop")
    collapsed_design_data <- base_sample |>
      dplyr::mutate(.qc_collapsed_stratum = unname(stratum_map[.qc_stratum])) |>
      dplyr::left_join(collapsed_sizes, by = ".qc_collapsed_stratum") |>
      dplyr::select(.qc_id, .qc_stratum = .qc_collapsed_stratum,
                    .qc_N, .qc_ln, .qc_total_votes,
                    dplyr::all_of(vote_columns))
    collapsed_design <- survey::svydesign(
      id = ~.qc_id,
      strata = ~.qc_stratum,
      fpc = ~.qc_N,
      data = collapsed_design_data,
      nest = TRUE
    )
    fit_design_ratios(collapsed_design)
  })

  est_matrix <- do.call(cbind, lapply(collapse_results, function(res) res$estimate))
  var_matrix <- do.call(cbind, lapply(collapse_results, function(res) res$se^2))
  rubin_se <- vapply(seq_len(nrow(observed_fits)), function(row_idx) {
    mean_within <- mean(var_matrix[row_idx, ])
    between <- stats::var(est_matrix[row_idx, ])
    sqrt(mean_within + (1 + 1 / n_collapses) * between)
  }, numeric(1))

  tibble::tibble(
    party = observed_fits$party,
    prop = 100 * observed_fits$estimate,
    std_error = 100 * rubin_se,
    inf = 100 * (observed_fits$estimate - critical_value * rubin_se),
    sup = 100 * (observed_fits$estimate + critical_value * rubin_se)
  ) |>
    dplyr::arrange(dplyr::desc(prop))
}


draw_empty_stratum_targets <- function(empty_strata, observed_strata,
                                       n_draws = 1L, seed = NULL) {
  if (length(empty_strata) == 0L) {
    return(list())
  }
  draw_all <- function() {
    lapply(seq_len(n_draws), function(i) {
      sample(observed_strata, size = length(empty_strata), replace = TRUE)
    })
  }
  if (is.null(seed)) {
    return(draw_all())
  }

  has_random_seed <- exists(".Random.seed", envir = .GlobalEnv,
                            inherits = FALSE)
  if (has_random_seed) {
    old_random_seed <- get(".Random.seed", envir = .GlobalEnv,
                           inherits = FALSE)
  }
  on.exit({
    if (has_random_seed) {
      assign(".Random.seed", old_random_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv,
                      inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(as.integer(seed))
  draw_all()
}
