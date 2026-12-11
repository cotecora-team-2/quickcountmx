taylor_frame <- tibble::tibble(
  station = 1:8,
  state = rep(c("A", "B"), each = 4),
  ln = c(80, 100, 120, 140, 110, 130, 150, 170),
  LISTA_NOMINAL = ln,
  party_a = c(10, 30, 50, 70, 20, 40, 60, 80),
  party_b = c(90, 70, 50, 30, 80, 60, 40, 20)
)

taylor_sample <- taylor_frame[c(1, 2, 5, 6), ]

manual_taylor_se <- function(frame, sample, estimate, numerator, denominator) {
  get_column <- function(data, column) {
    if (identical(column, "total_votes")) {
      rowSums(data[c("party_a", "party_b")])
    } else {
      data[[column]]
    }
  }

  denominator_total <- 0
  variance_total <- 0
  for (stratum_value in unique(sample$state)) {
    sample_h <- sample[sample$state == stratum_value, ]
    N_h <- sum(frame$state == stratum_value)
    n_h <- nrow(sample_h)
    y <- get_column(sample_h, numerator)
    x <- get_column(sample_h, denominator)
    denominator_total <- denominator_total + N_h / n_h * sum(x)
    variance_total <- variance_total +
      N_h^2 * (1 - n_h / N_h) * stats::var(y - estimate * x) / n_h
  }
  sqrt(variance_total) / denominator_total
}

test_that("Taylor point estimates match the existing ratio estimands", {
  frame_strata <- taylor_frame |>
    dplyr::count(state)
  ratio_estimates <- ratio_estimation(
    taylor_sample,
    stratum = state,
    data_stratum = frame_strata,
    n_stratum = n,
    parties = party_a:party_b,
    std_errors = FALSE
  )
  estimates <- taylor_estimation(
    taylor_sample,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b,
    seed = 1
  )

  matched <- estimates[match(ratio_estimates$party, estimates$party), ]
  expect_equal(matched$prop, ratio_estimates$prop, tolerance = 1e-10)
  expect_equal(sum(estimates$prop[estimates$party != "part"]), 100,
               tolerance = 1e-10)
  expect_true(all(estimates$inf <= estimates$prop))
  expect_true(all(estimates$prop <= estimates$sup))
})

test_that("Taylor standard errors use stratified SRS finite-population corrections", {
  estimates <- taylor_estimation(
    taylor_sample,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b,
    seed = 1
  )

  party_a_estimate <- estimates$prop[estimates$party == "party_a"] / 100
  expected_party_a_se <- manual_taylor_se(
    taylor_frame, taylor_sample, party_a_estimate,
    numerator = "party_a", denominator = "total_votes"
  ) * 100
  expect_equal(estimates$std_error[estimates$party == "party_a"],
               expected_party_a_se, tolerance = 1e-8)

  participation_estimate <- estimates$prop[estimates$party == "part"] / 100
  expected_participation_se <- manual_taylor_se(
    taylor_frame, taylor_sample, participation_estimate,
    numerator = "total_votes", denominator = "ln"
  ) * 100
  expect_equal(estimates$std_error[estimates$party == "part"],
               expected_participation_se, tolerance = 1e-8)

  design_df <- nrow(taylor_sample) - dplyr::n_distinct(taylor_sample$state)
  t_critical <- stats::qt(0.975, df = design_df)
  expect_equal(estimates$inf, estimates$prop - t_critical * estimates$std_error,
               tolerance = 1e-8)
  expect_equal(estimates$sup, estimates$prop + t_critical * estimates$std_error,
               tolerance = 1e-8)
})

test_that("zero design degrees of freedom use normal confidence bounds", {
  one_per_stratum <- taylor_frame[c(1, 5), ]
  estimates <- taylor_estimation(
    one_per_stratum,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b,
    seed = 1
  )
  z_critical <- stats::qnorm(0.975)

  expect_true(all(is.finite(unlist(estimates[c("std_error", "inf", "sup")]))))
  expect_equal(estimates$inf, estimates$prop - z_critical * estimates$std_error,
               tolerance = 1e-8)
  expect_equal(estimates$sup, estimates$prop + z_critical * estimates$std_error,
               tolerance = 1e-8)
})

test_that("participation uses frame ln rather than sample LISTA_NOMINAL", {
  sample_with_different_nominal <- taylor_sample |>
    dplyr::mutate(LISTA_NOMINAL = LISTA_NOMINAL + 1000)
  frame_nominal_result <- taylor_estimation(
    taylor_sample,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b,
    seed = 1
  )
  sample_nominal_result <- taylor_estimation(
    sample_with_different_nominal,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b,
    seed = 1
  )

  expect_equal(
    sample_nominal_result$prop[sample_nominal_result$party == "part"],
    frame_nominal_result$prop[frame_nominal_result$party == "part"]
  )
})

test_that("empty strata warn, keep deterministic point estimates, and use repeatable Rubin variance", {
  frame_with_empty_stratum <- dplyr::bind_rows(
    taylor_frame,
    taylor_frame |>
      dplyr::mutate(station = station + 8, state = "C")
  )
  observed_only <- taylor_estimation(
    taylor_sample,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b
  )
  set.seed(17)
  seed_before <- .Random.seed

  expect_warning(
    first <- taylor_estimation(
      taylor_sample,
      stratum = state,
      id_station = station,
      sampling_frame = frame_with_empty_stratum,
      parties = party_a:party_b,
      seed = 451,
      n_collapses = 10L
    ),
    "no observed stations"
  )
  expect_warning(
    second <- taylor_estimation(
      taylor_sample,
      stratum = state,
      id_station = station,
      sampling_frame = frame_with_empty_stratum,
      parties = party_a:party_b,
      seed = 451,
      n_collapses = 10L
    ),
    "no observed stations"
  )
  expect_warning(
    shuffled <- taylor_estimation(
      taylor_sample[rev(seq_len(nrow(taylor_sample))), ],
      stratum = state,
      id_station = station,
      sampling_frame = frame_with_empty_stratum,
      parties = party_a:party_b,
      seed = 451,
      n_collapses = 10L
    ),
    "no observed stations"
  )
  expect_warning(
    different_seed <- taylor_estimation(
      taylor_sample,
      stratum = state,
      id_station = station,
      sampling_frame = frame_with_empty_stratum,
      parties = party_a:party_b,
      seed = 999,
      n_collapses = 10L
    ),
    "no observed stations"
  )

  expect_equal(first, second)
  expect_equal(first, shuffled)
  expect_identical(.Random.seed, seed_before)
  expect_equal(first$prop, observed_only$prop, tolerance = 1e-10)
  expect_equal(different_seed$prop, observed_only$prop, tolerance = 1e-10)
  expect_true(all(first$std_error >= observed_only$std_error))
})

test_that("empty strata with a single observed stratum warn and return finite bounds", {
  one_stratum_sample <- taylor_frame[c(1, 2), ]
  expect_warning(
    estimates <- taylor_estimation(
      one_stratum_sample,
      stratum = state,
      id_station = station,
      sampling_frame = taylor_frame,
      parties = party_a:party_b
    ),
    "only 1 stratum is observed"
  )

  expect_true(all(is.finite(unlist(estimates[c("std_error", "inf", "sup")]))))
})

test_that("singleton strata use adjusted Taylor variance and restore survey options", {
  old_lonely_option <- getOption("survey.lonely.psu")
  singleton_sample <- taylor_frame[c(1, 5, 6), ]

  estimates <- taylor_estimation(
    singleton_sample,
    stratum = state,
    id_station = station,
    sampling_frame = taylor_frame,
    parties = party_a:party_b,
    seed = 1
  )

  expect_true(all(is.finite(unlist(estimates[c("std_error", "inf", "sup")]))))
  expect_identical(getOption("survey.lonely.psu"), old_lonely_option)
})

test_that("a complete census sample has zero standard errors and bounds", {
  census_frame <- tibble::tibble(
    station = 1:2,
    state = c("A", "B"),
    ln = c(100, 120),
    party_a = c(25, 40),
    party_b = c(75, 60)
  )
  estimates <- taylor_estimation(
    census_frame,
    stratum = state,
    id_station = station,
    sampling_frame = census_frame,
    parties = party_a:party_b
  )

  expect_true(all(estimates$std_error == 0))
  expect_equal(estimates$inf, estimates$prop)
  expect_equal(estimates$sup, estimates$prop)
})

test_that("invalid and empty samples fail with useful errors", {
  expect_error(
    taylor_estimation(
      taylor_sample[0, ],
      stratum = state,
      id_station = station,
      sampling_frame = taylor_frame,
      parties = party_a:party_b
    ),
    "at least one observed station"
  )

  no_votes <- taylor_sample |>
    dplyr::mutate(party_a = 0, party_b = 0)
  expect_error(
    taylor_estimation(
      no_votes,
      stratum = state,
      id_station = station,
      sampling_frame = taylor_frame,
      parties = party_a:party_b
    ),
    "zero total votes"
  )

  zero_nominal_frame <- taylor_frame |>
    dplyr::mutate(ln = 0)
  expect_error(
    taylor_estimation(
      taylor_sample,
      stratum = state,
      id_station = station,
      sampling_frame = zero_nominal_frame,
      parties = party_a:party_b
    ),
    "zero total nominal-list"
  )

  expect_error(
    taylor_estimation(
      taylor_frame[1, ],
      stratum = state,
      id_station = station,
      sampling_frame = taylor_frame,
      parties = party_a:party_b
    ),
    "single observed station"
  )

  expect_error(
    taylor_estimation(
      taylor_sample,
      stratum = state,
      id_station = station,
      sampling_frame = taylor_frame,
      parties = party_a:party_b,
      n_collapses = 1L
    ),
    "n_collapses"
  )

  empty_stratum_name_frame <- dplyr::bind_rows(
    taylor_frame,
    taylor_frame |>
      dplyr::mutate(station = station + 8, state = "")
  )
  expect_error(
    taylor_estimation(
      taylor_sample,
      stratum = state,
      id_station = station,
      sampling_frame = empty_stratum_name_frame,
      parties = party_a:party_b
    ),
    "empty strings"
  )

  empty_id_sample <- taylor_sample |>
    dplyr::mutate(station = ifelse(station == 1, "", as.character(station)))
  empty_id_frame <- taylor_frame |>
    dplyr::mutate(station = ifelse(station == 1, "", as.character(station)))
  expect_error(
    taylor_estimation(
      empty_id_sample,
      stratum = state,
      id_station = station,
      sampling_frame = empty_id_frame,
      parties = party_a:party_b
    ),
    "empty strings"
  )
})

test_that("Barnard-Rubin degrees of freedom handle zero within-stratum variance", {
  const_frame <- tibble::tibble(
    station = 1:12,
    state = rep(c("A", "B", "C"), each = 4),
    ln = rep(100, 12),
    party_a = rep(c(20, 80, 50), each = 4),
    party_b = rep(c(80, 20, 50), each = 4)
  )
  const_sample <- const_frame[c(1, 2, 5, 6), ]

  expect_warning(
    estimates <- taylor_estimation(
      const_sample,
      stratum = state,
      id_station = station,
      sampling_frame = const_frame,
      parties = party_a:party_b,
      seed = 42,
      n_collapses = 5L
    ),
    "no observed stations"
  )

  expect_true(all(is.finite(unlist(estimates[c("std_error", "inf", "sup")]))))
  party_a_row <- estimates[estimates$party == "party_a", ]
  expect_gt(party_a_row$std_error, 0)
  expect_equal(
    party_a_row$sup - party_a_row$prop,
    stats::qt(0.975, df = 4) * party_a_row$std_error,
    tolerance = 1e-8
  )
})
