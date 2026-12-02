test_that("cattle pseudoherd falls back when aggregate flow rates are missing", {
  data("mock_data", package = "FADN2Footprint")
  mock_farms <- mock_data$fadn_fict
  row <- which(
    as.character(mock_farms$TF14) == "45" &
      as.numeric(mock_farms$YEAR) >= 2017
  )[1]
  object <- data_4FADN2Footprint(mock_farms[row, , drop = FALSE])

  flow_vars <- c("ON", "CN", "PN", "SN", "SSN", "SRN")
  object@herd <- object@herd |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(flow_vars),
      ~ dplyr::if_else(species == "cattle", 0, .x)
    ))

  pseudoherd <- f_pseudoherd_cattle(object)
  meat_with_observed_animals <- pseudoherd$pseudoherd |>
    dplyr::filter(
      species == "cattle",
      Qobs_meat > 0,
      !grepl("_(rearing|slaughter)$", FADN_code_letter)
    )

  expect_gt(nrow(meat_with_observed_animals), 0)
  expect_false(anyNA(meat_with_observed_animals$Q_max))
})

test_that("meat breeders are calved cows and replacement heifers are fattening", {
  data("mock_data", package = "FADN2Footprint")
  mock_farms <- mock_data$fadn_fict
  row <- which(as.numeric(mock_farms$YEAR) >= 2017)[1]
  object <- data_4FADN2Footprint(mock_farms[row, , drop = FALSE])
  id_cols <- object@traceability$id_cols
  parameters <- f_herd_rearing_param_cattle(object) |>
    dplyr::mutate(
      LCOWDAIR_Qobs = 0, rt_LBOV1 = 1, offspring_cows = 1,
      rt_LBOV1_2M_slaughter = 1, rt_LBOV2 = 1,
      rt_LBOV1_2F_fattening_slaughter = 1, rt_LHEIFFAT = 1,
      rt_LHEIFBRE = 0.5, rt_LBOV1_2F_breeders = 1,
      LBOV1_2M_SSN = 0, LBOV1_2M_Fout = 0,
      LBOV1_2F_SSN = 0, LBOV1_2F_Fout = 10,
      LBOV1_2F_fattening_Fout = 0, LBOV1_2F_breeders_Fout = 10,
      LBOV1_SSN = 1, LBOV1_Fout = 2
    )
  activities <- object@farm |>
    dplyr::select(dplyr::all_of(id_cols)) |>
    tidyr::expand_grid(
      FADN_code_letter = c(
        "LHEIFBRE", "LBOV1_2F", "LBOV1_2F_fattening",
        "LBOV1_2F_breeders"
      )
    ) |>
    dplyr::mutate(
      Qobs = c(30, 30, 10, 20),
      Qobs_meat = Qobs,
      Qobs_milk = 0,
      species = "cattle"
    )
  local_mocked_bindings(
    f_herd_rearing_param_cattle = function(object) parameters,
    f_herd_activities = function(object) activities,
    .package = "FADN2Footprint"
  )

  result <- f_pseudoherd_cattle(object)$pseudoherd
  get_value <- function(code, column) {
    result[[column]][result$FADN_code_letter == code]
  }
  expect_equal(get_value("LHEIFBRE", "Q_max"), "fattening")
  expect_equal(get_value("LHEIFBRE", "Qeq_meat"), 30)
  expect_equal(get_value("LBOV1_2F_breeders", "Qeq_meat"), 20)
  expect_equal(get_value("LCOWOTH", "Qeq_meat"), 40)

  # Observed dairy cows count towards the total without being subtracted twice.
  parameters$LCOWDAIR_Qobs <- 10
  activities <- dplyr::bind_rows(
    activities,
    activities[1, ] |>
      dplyr::mutate(
        FADN_code_letter = "LCOWDAIR", Qobs = 10,
        Qobs_meat = 0, Qobs_milk = 10
      )
  )
  result <- f_pseudoherd_cattle(object)$pseudoherd
  expect_equal(get_value("LCOWOTH", "Qeq_meat"), 30)

  # The physical mixed category is counted once even if its pathway-level
  # milk allocation is larger than the original breeding pathway share.
  activities$Qobs_meat[activities$FADN_code_letter == "LBOV1_2F"] <- 10
  result <- f_pseudoherd_cattle(object)$pseudoherd
  expect_equal(get_value("LBOV1_2F_breeders", "Qeq_meat"), 0)
  expect_equal(get_value("LCOWOTH", "Qeq_meat"), 16.67)

  # A cow-dominated herd distributes the missing intermediate animals
  # across both replacement and slaughter pathways, not to breeders.
  parameters$LCOWDAIR_Qobs <- 0
  activities <- dplyr::filter(activities, FADN_code_letter != "LCOWDAIR")
  activities$Qobs_meat[activities$FADN_code_letter == "LBOV1_2F"] <- 30
  activities <- dplyr::bind_rows(
    activities,
    activities[1, ] |>
      dplyr::mutate(FADN_code_letter = "LCOWOTH", Qobs = 100, Qobs_meat = 100)
  )
  result <- f_pseudoherd_cattle(object)$pseudoherd
  expect_equal(get_value("LCOWOTH", "Q_max"), "breeders")
  expect_equal(get_value("LCOWOTH", "Qeq_meat"), 100)
  expect_equal(get_value("LHEIFBRE", "Qeq_meat"), 37.5)
  expect_equal(get_value("LBOV1_2F_fattening", "Qeq_meat"), 12.5)
  expect_equal(get_value("LBOV1_2F_breeders", "Qeq_meat"), 25)
  expect_equal(get_value("LBOV1_2F", "Qeq_meat"), 37.5)
})

test_that("cattle meat balance uses one milk renewal flow across stages", {
  data("mock_data", package = "FADN2Footprint")
  mock_farms <- mock_data$fadn_fict
  row <- which(as.numeric(mock_farms$YEAR) >= 2017)[1]
  object <- data_4FADN2Footprint(mock_farms[row, , drop = FALSE])
  id_cols <- object@traceability$id_cols
  parameters <- f_herd_rearing_param_cattle(object) |>
    dplyr::mutate(
      LCOWDAIR_Qobs = 20,
      rt_LCOWDAIR = 1,
      rt_LBOV1 = 1,
      offspring_cows = 1,
      rt_LBOV1_2M_slaughter = 1,
      rt_LBOV2 = 1,
      rt_LBOV1_2F_fattening_slaughter = 1,
      rt_LHEIFBRE = 1,
      rt_LBOV1_2F_breeders = 1,
      LBOV1_2M_SSN = 0,
      LBOV1_2M_Fout = 0,
      LBOV1_2F_SSN = 0,
      LBOV1_2F_Fout = 10,
      LBOV1_2F_fattening_Fout = 0,
      LBOV1_2F_breeders_Fout = 10,
      LBOV1_SSN = 1,
      LBOV1_Fout = 2
    )
  activities <- object@farm |>
    dplyr::select(dplyr::all_of(id_cols)) |>
    tidyr::expand_grid(
      FADN_code_letter = c(
        "LCOWDAIR", "LCOWOTH", "LBOV1", "LHEIFBRE", "LBOV1_2F",
        "LBOV1_2F_fattening", "LBOV1_2F_breeders"
      )
    ) |>
    dplyr::mutate(
      Qobs = dplyr::case_when(
        FADN_code_letter == "LCOWDAIR" ~ 20,
        FADN_code_letter == "LCOWOTH" ~ 5,
        FADN_code_letter == "LBOV1" ~ 20,
        FADN_code_letter == "LHEIFBRE" ~ 200,
        FADN_code_letter == "LBOV1_2F" ~ 30,
        FADN_code_letter == "LBOV1_2F_fattening" ~ 10,
        .default = 20
      ),
      Qobs_milk = dplyr::case_when(
        FADN_code_letter == "LCOWDAIR" ~ 20,
        FADN_code_letter %in% c("LHEIFBRE", "LBOV1_2F_breeders") ~ 20,
        .default = 0
      ),
      Qobs_meat = pmax(Qobs - Qobs_milk, 0),
      species = "cattle"
    )
  testthat::local_mocked_bindings(
    f_herd_rearing_param_cattle = function(...) parameters,
    f_herd_activities = function(...) activities,
    .package = "FADN2Footprint"
  )

  first_result <- f_pseudoherd_cattle(object)$pseudoherd
  meat_rows <- first_result |>
    dplyr::filter(species == "cattle", Qobs_meat > 0)
  expect_false(anyNA(meat_rows$Q_max))
  expect_true(all(is.finite(meat_rows$Qeq_meat)))
  expect_equal(
    first_result$Qeq_meat[first_result$FADN_code_letter == "LCOWOTH"],
    105
  )

  activities$Qobs_milk[activities$FADN_code_letter == "LHEIFBRE"] <- 10
  second_result <- f_pseudoherd_cattle(object)$pseudoherd
  expect_equal(
    second_result$Qeq_meat[match(
      first_result$FADN_code_letter, second_result$FADN_code_letter
    )],
    first_result$Qeq_meat
  )
})
