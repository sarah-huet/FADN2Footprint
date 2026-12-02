test_that("sheep pseudoherd reserves dairy animals and retains observed counts", {
  id_cols <- c("ID", "YEAR", "COUNTRY")
  reference <- reference_rearing_param$ref_overall$sheep
  reference_value <- function(parameter) {
    reference$median[match(parameter, reference$rearing_param)]
  }
  parameters <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA", NUTS2 = "FR10",
    LEWEBRE_Qobs = 10, LSHEPOTH_Qobs = 100,
    rt_LEWEBRE = reference_value("rt_b"),
    rt_LSHEPOTH = reference_value("rt_o"),
    offspring_LEWEBRE = reference_value("offspring"),
    LSHEPOTH_SSN = 0, LSHEPOTH_Fout = 0
  )
  activities <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA",
    FADN_code_letter = c("LEWEBRE", "LSHEPOTH"),
    Qobs = c(10, 100), Qobs_milk = c(5, 10), species = "sheep"
  )
  object <- methods::new(
    "FADN2Footprint",
    traceability = list(id_cols = id_cols)
  )
  testthat::local_mocked_bindings(
    f_herd_rearing_param_sheep = function(...) parameters,
    f_herd_activities = function(...) activities,
    .package = "FADN2Footprint"
  )

  result <- f_pseudoherd_sheep(object)$pseudoherd
  expect_equal(result$Qobs[result$FADN_code_letter == "LEWEBRE"], 10)
  expect_equal(result$Qobs[result$FADN_code_letter == "LSHEPOTH"], 100)
  expect_equal(result$Qeq_meat[result$FADN_code_letter == "LSHEPOTH"], 90)

  parameters$LSHEPOTH_Qobs <- 0
  activities <- activities[activities$FADN_code_letter == "LEWEBRE", ]
  activities$Qobs_milk <- 0
  result <- f_pseudoherd_sheep(object)$pseudoherd
  expect_gt(result$Qeq_meat[result$FADN_code_letter == "LSHEPOTH"], 0)
})

test_that("combined pseudoherd animals include sheep and preserve their Qobs", {
  id_cols <- c("ID", "YEAR", "COUNTRY")
  empty_pseudoherd <- tibble::tibble(
    FADN_code_letter = character(),
    Qobs = numeric(),
    Qeq_milk = numeric(),
    Qeq_meat = numeric(),
    Qeq_eggs = numeric(),
    species = character()
  )
  sheep_pseudoherd <- tibble::tibble(
    FADN_code_letter = "LEWEBRE",
    Qobs = 5,
    Qeq_milk = 5,
    Qeq_meat = NA_real_,
    Qeq_eggs = NA_real_,
    species = "sheep"
  )
  object <- methods::new(
    "FADN2Footprint",
    traceability = list(id_cols = id_cols)
  )
  testthat::local_mocked_bindings(
    f_herd_activities = function(...) tibble::tibble(),
    f_pseudoherd_cattle = function(...) list(pseudoherd = empty_pseudoherd),
    f_pseudoherd_sheep = function(...) list(pseudoherd = sheep_pseudoherd),
    f_pseudoherd_swine = function(...) list(pseudoherd = empty_pseudoherd),
    f_pseudoherd_poultry = function(...) list(pseudoherd = empty_pseudoherd),
    .package = "FADN2Footprint"
  )

  result <- f_pseudoherd_animals(object)
  expect_equal(result$Qobs, 5)
  expect_equal(result$Qofffarm, 0)
})
