test_that("manure CH4 factors use the previous year then same-year peers", {
  fallback <- getFromNamespace("h_unfccc_ch4_mcf_fallback", "FADN2Footprint")
  reference <- data.frame(
    FADN_code_letter = c(rep("A", 8), "B"),
    Country_ISO_3166_1_A3 = c("FRA", "FRA", "FRA", "DEU", "ITA",
                             "ESP", "ESP", "DEU", "DEU"),
    YEAR = c("2018", "2019", "2020", "2020", "2020",
             "2018", "2019", "2021", "2020"),
    sum_MCF_AWMS = c(0.1, 0.2, NA, 0.3, 0.5, 0.9, NA, 0.8, 0.7)
  )
  data <- data.frame(
    id = 1:7,
    FADN_code_letter = c("A", "A", "A", "A", "A", "B", "C"),
    Country_ISO_3166_1_A3 = c("FRA", "FRA", "ESP", "PRT", "ITA", "PRT", "PRT"),
    YEAR = c("2019", "2020", "2020", "2020", "2020", "2020", "2020")
  )

  expect_warning(
    result <- fallback(data, reference),
    "1 manure CH4 factor", fixed = TRUE
  )
  expect_equal(result$id, data$id)
  expect_equal(result$sum_MCF_AWMS, c(0.2, 0.2, 0.4, 0.4, 0.5, 0.7, NA))
  expect_named(result, c(names(data), "sum_MCF_AWMS"))

  data$YEAR <- as.integer(data$YEAR)
  reference$YEAR <- as.integer(reference$YEAR)
  expect_warning(
    numeric_result <- fallback(data, reference),
    "1 manure CH4 factor", fixed = TRUE
  )
  expect_equal(numeric_result$sum_MCF_AWMS, result$sum_MCF_AWMS)
})

test_that("manure CH4 emissions use the requested factor fallback", {
  data("mock_data", package = "FADN2Footprint", envir = environment())
  herd <- mock_data$fadn_fict[1, c("ID", "YEAR", "COUNTRY")]
  herd$COUNTRY <- "FRA"
  herd$YEAR <- "2020"
  herd$FADN_code_letter <- "LCOWDAIR"
  herd$species <- "cattle"
  herd$Qobs <- 2
  object <- methods::new(
    "FADN2Footprint", herd = herd,
    traceability = list(id_cols = c("ID", "YEAR", "COUNTRY"))
  )
  feed <- herd[c("ID", "YEAR", "COUNTRY", "FADN_code_letter", "species")]
  total <- feed
  total$GE_MJ_anim <- 3650
  total$DE_pc <- 60
  total$Ash_p100 <- 5
  detail <- feed
  detail$feed_type <- "feed_forage"
  detail$DM_t_anim <- 1
  inventory <- UNFCCC_data
  inventory$table3Bas1 <- data.frame(
    FADN_code_letter = "LCOWDAIR", Country_ISO_3166_1_A3 = "FRA",
    YEAR = "2020", Population__size = 100, check.names = FALSE
  )
  inventory$table3Bas1[["CH4_producing_potential_(Bo)(2)_(average)"]] <- 0.24
  factors <- data.frame(
    FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = c("FRA", "FRA", "DEU", "ITA"),
    YEAR = c("2019", "2020", "2020", "2020"),
    sum_MCF_AWMS = c(0.1, NA, 0.3, 0.5)
  )
  testthat::local_mocked_bindings(
    f_herd_feed = function(...) list(feed_intake = list(total = total, detail = detail)),
    h_unfccc_ch4_mcf_awms = function(...) factors,
    UNFCCC_data = inventory, .package = "FADN2Footprint"
  )
  vs <- (10 * (1 - 0.60) + 0.04 * 10) * (1 - 0.05) / 18.45
  coefficient <- vs * 365 * 0.24 * 0.67 * herd$Qobs * GWP[["CH4"]]

  result <- f_GHGE_ch4_manure(object, overwrite = TRUE)
  expect_equal(result$CH4_MM_kgCO2e_livcat, coefficient * 0.1)

  factors$sum_MCF_AWMS[1] <- NA
  result <- f_GHGE_ch4_manure(object, overwrite = TRUE)
  expect_equal(result$CH4_MM_kgCO2e_livcat, coefficient * 0.4)
})
