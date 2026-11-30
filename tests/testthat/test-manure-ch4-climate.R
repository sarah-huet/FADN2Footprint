test_that("manure CH4 factors allocate population to climate regions", {
  reference <- getFromNamespace("h_unfccc_ch4_mcf_awms", "FADN2Footprint")
  activity <- data.frame(
    Animal_cat = c("dairy_a", "dairy_b"),
    FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA",
    YEAR = "2020",
    Population__size = c(100, 300),
    alloc_clim_reg_Cool = c(25, 100),
    alloc_clim_reg_Temperate = c(75, 0),
    alloc_clim_reg_Warm = c(0, 0)
  )
  systems <- data.frame(
    Animal_cat = c("dairy_a", "dairy_a", "dairy_a", "dairy_b"),
    FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA",
    YEAR = "2020",
    climate_region = c("Cool", "Cool", "Temperate", "Cool"),
    MMS = c("liquid", "solid", "liquid", "liquid"),
    AWMS = c(10, 15, 75, 100),
    MCF = c(10, 20, 20, 30)
  )

  result <- reference(activity, systems)
  # AWMS is a percentage of the total animal population, not of its region.
  expected <- (100 * (0.10 * 0.10 + 0.20 * 0.15 + 0.20 * 0.75) +
                 300 * 0.30) / 400
  expect_named(
    result,
    c("FADN_code_letter", "Country_ISO_3166_1_A3", "YEAR", "sum_MCF_AWMS")
  )
  expect_equal(nrow(result), 1L)
  expect_equal(result$sum_MCF_AWMS, expected)
})

test_that("inconsistent climate allocation is reported and left missing", {
  reference <- getFromNamespace("h_unfccc_ch4_mcf_awms", "FADN2Footprint")
  activity <- data.frame(
    Animal_cat = "dairy",
    FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA",
    YEAR = "2020",
    Population__size = 100,
    alloc_clim_reg_Cool = 0,
    alloc_clim_reg_Temperate = 100,
    alloc_clim_reg_Warm = 0
  )
  systems <- data.frame(
    Animal_cat = "dairy",
    FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA",
    YEAR = "2020",
    climate_region = "Cool",
    MMS = "liquid",
    AWMS = 10,
    MCF = 20
  )

  expect_warning(
    result <- reference(activity, systems),
    "climate allocation or population",
    fixed = TRUE
  )
  expect_true(is.na(result$sum_MCF_AWMS))

  activity$alloc_clim_reg_Cool <- NA_real_
  expect_warning(
    result <- reference(activity, systems),
    "climate allocation or population",
    fixed = TRUE
  )
  expect_true(is.na(result$sum_MCF_AWMS))

  activity$alloc_clim_reg_Cool <- 0
  activity$alloc_clim_reg_Temperate <- 0
  expect_warning(
    result <- reference(activity, systems),
    "climate allocation or population",
    fixed = TRUE
  )
  expect_true(is.na(result$sum_MCF_AWMS))

  activity$Population__size <- 0
  expect_equal(nrow(reference(activity, systems)), 0L)
})

test_that("zero climate allocations use other FADN categories in the same year", {
  allocate <- getFromNamespace("h_unfccc_climate_population", "FADN2Footprint")
  activity <- data.frame(
    Animal_cat = c("target", "b1", "b2", "b3", "c", "missing", "foreign", "old", "alone"),
    FADN_code_letter = c("A", "B", "B", "B", "C", "N", "D", "E", "Z"),
    Country_ISO_3166_1_A3 = c(rep("FRA", 6), "DEU", "FRA", "DEU"),
    YEAR = c(rep("2020", 7), "2019", "2019"),
    Population__size = 100,
    alloc_clim_reg_Cool = c(0, 10, 0, 0, 0, NA, 100, 100, 0),
    alloc_clim_reg_Temperate = c(0, 0, 50, 0, 0, NA, 0, 0, 0),
    alloc_clim_reg_Warm = c(0, 0, 0, 0, 100, NA, 0, 0, 0)
  )

  result <- allocate(activity)
  allocation <- function(animal) {
    rows <- result[result$Animal_cat == animal, ]
    rows$climate_allocation[match(c("Cool", "Temperate", "Warm"), rows$climate_region)]
  }
  # Average each other FADN code once, irrespective of its animal-category count.
  expect_equal(allocation("target"), c(25, 25, 50))
  expect_equal(allocation("b3"), c(0, 0, 100))
  expect_equal(allocation("b1"), c(100, 0, 0))
  expect_true(all(is.na(allocation("missing"))))
  expect_equal(allocation("alone"), c(0, 0, 0))
  totals <- aggregate(
    climate_allocation ~ Animal_cat, result, sum,
    subset = Animal_cat %in% c("target", "b1", "b2", "b3", "c")
  )
  expect_equal(totals$climate_allocation, rep(100, nrow(totals)))
})

test_that("a zero-allocation category can use its peer climate distribution", {
  reference <- getFromNamespace("h_unfccc_ch4_mcf_awms", "FADN2Footprint")
  activity <- data.frame(
    Animal_cat = c("target", "peer"),
    FADN_code_letter = c("LCOWDAIR", "LCOWOTH"),
    Country_ISO_3166_1_A3 = "FRA",
    YEAR = "2020",
    Population__size = 100,
    alloc_clim_reg_Cool = c(0, 25),
    alloc_clim_reg_Temperate = c(0, 75),
    alloc_clim_reg_Warm = 0
  )
  systems <- data.frame(
    Animal_cat = "target", FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA", YEAR = "2020",
    climate_region = c("Cool", "Temperate"), MMS = "liquid",
    AWMS = c(25, 75), MCF = c(10, 20)
  )
  result <- reference(activity, systems)
  expect_equal(result$sum_MCF_AWMS, 0.025 + 0.15)
})

test_that("manure CH4 uses regional population in emissions", {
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

  reference <- UNFCCC_data
  reference$table3Bas1 <- data.frame(
    Animal_cat = "dairy", FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA", YEAR = "2020",
    Population__size = 100, alloc_clim_reg_Cool = 25,
    alloc_clim_reg_Temperate = 75, alloc_clim_reg_Warm = 0,
    check.names = FALSE
  )
  reference$table3Bas1[["CH4_producing_potential_(Bo)(2)_(average)"]] <- 0.24
  reference$table3Bas2 <- data.frame(
    Animal_cat = "dairy", FADN_code_letter = "LCOWDAIR",
    Country_ISO_3166_1_A3 = "FRA", YEAR = "2020",
    climate_region = c("Cool", "Temperate"), MMS = "liquid",
    AWMS = c(25, 75), MCF = c(10, 20)
  )
  testthat::local_mocked_bindings(
    f_herd_feed = function(...) {
      list(feed_intake = list(total = total, detail = detail))
    },
    UNFCCC_data = reference, .package = "FADN2Footprint"
  )

  result <- f_GHGE_ch4_manure(object, overwrite = TRUE)
  vs <- (10 * (1 - 0.60) + 0.04 * 10) * (1 - 0.05) / 18.45
  expected <- vs * 365 * 0.24 * 0.67 * (0.25 * 0.10 + 0.75 * 0.20) *
    herd$Qobs * GWP[["CH4"]]
  expect_equal(nrow(result), 1L)
  expect_equal(result$CH4_MM_kgCO2e_livcat, expected)
})

test_that("French inventory factor retains the reported climate shares", {
  reference <- getFromNamespace("h_unfccc_ch4_mcf_awms", "FADN2Footprint")
  select_dairy <- function(data) {
    subset(
      data, Country_ISO_3166_1_A3 == "FRA" & YEAR == "2020" &
        FADN_code_letter == "LCOWDAIR" & Animal_cat == "dairy_cattle"
    )
  }
  activity <- select_dairy(UNFCCC_data$table3Bas1)
  systems <- select_dairy(UNFCCC_data$table3Bas2)
  result <- reference(activity, systems)
  expected <- sum(systems$MCF / 100 * systems$AWMS / 100, na.rm = TRUE)

  expect_gt(nrow(systems), 1L)
  expect_equal(result$sum_MCF_AWMS, expected, tolerance = 1e-10)
})
