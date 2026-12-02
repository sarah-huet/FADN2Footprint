test_that("broad crop categories average whole-crop dry matter references", {
  fractions <- getFromNamespace(".crop_dry_matter", "FADN2Footprint")()
  feed <- data_extra$feed_table_all_as_fed
  references <- c("Pea", "Faba_bean,_coloured_flowers",
                  "Faba_bean,_white_flowers", "Lupin,_blue", "Lupin,_white")
  expect_equal(
    fractions$crop_dm_fraction[fractions$FADN_code_letter == "CPEA"],
    mean(feed[["DM %"]][match(references, feed$feed_tables)]) / 100
  )
  expect_false("CPOT" %in% fractions$FADN_code_letter)
})

test_that("feed crops use the existing as-fed crosswalk when needed", {
  fractions <- getFromNamespace(".crop_dry_matter", "FADN2Footprint")()
  feed_crops <- data_extra$crops$FADN_code_letter[!is.na(data_extra$crops$feed_type)]
  expect_true(all(feed_crops %in% fractions$FADN_code_letter[
    is.finite(fractions$crop_dm_fraction)
  ]))

  soybean <- data_extra$crops$feed_tables[
    data_extra$crops$FADN_code_letter == "CSOYA"
  ]
  references <- unique(strsplit(soybean, "|", fixed = TRUE)[[1]])
  feed <- data_extra$feed_table_all_as_fed
  expect_equal(
    fractions$crop_dm_fraction[fractions$FADN_code_letter == "CSOYA"],
    mean(feed[["DM %"]][match(references, feed$feed_tables)]) / 100
  )
})

test_that("crop residues convert fresh yield but not Copernicus dry matter", {
  crops <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA",
    FADN_code_letter = c("CWHTC", "CFODMZ", "CPOT"),
    species = c("cereal", "cereal", "root_vegetable"),
    land_use_type = "arable",
    area_ha = 1, yield = 10,
    default_forage_yield = c(FALSE, TRUE, FALSE)
  )
  object <- methods::new(
    "FADN2Footprint", crop = crops,
    traceability = list(id_cols = c("ID", "YEAR", "COUNTRY"))
  )
  fertiliser <- dplyr::mutate(crops, N_ferti_min = 0, N_ferti_org = 0) |>
    dplyr::select(ID, YEAR, COUNTRY, FADN_code_letter, area_ha,
                  N_ferti_min, N_ferti_org)
  testthat::local_mocked_bindings(
    f_n_ferti = function(...) fertiliser,
    f_n_excr = function(...) NULL,
    .package = "FADN2Footprint"
  )
  expect_warning(
    result <- f_GHGE_n2o_msoils(object, overwrite = TRUE, return_components = TRUE),
    "mean crop dry matter fraction for: CPOT"
  )
  activity <- result$activity
  fractions <- getFromNamespace(".crop_dry_matter", "FADN2Footprint")()
  mean_fraction <- mean(fractions$crop_dm_fraction[is.finite(fractions$crop_dm_fraction)])
  expect_equal(activity$Crop_T[activity$FADN_code_letter == "CWHTC"], 8690)
  expect_equal(activity$Crop_T[activity$FADN_code_letter == "CFODMZ"], 10000)
  expect_equal(activity$Crop_T[activity$FADN_code_letter == "CPOT"], 10000 * mean_fraction)
  expect_true(activity$crop_dm_fraction_imputed[activity$FADN_code_letter == "CPOT"])
  expect_false(activity$crop_dm_fraction_imputed[activity$FADN_code_letter == "CWHTC"])
  expect_gt(activity$F_CR[activity$FADN_code_letter == "CPOT"], 0)
  expect_gt(activity$F_CR[activity$FADN_code_letter == "CWHTC"], 0)

  object@crop <- crops[crops$FADN_code_letter == "CPOT", ]
  expect_warning(
    only_unmapped <- f_GHGE_n2o_msoils(object, overwrite = TRUE, return_components = TRUE),
    "mean crop dry matter fraction for: CPOT"
  )
  expect_equal(only_unmapped$activity$Crop_T, 10000 * mean_fraction)

  testthat::local_mocked_bindings(
    .crop_dry_matter = function() tibble::tibble(
      FADN_code_letter = character(), crop_dm_fraction = numeric()
    ),
    .package = "FADN2Footprint"
  )
  expect_error(
    f_GHGE_n2o_msoils(object, overwrite = TRUE),
    "No crop dry matter fractions are available"
  )
})

test_that("as-fed feed quantities produce dry matter and nutrients", {
  crop <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA",
    FADN_code_letter = "CWHTC", prod_t = 10, sales_t = 0, yield = 5,
    default_forage_yield = FALSE, default_forage_prod = FALSE,
    default_sales_to_prod = FALSE
  )
  input <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA",
    feed_purch_concent_graz = 100
  )
  object <- methods::new(
    "FADN2Footprint", crop = crop, input = input,
    traceability = list(id_cols = c("ID", "YEAR", "COUNTRY"))
  )
  ration <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA",
    FADN_code_letter = "LCOWDAIR", Qobs = 1,
    Sailley_livestock = "Lait", Sailley_feed = "Dont_ble_tendre",
    th_DMI_t_livcat_y = 1
  )
  value <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA", species = "grazing",
    FADN_code_letter = "LCOWDAIR", feed_type = "feed_concent",
    Sailley_feed = "Dont_ble_tendre", th_crop_value_p100_feed_type = 1,
    euros_t = 10
  )
  testthat::local_mocked_bindings(
    f_feed_theo_ration = function(...) list(th_feed_ration = ration, th_feed_value = value),
    .package = "FADN2Footprint"
  )
  feed <- data_extra$feed_table_all_as_fed
  wheat <- feed[feed$feed_tables == "Wheat,_soft", ]
  produced <- f_feed_onfarm(object, overwrite = TRUE)
  purchased <- f_feed_offfarm(object, overwrite = TRUE)
  for (result in list(produced, purchased)) {
    expect_equal(result$DM_t_livcat, 10 * wheat[["DM %"]] / 100)
    expect_equal(result$GE_MJ_livcat, 10000 * wheat[["GE MJ/kg"]])
    expect_equal(result$CP_t_livcat, 10 * wheat[["CP %"]] / 100)
  }
  expect_equal(produced$yield, 5 * wheat[["DM %"]] / 100)

  object@crop$default_forage_prod <- TRUE
  object@crop$default_forage_yield <- TRUE
  object@crop$prod_t <- 10 * wheat[["DM %"]] / 100
  object@crop$sales_t <- 1
  object@crop$yield <- 5 * wheat[["DM %"]] / 100
  produced_dm <- f_feed_onfarm(object, overwrite = TRUE)
  expect_equal(produced_dm$DM_t_livcat, 9 * wheat[["DM %"]] / 100)
  expect_equal(produced_dm$GE_MJ_livcat, 9000 * wheat[["GE MJ/kg"]])
  expect_equal(produced_dm$yield, 5 * wheat[["DM %"]] / 100)

  object@crop$default_forage_yield <- FALSE
  object@crop$prod_t <- 10
  object@crop$sales_t <- 0
  object@crop$yield <- 5
  produced_from_fresh_yield <- f_feed_onfarm(object, overwrite = TRUE)
  expect_equal(produced_from_fresh_yield$DM_t_livcat, 10 * wheat[["DM %"]] / 100)

  object@crop$FADN_code_letter <- "CSOYA"
  object@crop$default_forage_prod <- FALSE
  ration$Sailley_feed <- "Oleoproteagineux"
  expect_no_warning(soy_feed <- f_feed_onfarm(object, overwrite = TRUE))
  fractions <- getFromNamespace(".crop_dry_matter", "FADN2Footprint")()
  soy_fraction <- fractions$crop_dm_fraction[fractions$FADN_code_letter == "CSOYA"]
  expect_equal(soy_feed$yield, 5 * soy_fraction)
})

test_that("purchased feed dry matter is estimated despite partial crop yield references", {
  categories <- c("Oleoproteagineux", "Autres_coproduits", "Huiles_vegetales")
  object <- methods::new(
    "FADN2Footprint",
    input = tibble::tibble(
      ID = "farm", YEAR = "2019", COUNTRY = "FRA",
      feed_purch_concent_graz = 100
    ),
    traceability = list(id_cols = c("ID", "YEAR", "COUNTRY"))
  )
  values <- tibble::tibble(
    ID = "farm", YEAR = "2019", COUNTRY = "FRA", species = "grazing",
    FADN_code_letter = "LCOWDAIR", feed_type = "feed_concent",
    Sailley_feed = categories, th_crop_value_p100_feed_type = 1 / 3,
    euros_t = 10
  )
  testthat::local_mocked_bindings(
    f_feed_theo_ration = function(...) list(th_feed_value = values),
    .package = "FADN2Footprint"
  )

  expect_warning(
    result <- f_feed_offfarm(object, overwrite = TRUE),
    "yield averages exclude crops without crop dry matter references"
  )
  expect_setequal(result$Sailley_feed, categories)
  expect_true(all(is.finite(result$yield)))

  for (category in categories) {
    mapping <- data_extra$Sailley_2021_feed_flows$feed_tables[
      data_extra$Sailley_2021_feed_flows$Sailley_feed == category
    ]
    feed_names <- strsplit(mapping, ";", fixed = TRUE)[[1]]
    feed <- data_extra$feed_table_all_as_fed
    dm_pc <- mean(feed[["DM %"]][match(feed_names, feed$feed_tables)])
    expect_equal(
      result$DM_t_livcat[result$Sailley_feed == category],
      (10 / 3) * dm_pc / 100
    )
  }
})
