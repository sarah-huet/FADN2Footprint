crt_script <- system.file(
  "scripts", "build_UNFCCC_data_CRT.R", package = "FADN2Footprint"
)
if (!nzchar(crt_script)) {
  crt_script <- testthat::test_path(
    "..", "..", "inst", "scripts", "build_UNFCCC_data_CRT.R"
  )
}
crt_expressions <- parse(crt_script)
assignment_names <- vapply(crt_expressions, function(expr) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]])) {
    as.character(expr[[2]])
  } else {
    ""
  }
}, character(1))

prt_swine <- utils::read.csv(
  testthat::test_path("fixtures", "crt-prt-2020-swine.csv"),
  stringsAsFactors = FALSE
)
prt_swine$YEAR <- as.character(prt_swine$year)

build_crt_test_tables <- function(rows) {
  env <- new.env(parent = environment())
  env$crt <- rows
  env$data_extra <- FADN2Footprint:::data_extra
  sys.source(
    file.path(dirname(crt_script), "unfccc_mcf_units.R"),
    envir = env
  )
  # Exercise the real transformations without archive checks or dataset writes.
  start <- match("clean_category", assignment_names)
  end <- match("UNFCCC_table3Bas2", assignment_names)
  for (i in seq.int(start, end)) {
    if (!assignment_names[[i]] %in% c("weight_rows", "UNFCCC_table3As2")) {
      eval(crt_expressions[[i]], envir = env)
    }
  }
  env
}

test_that("coded and plain swine labels retain complementary CRT values", {
  tables <- build_crt_test_tables(prt_swine)
  activity <- unique(tables$UNFCCC_table3Bas1[
    c("Animal_cat", "Population__size", "Typical_animal_mass_(average)",
      "alloc_clim_reg_Warm", "YEAR", "Country_ISO_3166_1_A3")
  ])

  expect_equal(nrow(activity), 1L)
  expect_identical(activity$Animal_cat, "swine")
  # CRT units are thousands of heads and kg/head, respectively.
  expect_equal(activity$Population__size, 2240.66666666667)
  expect_equal(activity[["Typical_animal_mass_(average)"]], 56.971139541803)
  expect_true(is.na(activity$alloc_clim_reg_Warm))
  expect_identical(activity$YEAR, "2020")
  expect_identical(activity$Country_ISO_3166_1_A3, "PRT")
  expect_equal(unique(tables$UNFCCC_table3Bas2$Population__size), 2240.66666666667)
})

test_that("duplicate livestock variables use the maximum nonmissing value", {
  duplicates <- prt_swine
  duplicates$category <- "3.B.3 Swine"
  duplicates$value <- NA_real_
  mass <- grepl("Typical animal mass", duplicates$variable)
  duplicates$value[mass] <- prt_swine$value[mass] + 1
  tables <- build_crt_test_tables(rbind(prt_swine, duplicates))

  expect_false(anyDuplicated(tables$bas1[
    c("iso3", "YEAR", "Animal_cat", "feature")
  ]) > 0L)
  expect_equal(unique(tables$UNFCCC_table3Bas1$Population__size), 2240.66666666667)
  expect_equal(
    unique(tables$UNFCCC_table3Bas1[["Typical_animal_mass_(average)"]]),
    57.971139541803
  )
  expect_true(all(is.na(tables$UNFCCC_table3Bas1$alloc_clim_reg_Warm)))
  expect_equal(unique(tables$UNFCCC_table3Bas2$MCF), 24.2068199198088)
})

test_that("genuine livestock subcategories still replace their aggregate", {
  rows <- prt_swine[
    grepl("Population size", prt_swine$variable) & prt_swine$category_code == "3.B.3",
  ]
  child <- rows
  child$category_code <- NA_character_
  child$category <- "Sows"
  child$cell <- "C19"
  child$value <- 100
  tables <- build_crt_test_tables(prt_swine)
  leaves <- tables$keep_leaf_categories(
    tables$add_category_context(rbind(rows, child))
  )

  expect_identical(leaves$category, "Sows")
  expect_equal(leaves$value, 100)
})
