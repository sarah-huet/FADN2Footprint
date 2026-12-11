# Internal parsers

# FARM CHARACTERISTICS ----

#' Parse and Structure Farm-Level Data from Harmonised FADN Input
#'
#' @description
#' An internal function that extracts and cleans farm-level variables from a
#' harmonised FADN data frame, and harmonises country naming conventions by
#' matching the \code{COUNTRY} column against a reference table. The result
#' is a tidy farm-level dataset enriched with standardised country identifiers.
#'
#' @details
#' ## Step 1 — Variable Selection and Cleaning
#' The following variable groups are selected from \code{df_harmonized}:
#' \itemize{
#'   \item **Identifiers** (\code{id_cols}): farm × year traceability columns.
#'   \item **French administrative identifiers**: \code{PACAGE}, \code{SIRET},
#'     \code{DEPCOM} (where available).
#'   \item **Localisation**: \code{COUNTRY}, \code{NUTS} region codes.
#'   \item **Farm representativeness weight**: \code{SYS02}.
#'   \item **Type of farming**: \code{TF_SUBP4}, \code{TF14}, \code{TF8}
#'     (FADN typology at different aggregation levels).
#'   \item **Economic size class**: \code{SIZC}.
#'   \item **Total output**: \code{SE131} (EUR, FADN Standard Results).
#'   \item **Organic farming certification**: \code{ORGANIC}, recoded as a
#'     logical: \code{TRUE} if certified organic (code \code{2}) or in
#'     conversion (code \code{4}), \code{FALSE} otherwise.
#' }
#'
#' @note
#' \itemize{
#'   \item The PDO (Protected Designation of Origin) certification variable
#'     is intentionally excluded due to poor registration quality in several
#'     national datasets (e.g., absent from the French FADN for 2016–2018).
#'   \item Country name harmonisation uses a best-match strategy: the naming
#'     convention (\code{country_eu}, \code{Country_ISO_3166_1_A3}, or
#'     \code{country_FADN}) with the highest number of matching values in the
#'     \code{COUNTRY} column is selected automatically. A warning is issued
#'     if no match is found.
#'   \item A message listing all recognised FADN variable descriptions present
#'     in the output is printed via \code{\link[base]{message}}.
#' }
#'
#' ## Step 2 — Country Name Harmonisation
#' The \code{COUNTRY} column may follow different naming conventions depending
#' on the FADN data source (national vs. EU FADN). The function identifies the
#' best-matching convention by counting overlaps with
#' \code{data_extra$country_names} and joins the full reference table to enrich
#' the output with standardised country identifiers (ISO 3166-1 A3, EU FADN
#' code, etc.).
#'
#' @param df_harmonized A \code{\link[tibble]{tibble}} or
#'   \code{\link[base]{data.frame}} containing harmonised FADN variables in
#'   wide format. Must include at minimum the columns specified in
#'   \code{id_cols} and \code{COUNTRY}.
#' @param id_cols A \code{character} vector of column names used as farm ×
#'   year identifiers (e.g., \code{c("FADN_ID", "YEAR")}).
#'
#' @return A \code{\link[tibble]{tibble}} with one row per farm × year,
#' containing:
#' \describe{
#'   \item{...}{Traceability identifier columns (\code{id_cols}).}
#'   \item{COUNTRY}{\code{character}. Country identifier as provided in the
#'     input data.}
#'   \item{NUTS, NUTS2, NUTS3}{\code{character}. NUTS region codes (where
#'     available).}
#'   \item{SYS02}{\code{numeric}. Farm representativeness weight.}
#'   \item{TF_SUBP4, TF14, TF8}{\code{integer}. Type of farming codes at
#'     different aggregation levels.}
#'   \item{SIZC}{\code{integer}. Economic size class.}
#'   \item{SE131}{\code{numeric}. Total farm output (EUR yr\eqn{^{-1}}).}
#'   \item{ORGANIC}{\code{logical}. \code{TRUE} if the farm is certified
#'     organic or in conversion to organic farming.}
#'   \item{PACAGE, SIRET, DEPCOM}{\code{character}. French administrative
#'     identifiers (where available).}
#'   \item{...}{Additional country reference columns from
#'     \code{data_extra$country_names} (e.g., \code{Country_ISO_3166_1_A3},
#'     \code{country_eu}).}
#' }
#'
#' @seealso
#' \code{\link{.parse_crop_data}}, \code{\link{.parse_herd_data}},
#' \code{\link{data_4FADN2Footprint}}, \code{\link{data_extra}}
#'
#' @importFrom dplyr select mutate left_join filter pull matches all_of
#' @importFrom tidyr any_of
#'
#' @export
#' @concept data-preparation
#'
#' @keywords internal

.parse_farm_data <- function(df_harmonized, id_cols) {
  country_ref_table <- data_extra$country_names

  # 1. Select and Clean variables --------------------------------------------------
  farm_data <- df_harmonized |>
    dplyr::select(
      dplyr::all_of(id_cols),
      # French Identifiers
      dplyr::matches("PACAGE"),
      dplyr::matches("SIRET"),
      dplyr::matches("DEPCOM"),
      # Farm localisation
      "COUNTRY",
      dplyr::matches("NUTS"),
      dplyr::any_of("ALTITUDE"),
      # Farm representativeness
      dplyr::matches("SYS02"),
      # Type of farming
      "TF_SUBP4",
      "TF14",
      "TF8",
      # Economic size class
      "SIZC",
      # SE131	Total output	in EUR	STANDARD RESULTS
      dplyr::matches("SE131"),
      # SE080	Total livestock units	in Livestock unit (conversion coefficients see RICC 1750)	STANDARD RESULTS
      dplyr::matches("SE080"),
      # SE025	Total Utilised Agricultural Area	in ha	STANDARD RESULTS
      dplyr::matches("SE025"),
      # Total area under glass
      # dplyr::matches("CTOTUG"),
      # Farm certification
      # Note: PDO variable excluded due to poor registration (e.g., missing in FR 2016-2018)
      "ORGANIC"
    ) |>
    dplyr::mutate(
      # Encode organic farming: TRUE if code is 2 (certified) or 4 (conversion)
      ORGANIC = ORGANIC %in% c(2, 4),
      # Makes sure NUTS and SIRET variables are character, if available
      dplyr::across(dplyr::matches("SIRET|NUTS"), as.character)
    )

  # 2. Harmonize Country Names --------------------------------------------------
  # We identify which naming convention is used in 'COUNTRY' by checking overlap
  # with the reference table.

  # Calculate intersection counts for each naming convention
  match_counts <- c(
    country_eu = sum(farm_data$COUNTRY %in% country_ref_table$country_eu),
    Country_ISO_3166_1_A3 = sum(
      farm_data$COUNTRY %in% country_ref_table$Country_ISO_3166_1_A3
    ),
    country_FADN = sum(farm_data$COUNTRY %in% country_ref_table$country_FADN)
  )

  # Identify the best matching column name in the reference table
  best_match_col <- names(which.max(match_counts))

  if (length(best_match_col) == 0 || max(match_counts) == 0) {
    warning(
      "No matching country naming convention found in 'country_ref_table'. Join skipped."
    )
    return(farm_data)
  }

  # Join with reference table
  farm_data <- farm_data |>
    dplyr::mutate("{best_match_col}" := COUNTRY) |>
    dplyr::left_join(
      country_ref_table,
      by = best_match_col
    )

  # message("\n", paste0(dict_FADN |> filter(var_common %in% colnames(farm_data)) |> pull(DESCRIPTION), collapse = ", "))
  message("Farm-level variables kept in object:")
  print(
    dict_FADN |>
      dplyr::filter(var_common %in% colnames(farm_data)) |>
      dplyr::select(var_common, DESCRIPTION, Comment, Group)
  )

  return(farm_data)
}


# CROP DATA ----

#' Parse and Structure Crop-Level Data from Harmonised FADN Input
#'
#' @description
#' An internal function that extracts, reshapes, and enriches crop-level
#' variables from a harmonised FADN data frame into a tidy long format with
#' one row per farm × year × crop category. The function handles:
#' \enumerate{
#'   \item Identification and extraction of crop-specific FADN variables
#'     (area, production, sales) based on recognised crop codes.
#'   \item Enrichment with crop metadata (land use type, species) from
#'     \code{\link{data_extra}}.
#'   \item Imputation of missing yields and production quantities for forage
#'     crops and grasslands using regional estimates based on Copernicus Dry
#'     Matter Production, matched by year and NUTS3 or NUTS2 region.
#' }
#'
#' @details
#' ## Step 1 — Crop Code Identification
#' Valid crop codes are extracted from \code{data_extra$crops$FADN_code_letter},
#' excluding aggregate codes ending in \code{_X}. Codes are sorted by
#' decreasing length to ensure correct regex matching when codes share a
#' common prefix (e.g., \code{WC} before \code{W}).
#'
#' ## Step 2 — Data Extraction and Reshaping
#' Columns matching recognised crop codes are selected from
#' \code{df_harmonized}, pivoted to long format, and then back to wide format
#' to obtain one row per farm × year × crop. Standard FADN variable suffixes
#' are renamed:
#' \itemize{
#'   \item \code{A or TA} → \code{area_ha}: utilised crop area (ha).
#'   \item \code{PRQ} → \code{prod_t}: production quantity (t).
#'   \item \code{SQ} → \code{sales_t}: sales quantity (t).
#' }
#' Rows with zero values are removed early to reduce memory footprint.
#'
#' ## Step 3 — Metadata and Basic Yield
#' Crop metadata (\code{land_use_type}, \code{species}) are joined from
#' \code{data_extra$crops}. A raw yield (\code{yield = prod_t / area_ha}) is
#' calculated.
#'
#' ## Step 4 — Reference Yields (Copernicus Dry Matter Production)
#' Forage reference yields are read from
#' \code{inst/ext_data/forage_yield/forage_yields_EU.xlsx}. The workbook
#' provides annual estimates in tonnes of dry matter per hectare for four
#' forage types at NUTS3 and NUTS2 levels. Matching uses the farm's NUTS3 code
#' first and falls back to its NUTS2 code when a NUTS3 estimate is unavailable.
#' FADN crop codes are mapped to green maize (\code{CFODMZ}), artificial grass
#' (\code{CLEG}, \code{CFODOTH}), temporary grass (\code{CGRSTMP}), and
#' permanent grass (\code{CGRSXRG}, \code{CRG}). The estimates cover
#' 2004--2024.
#'
#' ## Step 5 — Yield and Production Imputation
#' Missing forage yields are imputed using the Copernicus-based reference yield
#' for the crop type, region, and year. Missing production quantities are then
#' derived as \eqn{prod_t = area\_ha \times yield}.
#'
#' @note
#' \itemize{
#'   \item Input area variables must be in **hectares** and production
#'     variables in **tonnes**. A message is issued as a reminder.
#'   \item Copernicus-based reference yields are available for 2004--2024.
#'     Outside this period, or when no matching NUTS3/NUTS2 estimate exists,
#'     the parser continues to its existing FADN-average yield imputation.
#'   \item Only the listed crop codes with a corresponding workbook forage type
#'     receive Copernicus-based yields; other forage crops use the existing
#'     FADN-average fallback.
#'   \item The reference workbook is read at each call.
#' }
#'
#' @param df_harmonized A \code{\link[tibble]{tibble}} or
#'   \code{\link[base]{data.frame}} containing harmonised FADN variables in
#'   wide format, with column names following the convention
#'   \code{<FADN_code_letter>_<variable>} (e.g., \code{WW_TA},
#'   \code{WW_PRQ}).
#' @param farm_data A \code{\link[tibble]{tibble}} or
#'   \code{\link[base]{data.frame}} containing farm-level metadata, including
#'   at minimum the identifier columns (\code{id_cols}) and, for forage yield
#'   imputation, optionally \code{NUTS3} and/or \code{NUTS2} regional codes.
#' @param id_cols A \code{character} vector of column names to be used as
#'   farm × year identifiers (e.g., \code{c("FADN_ID", "YEAR")}).
#'
#' @return A \code{\link[tibble]{tibble}} in tidy format with one row per
#' farm × year × crop category, containing:
#' \describe{
#'   \item{...}{Traceability identifier columns (\code{id_cols}).}
#'   \item{FADN_code_letter}{\code{character}. FADN crop category code.}
#'   \item{area_ha}{\code{numeric}. Utilised crop area (ha).}
#'   \item{prod_t}{\code{numeric}. Crop production quantity (t yr\eqn{^{-1}}),
#'     imputed from Copernicus-based forage yields (t DM yr\eqn{^{-1}}) where
#'     available.}
#'   \item{sales_t}{\code{numeric}. Crop sales quantity (t yr\eqn{^{-1}}),
#'     where available.}
#'   \item{yield}{\code{numeric}. Crop yield (t ha\eqn{^{-1}}); forage yields
#'     imputed from Copernicus-based references are in t DM ha\eqn{^{-1}}
#'     yr\eqn{^{-1}}.}
#'   \item{land_use_type}{\code{character}. Land use type
#'     (\code{"arable"}, \code{"grassland"}, etc.) from
#'     \code{data_extra$crops}.}
#'   \item{species}{\code{character}. Crop or forage species from
#'     \code{data_extra$crops}.}
#'   \item{...}{Additional crop-specific FADN variables present in
#'     \code{df_harmonized} (e.g., subsidies, variable costs per crop).}
#' }
#'
#' @references
#' \emph{Regional forage yield estimates for Europe}. Copernicus Dry Matter
#' Production-derived dataset, included as
#' \code{inst/ext_data/forage_yield/forage_yields_EU.xlsx}; see the bundled
#' working paper for methodology.
#'
#' @seealso
#' \code{\link{.parse_farm_data}}, \code{\link{.parse_herd_data}},
#' \code{\link{data_4FADN2Footprint}}, \code{\link{data_extra}}
#'
#' @importFrom dplyr select filter mutate rename left_join summarise coalesce pick where any_of all_of matches join_by
#' @importFrom tidyr pivot_longer pivot_wider extract
#'
#' @export
#' @concept data-preparation
#'
#' @keywords internal

.parse_crop_data <- function(df_harmonized, farm_data, id_cols) {
  # 1. Identify Crop Codes --------------------------------------------------
  crop_codes <- data_extra$crops$FADN_code_letter |>
    # Filter out codes
    ## ending in _X (pre-2014 versions)
    ## beginning with CTOT (aggregates)
    (\(x) x[!grepl("_X$|^CTOT", x)])() |>
    unique() |>
    sort(decreasing = TRUE)
  # Create a regex pattern once
  crop_regex <- paste(crop_codes, collapse = "|")
  crop_pattern <- paste0("^(", crop_regex, ")_(.*)")
  crop_cols <- grep(crop_pattern, names(df_harmonized), value = TRUE)
  crop_cols <- crop_cols[!grepl("_X$", crop_cols)]

  message(
    "Make sure that your area variables are in hectare and your production variables are in tonnes.\n"
  )
  message(
    "Only variables for these crop codes are considered: ",
    paste(crop_codes, collapse = ", ")
  )

  # 2. Main Crop Data Extraction --------------------------------------------
  crop_df <- df_harmonized |>
    # Select only columns whose names can be parsed as crop variables
    dplyr::select(
      dplyr::all_of(id_cols),
      dplyr::all_of(crop_cols)
    ) |>
    tidyr::pivot_longer(
      cols = -dplyr::all_of(id_cols),
      names_to = c("FADN_code_letter", "variable"),
      names_pattern = crop_pattern,
      values_to = "value"
    ) |>
    # Pivot to wide format: One row per Farm-Year-Crop
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(c(id_cols, "FADN_code_letter")),
      names_from = variable,
      values_from = value
    ) |>
    # filter out rows with a sum of numeric variables equal to zero
    dplyr::filter(
      rowSums(dplyr::across(where(is.numeric)), na.rm = TRUE) != 0
    )

  # If both A and TA variables are present
  ## in case where TA > A, estimate the share of TA over the total area variable SE025
  if ("TA" %in% names(crop_df) & "A" %in% names(crop_df)) {
    crop_df <- crop_df |>
      # add total farm area
      dplyr::left_join(
        df_harmonized |>
          dplyr::select(dplyr::all_of(id_cols), SE025),
        by = id_cols
      ) |>
      # sum TA for each farm-year combination
      dplyr::mutate(
        TA_sum = sum(TA, na.rm = TRUE),
        .by = dplyr::all_of(id_cols)
      ) |>
      dplyr::mutate(
        area_ha = dplyr::if_else(TA > A, TA / TA_sum * SE025, A)
      )
  } else if ("A" %in% names(crop_df) & !"TA" %in% names(crop_df)) {
    crop_df <- crop_df |>
      dplyr::mutate(
        area_ha = A
      )
  } else if ("TA" %in% names(crop_df) & !"A" %in% names(crop_df)) {
    crop_df <- crop_df |>
      dplyr::mutate(
        area_ha = TA
      )
  } else if (!"A" %in% names(crop_df) & !"TA" %in% names(crop_df)) {
    crop_df <- crop_df |>
      dplyr::mutate(
        area_ha = NA_real_
      )
    cat(
      "Warning: Neither A nor TA variables are present for crops.\nConsider checking your input data.\n"
    )
  }

  if ("PRQ" %in% names(crop_df)) {
    crop_df <- crop_df |>
      dplyr::mutate(
        prod_t = as.numeric(PRQ)
      )
  } else {
    message(
      "Warning: PRQ variables are not present for crops.\nConsider checking your input data.\n"
    )
  }
  if ("SQ" %in% names(crop_df)) {
    crop_df <- crop_df |>
      dplyr::mutate(
        sales_t = as.numeric(SQ)
      )
  } else {
    message(
      "Warning: SQ variables are not present for crops.\nConsider checking your input data.\n"
    )
  }

  # 3. Enhance with Metadata & Basic Yields ---------------------------------
  crop_df1 <- crop_df |>
    dplyr::left_join(
      data_extra$crops |>
        dplyr::select(dplyr::any_of(c(
          "FADN_code_letter",
          "land_use_type",
          "species"
        ))),
      by = "FADN_code_letter"
    ) |>
    dplyr::mutate(
      # Calculate raw yield (tonnes / ha)
      yield = ifelse(area_ha > 0,
        prod_t / area_ha,
        NA_real_
      )
    ) |>
    # Clean rows: remove entries with no valid numeric data or missing area
    dplyr::filter(
      !is.na(area_ha),
      rowSums(
        dplyr::select(
          dplyr::pick(dplyr::where(is.numeric)),
          -dplyr::any_of(id_cols)
        ),
        na.rm = TRUE
      ) >
        0
    )

  # 4. Prepare External Yields (Copernicus DMP) ------------------------------
  forage_yield_file <- system.file(
    "ext_data",
    "forage_yield",
    "forage_yields_EU.xlsx",
    package = "FADN2Footprint"
  )
  if (!nzchar(forage_yield_file)) {
    stop(
      "The Copernicus-based forage yield workbook ",
      "'ext_data/forage_yield/forage_yields_EU.xlsx' was not found."
    )
  }

  forage_crop_mapping <- tibble::tribble(
    ~FADN_code_letter, ~forage_type,
    "CFODMZ", "green_maize",
    "CLEG", "artificial_grass",
    "CFODOTH", "artificial_grass",
    "CGRSTMP", "temporary_grass",
    "CGRSXRG", "permanent_grass",
    "CRG", "permanent_grass"
  )
  forage_types <- unique(forage_crop_mapping$forage_type)

  read_forage_yields <- function(sheet, region_column) {
    readxl::read_excel(forage_yield_file, sheet = sheet) |>
      dplyr::select(
        dplyr::all_of(c(region_column, "year", forage_types))
      ) |>
      tidyr::pivot_longer(
        cols = dplyr::all_of(forage_types),
        names_to = "forage_type",
        values_to = "forage_yield"
      ) |>
      dplyr::transmute(
        region = as.character(.data[[region_column]]),
        year = as.integer(year),
        forage_type,
        forage_yield
      )
  }

  ref_yields_nuts3 <- read_forage_yields("NUTS3", "nuts3")
  ref_yields_nuts2 <- read_forage_yields("NUTS2", "nuts2")

  # add fallbacks
  ref_yields_nuts3 <- ref_yields_nuts3 |>
    dplyr::mutate(
      NUTS2 = substr(region, 1, 4), # assuming NUTS2 code is the first 4 characters of NUTS3 code
      NUTS1 = substr(region, 1, 3), # assuming NUTS1 code is the first 3 characters of NUTS3 code
      NUTS0 = substr(region, 1, 2) # assuming NUTS0 code is the first 2 characters of NUTS3 code
    ) |>
    # compute NUTS upper levels means
    dplyr::mutate(
      forage_yield_nuts2 = mean(forage_yield, na.rm = TRUE),
      .by = c(NUTS2, year, forage_type)
    ) |>
    dplyr::mutate(
      forage_yield_nuts1 = mean(forage_yield, na.rm = TRUE),
      .by = c(NUTS1, year, forage_type)
    ) |>
    dplyr::mutate(
      forage_yield_nuts0 = mean(forage_yield, na.rm = TRUE),
      .by = c(NUTS0, year, forage_type)
    ) |>
    dplyr::mutate(
      forage_yield_all = mean(forage_yield, na.rm = TRUE),
      .by = c(year, forage_type)
    ) |>
    # replace NAs in forage_yiled by the lowest NUTS level with a finite value
    dplyr::mutate(
      forage_yield = dplyr::coalesce(
        forage_yield,
        forage_yield_nuts2,
        forage_yield_nuts1,
        forage_yield_nuts0,
        forage_yield_all
      )
    ) |>
    dplyr::select(-dplyr::matches("NUTS"))

  ref_yields_nuts2 <- ref_yields_nuts2 |>
    dplyr::mutate(
      NUTS1 = substr(region, 1, 3), # assuming NUTS1 code is the first 3 characters of NUTS3 code
      NUTS0 = substr(region, 1, 2) # assuming NUTS0 code is the first 2 characters of NUTS3 code
    ) |>
    # compute NUTS upper levels means
    dplyr::mutate(
      forage_yield_nuts1 = mean(forage_yield, na.rm = TRUE),
      .by = c(NUTS1, year, forage_type)
    ) |>
    dplyr::mutate(
      forage_yield_nuts0 = mean(forage_yield, na.rm = TRUE),
      .by = c(NUTS0, year, forage_type)
    ) |>
    dplyr::mutate(
      forage_yield_all = mean(forage_yield, na.rm = TRUE),
      .by = c(year, forage_type)
    ) |>
    # replace NAs in forage_yiled by the lowest NUTS level with a finite value
    dplyr::mutate(
      forage_yield = dplyr::coalesce(
        forage_yield,
        forage_yield_nuts1,
        forage_yield_nuts0,
        forage_yield_all
      )
    ) |>
    dplyr::select(-dplyr::matches("NUTS"))

  # 5. Impute Forage Yields -------------------------------------------------
  final_df0 <- crop_df1 |>
    dplyr::left_join(forage_crop_mapping, by = "FADN_code_letter") |>
    dplyr::left_join(
      farm_data |>
        dplyr::select(dplyr::all_of(id_cols), dplyr::matches("NUTS")) |>
        dplyr::mutate(dplyr::across(dplyr::matches("NUTS"), as.character)),
      by = id_cols
    ) |>
    (\(df) {
      if ("YEAR" %in% colnames(df)) {
        dplyr::mutate(df, .forage_year = as.integer(as.character(YEAR)))
      } else {
        dplyr::mutate(df, .forage_year = NA_integer_)
      }
    })() |>
    (\(df) {
      if ("NUTS3" %in% colnames(df)) {
        dplyr::left_join(
          df,
          ref_yields_nuts3,
          by = c(
            "NUTS3" = "region",
            ".forage_year" = "year",
            "forage_type"
          )
        )
      } else {
        dplyr::mutate(df, forage_yield = NA_real_)
      }
    })() |>
    dplyr::rename(forage_yield_nuts3 = forage_yield) |>
    (\(df) {
      if ("NUTS2" %in% colnames(df)) {
        dplyr::left_join(
          df,
          ref_yields_nuts2,
          by = c(
            "NUTS2" = "region",
            ".forage_year" = "year",
            "forage_type"
          )
        )
      } else {
        dplyr::mutate(df, forage_yield = NA_real_)
      }
    })() |>
    dplyr::rename(forage_yield_nuts2 = forage_yield) |>
    dplyr::mutate(
      forage_reference_yield = dplyr::coalesce(
        forage_yield_nuts3,
        forage_yield_nuts2
      ),
      # default forage yield
      default_forage_yield = ifelse(
        !is.na(forage_type) &
          !is.na(forage_reference_yield)
        #& (!is.finite(yield) | yield == 0)
        ,
        TRUE,
        FALSE
      ),
      # add threshold for aberrant yields
      yield_ratio = yield / forage_reference_yield,
      default_forage_yield = ifelse(
        !is.na(forage_type) &
          !is.na(forage_reference_yield) &
          (yield_ratio < 0.3 | yield_ratio > 3),
        TRUE,
        default_forage_yield
      ),
      yield = ifelse(
        default_forage_yield,
        forage_reference_yield,
        yield
      ),
      # default forage production
      default_forage_prod = ifelse(
        !is.na(forage_type) &
          !is.na(forage_reference_yield)
        #& (!is.finite(prod_t) | prod_t == 0)
        ,
        TRUE,
        FALSE
      ),
      prod_t = ifelse(
        default_forage_prod,
        area_ha * yield,
        prod_t
      )
    ) |>
    dplyr::select(
      -forage_type,
      -forage_yield_nuts3,
      -forage_yield_nuts2,
      -forage_reference_yield,
      -.forage_year
    )

  # 6. Replace other missing yield ---------------------------------------------

  # TODO: replace missing yields

  final_df <- final_df0 |>
    # Attach average FADN yields by crop and NUTS2
    dplyr::left_join(
      FADN_averages$crop_yields,
      by = c("FADN_code_letter", "NUTS2")
    ) |>
    dplyr::mutate(
      # Impute Yield: Keep existing yield, otherwise use average yield
      default_crop_yield = ifelse(
        (!is.finite(yield) | yield == 0),
        TRUE,
        FALSE
      ),
      yield = ifelse(default_crop_yield, avrg_FADN_yield, yield),

      # Impute Production: Keep existing prod, otherwise calc Area * Yield
      ## if sales quantity > default, we set sales quantity as production
      default_crop_prod = ifelse(
        (!is.finite(prod_t) | prod_t == 0),
        TRUE,
        FALSE
      ),
      default_sales_to_prod = dplyr::case_when(
        default_crop_prod &
          is.finite(sales_t) &
          sales_t > 0 &
          (area_ha * yield) < sales_t ~ TRUE,
        .default = FALSE
      ),
      # prod_t = dplyr::coalesce(prod_t, area_ha * yield)
      # prod_t = dplyr::case_when(
      #  (!is.finite(prod_t) | prod_t ==0) ~ area_ha * yield,
      #  .default = prod_t
      # )
      # prod_t = ifelse(default_crop_prod, area_ha * yield, prod_t)
      prod_t = dplyr::case_when(
        default_sales_to_prod ~ sales_t,
        default_crop_prod ~ (area_ha * yield),
        .default = prod_t
      )
    ) |>
    # Clean up temporary columns
    dplyr::select(-avrg_FADN_yield) |>
    # if some yields still missing, we average per crop
    dplyr::mutate(
      avrg_yield_crop = mean(yield, na.rm = TRUE),
      .by = FADN_code_letter
    ) |>
    dplyr::mutate(
      default_avrg_yield_crop = ifelse(is.na(prod_t), TRUE, FALSE),
      yield = ifelse(default_avrg_yield_crop, avrg_yield_crop, yield),
      prod_t = ifelse(default_avrg_yield_crop, (area_ha * yield), prod_t)
    ) |>
    dplyr::select(-avrg_yield_crop)

  # for crop with zero production, average of similar crops
  ## Average yield of other arable crops (code 10110 to 10690; see `data_extra$crops`)
  arable_crops <- median(
    final_df |>
      dplyr::filter(
        FADN_code_letter %in%
          data_extra$crops$FADN_code_letter[
            data_extra$crops$FADN_code_number %in%
              seq(10110, 10690, 1)
          ]
      ) |>
      dplyr::pull(yield),
    na.rm = T
  )
  ## Average yield of other permanent crops (code 40111 to 40500; see `data_extra$crops`)
  permanent_crops <- median(
    final_df |>
      dplyr::filter(
        FADN_code_letter %in%
          data_extra$crops$FADN_code_letter[
            data_extra$crops$FADN_code_number %in%
              seq(40111, 40500, 1)
          ]
      ) |>
      dplyr::pull(yield),
    na.rm = T
  )
  ## Average yield of other fiber crops (code 10609 and 10610; see `data_extra$crops`)
  fiber_crops <- median(
    final_df |>
      dplyr::filter(
        FADN_code_letter %in%
          data_extra$crops$FADN_code_letter[
            data_extra$crops$FADN_code_number %in%
              seq(10609, 10610, 1)
          ]
      ) |>
      dplyr::pull(yield),
    na.rm = T
  )

  ## Average of vegetables (code 10711 to 10790; see `data_extra$crops`)
  vegetables <- median(
    final_df |>
      dplyr::filter(
        FADN_code_letter %in%
          data_extra$crops$FADN_code_letter[
            data_extra$crops$FADN_code_number %in%
              seq(10711, 10790, 1)
          ]
      ) |>
      dplyr::pull(yield),
    na.rm = T
  )

  ## impute yields
  final_df <- final_df |>
    dplyr::mutate(
      yield = dplyr::case_when(
        FADN_code_letter == "CARAOTH" & is.na(yield) ~ arable_crops,
        FADN_code_letter == "CCRPPERMOTH" & is.na(yield) ~ permanent_crops,
        FADN_code_letter == "CPERMUG" & is.na(yield) ~ permanent_crops,
        FADN_code_letter == "CFIBOTH" & is.na(yield) ~ fiber_crops,
        FADN_code_letter == "CKGAR" & is.na(yield) ~ vegetables,
        FADN_code_letter == "CFLW" & is.na(yield) ~ 0,
        FADN_code_letter == "CFLWB" & is.na(yield) ~ 0,
        FADN_code_letter == "CFLWCUT" & is.na(yield) ~ 0,
        FADN_code_letter == "CFLWOUT" & is.na(yield) ~ 0,
        FADN_code_letter == "CFLWUG" & is.na(yield) ~ 0,
        FADN_code_letter == "CNURS" & is.na(yield) ~ 0,
        FADN_code_letter == "CARALNDSED" & is.na(yield) ~ 0,
        FADN_code_letter == "CFLNDNOSUB" & is.na(yield) ~ 0,
        FADN_code_letter == "CFLNDSUB" & is.na(yield) ~ 0,
        FADN_code_letter == "CLNDREADSOW" & is.na(yield) ~ 0,
        FADN_code_letter == "CLNDOTH" & is.na(yield) ~ 0,
        FADN_code_letter == "COTH" & is.na(yield) ~ 0,
        FADN_code_letter == "CRENTOUTLND" & is.na(yield) ~ 0,
        FADN_code_letter == "CUNUSEDLND" & is.na(yield) ~ 0,
        .default = yield
      ),
      prod_t = ifelse(
        is.na(prod_t),
        dplyr::coalesce(area_ha, 0) * yield,
        prod_t
      )
    )

  return(final_df)
}

# HERD DATA ----

#' Parse and Structure Herd-Level Data from Harmonised FADN Input
#'
#' @description
#' An internal function that extracts, reshapes, and enriches livestock herd
#' variables from a harmonised FADN data frame into a tidy format with one row
#' per farm × year × livestock category. The function handles:
#' \enumerate{
#'   \item Identification of valid FADN livestock codes from
#'     \code{data_extra$livestock}.
#'   \item Extraction and pivoting of herd variables from wide to long and
#'     back to wide format.
#'   \item Enrichment with livestock metadata (species, livestock unit
#'     coefficients).
#'   \item Calculation and imputation of average livestock units (\code{ALU})
#'     and observed animal numbers (\code{Qobs}).
#'   \item Imputation of missing sales variables using fallback business rules.
#' }
#'
#' @details
#' ## Step 1 — Livestock Code Identification
#' Valid livestock codes are extracted from \code{data_extra$livestock},
#' retaining only entries with a non-missing \code{livestock_unit_coef}.
#' Codes are sorted by decreasing length to ensure correct regex matching
#' when codes share a common prefix. Aggregate codes ending in \code{_X} are
#' excluded.
#'
#' ## Step 2 — Extraction and Reshaping
#' Columns matching recognised livestock codes are selected from
#' \code{df_harmonized}, pivoted to long format, and the raw variable name
#' is split into \code{FADN_code_letter} and \code{variable} suffix using
#' \code{\link[tidyr]{extract}}. The data are then pivoted back to wide
#' format, yielding one row per farm × year × livestock category. Standard
#' FADN variable suffixes include:
#' \itemize{
#'   \item \code{AN}: average number of animals (head).
#'   \item \code{ALU}: average livestock units.
#'   \item \code{ON}: opening number of animals (head).
#'   \item \code{CN}: closing number of animals (head).
#'   \item \code{SN}, \code{SSN}: total sales number / slaughter sales number
#'     (head).
#'   \item \code{SV}, \code{SSV}: total sales value / slaughter sales value
#'     (EUR).
#'   \item \code{SRN}, \code{SRV}: replacement sales number / value.
#' }
#'
#' ## Step 3 — Metadata Join
#' Livestock metadata (\code{livestock_unit_coef}, \code{species}) are joined
#' from \code{data_extra$livestock} by \code{FADN_code_letter}.
#'
#' ## Step 4 — ALU and Qobs Calculation
#' \itemize{
#'   \item \code{ALU} (Average Livestock Units): retained from the input if
#'     available, otherwise computed as \code{AN × livestock_unit_coef}.
#'   \item \code{Qobs} (Observed number of animals, head): taken from
#'     \code{AN} when available, otherwise calculated as
#'     \code{ALU / livestock_unit_coef}.
#' }
#' Records with \code{Qobs == 0} are removed.
#'
#' ## Step 5 — Sales Variable Imputation
#' Missing sales variables are imputed using the following fallback rules:
#' \itemize{
#'   \item \code{SSN}: imputed from \code{SN} if missing (all sales assumed
#'     to be for slaughter).
#'   \item \code{SSV}: imputed from \code{SV} if missing.
#'   \item \code{SRN}, \code{SRV}: set to \code{0} if missing (no replacement
#'     sales assumed).
#' }
#' Columns are created with \code{NA} if absent from the input to avoid
#' errors in \code{\link[dplyr]{coalesce}}.
#'
#' @note
#' Input livestock variables must be expressed in the units described in the
#' FADN data dictionary (either livestock units or number of animals). A
#' message listing all recognised livestock codes is printed at runtime.
#'
#' @param df_harmonized A \code{\link[tibble]{tibble}} or
#'   \code{\link[base]{data.frame}} containing harmonised FADN variables in
#'   wide format, with column names following the convention
#'   \code{<FADN_code_letter>_<variable>} (e.g., \code{LCOWDAIR_AN},
#'   \code{LPIGS_ALU}).
#' @param id_cols A \code{character} vector of column names used as farm ×
#'   year identifiers (e.g., \code{c("FADN_ID", "YEAR")}).
#'
#' @return A \code{\link[tibble]{tibble}} with one row per farm × year ×
#' livestock category, containing:
#' \describe{
#'   \item{...}{Traceability identifier columns (\code{id_cols}).}
#'   \item{FADN_code_letter}{\code{character}. FADN livestock category code.}
#'   \item{species}{\code{character}. Livestock species from
#'     \code{data_extra$livestock}.}
#'   \item{livestock_unit_coef}{\code{numeric}. Livestock unit conversion
#'     coefficient.}
#'   \item{AN}{\code{numeric}. Average number of animals (head).}
#'   \item{ALU}{\code{numeric}. Average livestock units (LU).}
#'   \item{Qobs}{\code{numeric}. Observed number of animals (head), taken from
#'     \code{AN} when available, otherwise derived from \code{ALU}.}
#'   \item{ON, CN}{\code{numeric}. Opening and closing number of animals
#'     (head), where available.}
#'   \item{SSN, SSV}{\code{numeric}. Slaughter sales: number (head) and value
#'     (EUR), imputed from total sales if missing.}
#'   \item{SRN, SRV}{\code{numeric}. Replacement sales: number (head) and
#'     value (EUR), defaulting to \code{0} if missing.}
#' }
#'
#' @seealso
#' \code{\link{.parse_farm_data}}, \code{\link{.parse_crop_data}},
#' \code{\link{data_4FADN2Footprint}}, \code{\link{data_extra}}
#'
#' @importFrom dplyr select filter mutate left_join coalesce pull all_of matches case_when
#' @importFrom tidyr pivot_longer pivot_wider extract
#'
#' @export
#' @concept data-preparation
#'
#' @keywords internal
#'
.parse_herd_data <- function(df_harmonized, id_cols) {
  # 1. Identify Herd Codes -------------------------------------------------------

  herd_codes <- data_extra$livestock |>
    dplyr::filter(!is.na(livestock_unit_coef)) |>
    dplyr::pull(FADN_code_letter) |>
    unique() |>
    sort(decreasing = TRUE)

  herd_regex <- paste(herd_codes, collapse = "|")
  herd_pattern <- paste0("^(", herd_regex, ")_(.*)")
  herd_cols <- grep(herd_pattern, names(df_harmonized), value = TRUE)
  herd_cols <- herd_cols[!grepl("_X$", herd_cols)]

  # User feedback
  message(
    "Make sure that your livestock variables are in the same units as those described in the dictionary (i.e., either livestock unit or number of animals).\n"
  )
  message(
    "Only variables for these livestock codes are considered: ",
    paste0(herd_codes, collapse = ", ")
  )

  # 2. Extraction & Pivoting ------------------------------------------------
  # Select valid herd columns and split code/variable names while pivoting
  long_data <- df_harmonized |>
    dplyr::select(
      dplyr::all_of(id_cols),
      dplyr::all_of(herd_cols)
    ) |>
    tidyr::pivot_longer(
      cols = -dplyr::all_of(id_cols),
      names_to = c("FADN_code_letter", "variable"),
      names_pattern = herd_pattern,
      values_to = "value"
    )

  # 3. Reshape & Metadata Join ----------------------------------------------
  wide_data <- long_data |>
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(c(id_cols, "FADN_code_letter")),
      names_from = "variable",
      values_from = "value"
    ) |>
    dplyr::left_join(
      data_extra$livestock |>
        dplyr::select(FADN_code_letter, livestock_unit_coef, species),
      by = "FADN_code_letter"
    )

  # 4. Calculations & Imputations -------------------------------------------
  processed_data <- wide_data |>
    # Ensure AN exists for ALU-only inputs.
    (\(df) {
      if (!"AN" %in% names(df)) {
        df$AN <- NA_real_
      }
      df
    })() |>
    # Ensure ALU column exists (filled with NA if absent)
    (\(df) {
      if (!"ALU" %in% names(df)) {
        df$ALU <- NA_real_
      }
      df
    })() |>
    # Calculate ALU where missing
    dplyr::mutate(
      ALU = dplyr::if_else(
        is.na(ALU) & !is.na(AN),
        AN * livestock_unit_coef,
        ALU
      )
    ) |>
    dplyr::mutate(
      temp_alu_calc = ALU / livestock_unit_coef
    ) |>
    # Ensure ON and CN columns exist (filled with AN if absent)
    (\(df) {
      if (!"ON" %in% names(df)) {
        df$ON <- df$AN
      }
      df
    })() |>
    (\(df) {
      if (!"CN" %in% names(df)) {
        df$CN <- df$AN
      }
      df
    })() |>
    # Prefer the reported average animal count and use ALU only as a fallback.
    dplyr::mutate(
      Qobs = dplyr::coalesce(AN, temp_alu_calc)
    ) |>
    dplyr::select(-temp_alu_calc) |>
    # Filter out empty records (Qobs > 0)
    dplyr::filter(Qobs > 0)

  # 5. Final Imputations (Business Logic) -----------------------------------
  ## Variables differentiating sales between slaughter and rearing are not always well registered in FADN.
  ## Hence, when not properly register, we apply a default share estimated from our test data set
  ## We use check if columns exist, if not create them with NA, then coalesce.

  # Ensure columns exist to avoid errors in coalesce
  cols_needed <- c("SSN", "SN", "SSV", "SV", "SRN", "SRV")
  for (col in cols_needed) {
    if (!col %in% names(processed_data)) processed_data[[col]] <- NA_real_
  }

  final_data <- processed_data |>
    # add NUTS2 and TF14
    dplyr::left_join(
      df_harmonized |>
        dplyr::select(dplyr::all_of(id_cols), NUTS2, TF14) |>
        dplyr::mutate(NUTS2 = as.character(NUTS2)),
      by = id_cols
    ) |>
    # add average share of SSN and SRN
    # dplyr::left_join(
    #  FADN_averages$sales_shares,
    #  by = c('FADN_code_letter', 'NUTS2', 'TF14')
    # ) |>
    # add country name
    dplyr::left_join(
      data_extra$country_names |>
        dplyr::select(Country_ISO_3166_1_A3, country_FADN),
      by = dplyr::join_by(COUNTRY == country_FADN)
    ) |>
    # add average share of SSN and SRN
    dplyr::left_join(
      EUROSTAT_slaughter |>
        dplyr::select(
          FADN_code_letter,
          Country_ISO_3166_1_A3,
          YEAR,
          share_SSN,
          share_SRN
        ) |>
        dplyr::mutate(YEAR = as.character(YEAR)),
      by = c("FADN_code_letter", "Country_ISO_3166_1_A3", "YEAR")
    ) |>
    ## fallback: average per FADN_code_letter and country
    dplyr::left_join(
      EUROSTAT_slaughter |>
        dplyr::select(
          FADN_code_letter,
          Country_ISO_3166_1_A3,
          YEAR,
          share_SSN,
          share_SRN
        ) |>
        ## fallback: average per FADN_code_letter and country
        dplyr::summarise(
          share_SSN_cat_country = mean(share_SSN, na.rm = TRUE),
          share_SRN_cat_country = mean(share_SRN, na.rm = TRUE),
          .by = c(FADN_code_letter, Country_ISO_3166_1_A3)
        ),
      by = c("FADN_code_letter", "Country_ISO_3166_1_A3")
    ) |>
    dplyr::mutate(
      share_SSN = dplyr::coalesce(share_SSN, share_SSN_cat_country),
      share_SRN = dplyr::coalesce(share_SRN, share_SRN_cat_country),
      .by = c(FADN_code_letter, Country_ISO_3166_1_A3)
    ) |>
    ## fallback: average per FADN_code_letter
    dplyr::left_join(
      EUROSTAT_slaughter |>
        dplyr::select(
          FADN_code_letter,
          Country_ISO_3166_1_A3,
          YEAR,
          share_SSN,
          share_SRN
        ) |>
        ## fallback: average per FADN_code_letter,
        dplyr::summarise(
          share_SSN_cat = mean(share_SSN, na.rm = TRUE),
          share_SRN_cat = mean(share_SRN, na.rm = TRUE),
          .by = c(FADN_code_letter)
        ),
      by = c("FADN_code_letter")
    ) |>
    dplyr::mutate(
      share_SSN = dplyr::coalesce(share_SSN, share_SSN_cat),
      share_SRN = dplyr::coalesce(share_SRN, share_SRN_cat),
      .by = c(FADN_code_letter)
    ) |>
    # version: average NUTS2
    # check if SN = SRN + SSN
    # dplyr::mutate(
    #  complete_sales = dplyr::coalesce(SN == (SRN + SSN), FALSE),
    #  SSN = ifelse(complete_sales,
    #               dplyr::coalesce(SSN, 0),
    #               SN * share_SSN),
    #  SRN = ifelse(complete_sales,
    #               dplyr::coalesce(SRN, 0),
    #               SN * share_SRN),
    #  SSV = ifelse(complete_sales,
    #               dplyr::coalesce(SSV, 0),
    #               SV * share_SSN),
    #  SRV = ifelse(complete_sales,
    #               dplyr::coalesce(SRV, 0),
    #               SV * share_SRN)
    # ) #|>
    # version: average COUNTRY x YEAR x type of farming
    # check if SN = SRN + SSN
    # dplyr::mutate(
    #  complete_sales = dplyr::coalesce(SN == (SRN + SSN), FALSE),
    #  SSN = ifelse(complete_sales,
    #               dplyr::coalesce(SSN, 0),
    #               SN * share_SSN),
    #  SRN = ifelse(complete_sales,
    #               dplyr::coalesce(SRN, 0),
    #               SN * share_SRN),
    #  SSV = ifelse(complete_sales,
    #               dplyr::coalesce(SSV, 0),
    #               SV * share_SSN),
    #  SRV = ifelse(complete_sales,
    #               dplyr::coalesce(SRV, 0),
    #               SV * share_SRN)
    # ) #|>
    dplyr::mutate(
      complete_sales = dplyr::coalesce(
        dplyr::coalesce(SN, 0) ==
          (dplyr::coalesce(SRN, 0) + dplyr::coalesce(SSN, 0)),
        FALSE
      ),
      SSN = ifelse(complete_sales, dplyr::coalesce(SSN, 0), SN * share_SSN),
      SRN = ifelse(
        complete_sales,
        dplyr::coalesce(SRN, 0),
        SN * (1 - share_SSN)
      ),
      SSV = ifelse(complete_sales, dplyr::coalesce(SSV, 0), SV * share_SSN),
      SRV = ifelse(
        complete_sales,
        dplyr::coalesce(SRV, 0),
        SV * (1 - share_SSN)
      )
    ) #|>
  # version: default SSN
  # dplyr::mutate(
  #  SSN = dplyr::coalesce(SSN, SN), # If SSN missing, take SN
  #  SSV = dplyr::coalesce(SSV, SV), # If SSV missing, take SV
  #  SRN = dplyr::coalesce(SRN, 0),  # If SRN missing, assume 0
  #  SRV = dplyr::coalesce(SRV, 0)   # If SRV missing, assume 0
  # )

  return(final_data)
}

# INPUT DATA ----

#' Parse and Structure Farm Input Data from Harmonised FADN Input
#'
#' @description
#' An internal function that extracts, cleans, and enriches farm-level input
#' variables (purchased feeds, fertilisers, pesticides, fuels, and electricity)
#' from a harmonised FADN data frame. Fuel quantities are estimated from
#' expenditure values and country- or EU-level fuel prices where direct
#' quantity records are unavailable.
#'
#' @details
#' ## Step 1 — Variable Selection and Renaming
#' Core FADN input variables are selected and renamed to human-readable names:
#' \itemize{
#'   \item **Purchased feeds** (EUR): concentrates and roughages for grazing
#'     livestock (\code{IGRFEDCNCTRPUR_V}, \code{IGRFEDCRSPUR_V}),
#'     concentrates for pigs (\code{IPIGFEDPUR_V}) and poultry
#'     (\code{IPLTRFEDPUR_V}).
#'   \item **Mineral fertiliser quantity**: nitrogen inputs
#'     (\code{INUSE_Q}, kg N).
#'   \item **Pesticides expenditure** (\code{IPROT_V}, EUR).
#'   \item **Energy expenditure**: motor fuel (\code{IFULS_V}), heating fuel
#'     (\code{IHFULS_V}), and electricity (\code{IELE_V}) in EUR.
#'   \item **Fuel quantities** (litres, optional): \code{IFULS_Q} and
#'     \code{IHFULS_Q} are included where available, otherwise set to
#'     \code{NA}.
#'   \item **Contract rearing sales** (EUR, optional): sales values of
#'     animals reared under contract (\code{PCNTRCATL_SV},
#'     \code{PCNTRSHEPGOAT_SV}, \code{PCNTRPIG_SV}, \code{PCNTRPLTR_SV}),
#'     included where available as \code{sales_contract_*} columns. They are
#'     used for contract-animal feed imputation to
#'     purchased feed supplied by the integrator.
#' }
#'
#' ## Step 2 — Zero-Row Filtering
#' Rows where all numeric non-identifier variables are zero or \code{NA} are
#' removed before the fuel price join to reduce memory usage.
#'
#' ## Step 3 — Fuel Price Preparation
#' Country- and year-specific fuel prices are sourced from \code{ref_fuel_wob}:
#' \itemize{
#'   \item \code{PFUEL_ROAD}: price of road/motor fuel (EUR L\eqn{^{-1}}).
#'   \item \code{PFUEL_HEAT}: price of heating fuel (EUR L\eqn{^{-1}}).
#' }
#' EU-27 average prices (mean across all countries by year) are computed as a
#' fallback for country × year combinations with missing price data.
#'
#' ## Step 4 — Quantity Imputation and Energy Conversion
#' \itemize{
#'   \item **Fuel prices**: country-specific price is used where available;
#'     EU-27 average price is used as fallback via
#'     \code{\link[dplyr]{coalesce}}.
#'   \item **Fuel quantities** (litres): observed \code{IFULS_Q} /
#'     \code{IHFULS_Q} are used where available; otherwise estimated as
#'     expenditure divided by the resolved fuel price
#'     (\code{diesel_v / final_price_road}).
#'   \item **Energy content conversion**: fuel quantities are converted to
#'     megajoules using a fixed factor of 37.9 MJ L\eqn{^{-1}} (appropriate
#'     for diesel and light heating fuel).
#' }
#' Intermediate price columns (\code{PFUEL_*}, \code{final_price_*}) are
#' dropped from the output.
#' Nitrogen GAM predictions are restricted to positive fertiliser expenditure
#' before 2017. By maintainer instruction (2026-11-06), TF14 46 and 47 use
#' the TF14 45 coefficients for prediction only; recorded farm classifications
#' are preserved. This grouping is an explicit assumption, not a refitted
#' model. Other unsupported factor levels raise an error.
#'
#' @param df_harmonized A \code{\link[tibble]{tibble}} or
#'   \code{\link[base]{data.frame}} containing harmonised FADN variables in
#'   wide format. Must include at minimum the columns specified in
#'   \code{id_cols}, \code{COUNTRY}, \code{YEAR}, and the core input
#'   expenditure variables listed above.
#' @param id_cols A \code{character} vector of column names used as farm ×
#'   year identifiers (e.g., \code{c("FADN_ID", "YEAR")}).
#'
#' @return A \code{\link[tibble]{tibble}} with one row per farm × year,
#' containing:
#' \describe{
#'   \item{...}{Traceability identifier columns (\code{id_cols}).}
#'   \item{feed_purch_concent_graz}{\code{numeric}. Purchased concentrate
#'     feed expenditure for grazing livestock (EUR yr\eqn{^{-1}}).}
#'   \item{feed_purch_rough_graz}{\code{numeric}. Purchased roughage
#'     expenditure for grazing livestock (EUR yr\eqn{^{-1}}).}
#'   \item{feed_purch_concent_pigs}{\code{numeric}. Purchased concentrate
#'     feed expenditure for pigs (EUR yr\eqn{^{-1}}).}
#'   \item{feed_purch_concent_poultry}{\code{numeric}. Purchased concentrate
#'     feed expenditure for poultry (EUR yr\eqn{^{-1}}).}
#'   \item{sales_contract_cattle, sales_contract_sheepgoat,
#'     sales_contract_pigs, sales_contract_poultry}{\code{numeric}, optional.
#'     Sales values of animals reared under contract (EUR yr\eqn{^{-1}}),
#'     present only when the corresponding \code{PCNTR*_SV} variables exist
#'     in the input data.}
#'   \item{N_min_ferti_Q}{\code{numeric}. Mineral nitrogen fertiliser
#'     quantity (kg N yr\eqn{^{-1}}).}
#'   \item{pesticides_v}{\code{numeric}. Pesticide expenditure
#'     (EUR yr\eqn{^{-1}}).}
#'   \item{diesel_v, heating_fuels_v, elec_V}{\code{numeric}. Energy
#'     expenditure for motor fuel, heating fuel, and electricity
#'     (EUR yr\eqn{^{-1}}).}
#'   \item{diesel_l}{\code{numeric}. Motor fuel consumption (L yr\eqn{^{-1}}),
#'     observed or imputed from expenditure and fuel price.}
#'   \item{heating_fuels_l}{\code{numeric}. Heating fuel consumption
#'     (L yr\eqn{^{-1}}), observed or imputed.}
#'   \item{diesel_MJ}{\code{numeric}. Motor fuel consumption in energy terms
#'     (MJ yr\eqn{^{-1}}), computed as \code{diesel_l × 37.9}.}
#'   \item{heating_fuels_MJ}{\code{numeric}. Heating fuel consumption in
#'     energy terms (MJ yr\eqn{^{-1}}), computed as
#'     \code{heating_fuels_l × 37.9}.}
#' }
#'
#' @references
#' World Oil & Biofuels (WOB) database. Fuel price series used for quantity
#' imputation, accessed via \code{ref_fuel_wob}.
#'
#' @seealso
#' \code{\link{.parse_farm_data}}, \code{\link{.parse_crop_data}},
#' \code{\link{.parse_herd_data}}, \code{\link{data_4FADN2Footprint}},
#' \code{\link{data_extra}}
#'
#' @importFrom dplyr select filter mutate left_join coalesce starts_with any_of all_of pick where summarise
#'
#' @export
#' @concept data-preparation
#'
#' @keywords internal
#'
.parse_input_data <- function(df_harmonized, id_cols) {
  # Load fuel data
  ref_fuel_data <- ref_fuel_wob

  # 1. Select and Rename Core Variables -------------------------------------
  # Using any_of for optional Quantity columns so the code doesn't break if they are missing
  df_base <- df_harmonized |>
    dplyr::select(
      dplyr::all_of(id_cols),
      # Core Values
      feed_purch_concent_graz = "IGRFEDCNCTRPUR_V", # Purchased concentrated feedstuffs for grazing stock (equines, ruminants) Value	in EUR
      feed_purch_rough_graz = "IGRFEDCRSPUR_V", # Purchased coarse fodder for grazing stock (equines, ruminants) Value	in EUR
      feed_purch_concent_pigs = "IPIGFEDPUR_V", # Purchased feedstuffs for pigs Value	in EUR
      feed_purch_concent_poultry = "IPLTRFEDPUR_V", # Purchased feedstuffs for poultry and other small animals Value	in EUR
      N_min_ferti_Q_raw = "INUSE_Q", # Quantity of N used in mineral fertilisers Quantity	in tonnes
      N_min_ferti_V = "SE295", # SE295	Purchased fertilisers and soil improvers (excluding those used for forests).
      pesticides_v = "IPROT_V", # Crop protection products Value	in EUR
      diesel_v = "IFULS_V", # Motor fuels and lubricants Value	in EUR
      heating_fuels_v = "IHFULS_V", # Heating fuels Value	in EUR
      elec_V = "IELE_V", # Farming overheads. Electricity. Value	in EUR
      # Optional Quantities (may or may not exist in raw data)
      dplyr::any_of(c(
        diesel_l = "IFULS_Q",
        heating_fuels_l = "IHFULS_Q"
      )),
      # Optional sales values of animals reared under contract (EUR),
      # used to impute purchased feed supplied by the integrator
      # (see f_feed_offfarm_animals_under_contract)
      dplyr::any_of(c(
        sales_contract_cattle = "PCNTRCATL_SV", # Cattle under contract Sales value	in EUR
        sales_contract_sheepgoat = "PCNTRSHEPGOAT_SV", # Sheep and/or goats under contract Sales value	in EUR
        sales_contract_pigs = "PCNTRPIG_SV", # Pigs under contract Sales value	in EUR
        sales_contract_poultry = "PCNTRPLTR_SV" # Poultry under contract Sales value	in EUR
      ))
    ) |>
    ## create variable if they do not exist
    dplyr::mutate(
      diesel_l = (if ("IFULS_Q" %in% names(df_harmonized)) {
        diesel_l
      } else {
        NA_real_
      }),
      heating_fuels_l = (if ("IHFULS_Q" %in% names(df_harmonized)) {
        heating_fuels_l
      } else {
        NA_real_
      })
    )
  # Apply EUROSTAT indexes and GAM adjustment to predict N_min_ferti_Q from N_min_ferti_V and N_min_ferti_Q_raw
  ## Load GAM model for N_min inference
  gam_reg <- N_min_inference_GAM
  ## Add controls
  df_Nmin <- df_base |>
    dplyr::select(
      dplyr::all_of(id_cols),
      N_min_ferti_Q_raw,
      N_min_ferti_V
    ) |>
    # fertilisers use quantity where not collected before 2017
    # estimate N_min_ferti_Q using N_min_ferti_V / ratio if quantity not available
    ## add EUROSTAT N fertiliser ratios for estimation of quantity when missing
    dplyr::left_join(
      EUROSTAT_ferti_use_ratio |>
        dplyr::mutate(YEAR = as.character(time_period)) |>
        dplyr::select(country_FADN, YEAR, n_ratio),
      by = c("COUNTRY" = "country_FADN", "YEAR")
    ) |>
    dplyr::mutate(
      N_min_ferti_Q_estim_EUROSTAT = N_min_ferti_V * n_ratio
    ) |>
    dplyr::left_join(
      df_harmonized |>
        dplyr::select(dplyr::all_of(id_cols), TF14, SIZC),
      by = id_cols
    )
  # Predict N_min_ferti_Q using GAM model
  eligible <- which(as.numeric(df_Nmin$YEAR) < 2017 & df_Nmin$N_min_ferti_V > 0)
  pred_N_min_ferti_Q <- list(
    fit = rep(NA_real_, nrow(df_Nmin)),
    se.fit = rep(NA_real_, nrow(df_Nmin))
  )
  if (length(eligible) > 0) {
    newdata <- df_Nmin[eligible, , drop = FALSE]
    # Maintainer-approved mock-data rule (2026-11-06): use dairy GAM
    # coefficients for TF14 46/47, without changing the recorded classification.
    newdata$TF14 <- as.character(newdata$TF14)
    grouped <- newdata$TF14 %in% c("46", "47")
    if (any(grouped)) {
      message(
        "N-fertiliser GAM: grouping TF14 46/47 with 45 for ",
        sum(grouped),
        " pre-2017 observations."
      )
      newdata$TF14[grouped] <- "45"
    }
    for (control in names(gam_reg$xlevels)) {
      unknown <- setdiff(
        unique(as.character(newdata[[control]])),
        c(gam_reg$xlevels[[control]], NA_character_)
      )
      if (length(unknown) > 0) {
        stop(
          "Unsupported N-fertiliser GAM levels for ",
          control,
          ": ",
          paste(unknown, collapse = ", "),
          "."
        )
      }
    }
    prediction <- mgcv::predict.gam(
      gam_reg,
      newdata = newdata,
      type = "link",
      se.fit = TRUE
    )
    pred_N_min_ferti_Q$fit[eligible] <- prediction$fit
    pred_N_min_ferti_Q$se.fit[eligible] <- prediction$se.fit
  }
  # Adjust EUROSTAT estimated N_min_ferti_Q using GAM model
  df_Nmin <- df_Nmin |>
    dplyr::mutate(
      N_min_ferti_Q_estim_adjusted = ifelse(
        N_min_ferti_V > 0,
        exp(pred_N_min_ferti_Q$fit),
        0
      ),
      N_min_ferti_Q_estim_adjusted_lo = ifelse(
        N_min_ferti_V > 0,
        exp(pred_N_min_ferti_Q$fit - 1.96 * pred_N_min_ferti_Q$se.fit),
        0
      ),
      N_min_ferti_Q_estim_adjusted_hi = ifelse(
        N_min_ferti_V > 0,
        exp(pred_N_min_ferti_Q$fit + 1.96 * pred_N_min_ferti_Q$se.fit),
        0
      )
    ) |>
    dplyr::mutate(
      N_min_ferti_Q = dplyr::case_when(
        as.numeric(YEAR) < 2017 ~ N_min_ferti_Q_estim_adjusted,
        .default = N_min_ferti_Q_raw
      )
    )

  # add prediction to base df
  df_base <- df_base |>
    # add N min prediction
    dplyr::left_join(
      df_Nmin |>
        dplyr::select(dplyr::all_of(id_cols), N_min_ferti_Q),
      by = id_cols
    )

  # 2. Filter Zero Rows -----------------------------------------------------
  # Remove rows where all numeric value variables are zero/NA.
  # We do this before the expensive join.
  # Note: logic excludes IDs.
  df_filtered <- df_base |>
    dplyr::filter(
      rowSums(
        dplyr::select(
          dplyr::pick(where(is.numeric)),
          -dplyr::any_of(id_cols)
        ),
        na.rm = TRUE
      ) >
        0
    )

  # 3. Fuel Price Preparation (WOB Data) ------------------------------------
  # Prepare Country-Specific prices
  prices_country <- ref_fuel_data |>
    dplyr::select(COUNTRY, YEAR, PFUEL_ROAD, PFUEL_HEAT) |>
    dplyr::mutate(YEAR = as.character(YEAR))

  # Prepare EU Fallback prices (Resolution for TODO regarding NAs)
  # We use this if specific country data is missing
  prices_eu <- ref_fuel_data |>
    dplyr::summarise(
      PFUEL_ROAD_EU = mean(PFUEL_ROAD, na.rm = T),
      PFUEL_HEAT_EU = mean(PFUEL_HEAT, na.rm = T),
      .by = YEAR
    ) |>
    dplyr::mutate(YEAR = as.character(YEAR))

  # 4. Calculation and logic application ------------------------------------
  df_final <- df_filtered |>
    # A. Join Prices
    dplyr::left_join(prices_country, by = c("COUNTRY", "YEAR")) |>
    dplyr::left_join(prices_eu, by = "YEAR") |>
    # B. Compute/Coalesce Quantities
    dplyr::mutate(
      # PRICE: Use Country price, EU‑27 fallback for missing price
      final_price_road = dplyr::coalesce(PFUEL_ROAD, PFUEL_ROAD_EU),
      final_price_heat = dplyr::coalesce(PFUEL_HEAT, PFUEL_HEAT_EU),

      # QUANTITY:
      # 1. If raw quantity (IFULS_Q) exists, use it.
      # 2. Else, calculate Value / Price.
      diesel_l = dplyr::coalesce(diesel_l, diesel_v / final_price_road),
      heating_fuels_l = dplyr::coalesce(
        heating_fuels_l,
        heating_fuels_v / final_price_heat
      ),

      # C. Energy Content Conversion
      # 1 liter diesel = 37.9 MJ
      diesel_MJ = diesel_l * 37.9,
      heating_fuels_MJ = heating_fuels_l * 37.9
    ) |>
    # D. Cleanup
    ## Remove price columns
    dplyr::select(
      -dplyr::starts_with("PFUEL"),
      -dplyr::starts_with("final_price")
    )

  return(df_final)
}

# OUTPUT DATA ----

#' Parse and Structure Farm Output Data from Harmonised FADN Input
#'
#' @description
#' An internal function that extracts, structures, and enriches farm output
#' variables across four output categories from harmonised FADN data:
#' \enumerate{
#'   \item **Crop outputs**: production quantities, sales, and yields per
#'     crop × farm × year.
#'   \item **Animal products** (milk, eggs, wool): quantities and yields
#'     linked to their producing herd categories.
#'   \item **Meat outputs**: live-weight production and sales estimates for
#'     animals sold for slaughter.
#'   \item **Living animal outputs**: rearing sales (animals sold for
#'     reproduction or further fattening).
#' }
#'
#' @details
#' ## Step 1 — Metadata Setup
#' Valid animal product output codes are extracted from
#' \code{data_extra$output}, filtering out entries with missing
#' \code{output} labels. A regex pattern is built from these codes (sorted
#' by decreasing length) for column matching.
#'
#' ## Step 2 — Crop Outputs
#' Sourced directly from the pre-parsed \code{crop_data} object. Standard
#' FADN crop variables are mapped as:
#' \itemize{
#'   \item \code{SV} → \code{sales_e}: crop sales value (EUR).
#'   \item \code{TO} → \code{output_e}: total crop output value (EUR).
#'   \item \code{prod_t}, \code{sales_t}, \code{yield}: carried over from
#'     \code{crop_data}.
#' }
#' Rows with zero production and zero sales value are excluded.
#'
#' ## Step 3 — Other Animal Products (Milk, Eggs, Wool)
#' Animal product variables are extracted from \code{df_harmonized} by
#' matching recognised output codes, pivoted to long format, split into
#' \code{FADN_code_letter} and \code{variable} suffix via
#' \code{\link[tidyr]{extract}}, and pivoted back to wide format. Standard
#' FADN suffixes are renamed:
#' \itemize{
#'   \item \code{PRQ} → \code{prod_t}: production quantity (t).
#'   \item \code{SQ}  → \code{sales_t}: sales quantity (t).
#'   \item \code{SV}  → \code{sales_e}: sales value (EUR).
#'   \item \code{TO}  → \code{output_e}: total output value (EUR).
#' }
#' Output metadata (\code{output}, \code{species}) are joined from
#' \code{data_extra$output}. Producer animals are linked via a
#' one-to-many mapping table (\code{from_livestock_category} in
#' \code{data_extra$output}, semicolon-delimited), joined against
#' \code{herd_data} to retrieve observed animal numbers (\code{Qobs}).
#' Yield is computed as \code{prod_t / Qobs}.
#'
#' ## Step 4 — Meat Outputs
#' Sourced from \code{herd_data}. Animals sold for slaughter
#' (\code{SSN}) are assigned a live-weight production quantity using
#' default live weights from \code{data_extra$livestock}:
#' \deqn{\text{prod\_t} = \text{SSN} \times \frac{\text{live\_weight\_kg}}{1000}}
#' Output values (\code{output_e}) are pro-rated from total output
#' (\code{TO}) proportionally to slaughter sales value (\code{SSV}) over
#' total sales value (\code{SV}). Meat output type is categorised by
#' species and livestock code:
#' \itemize{
#'   \item \code{LBOV1} → \code{meat_veal}
#'   \item \code{LCOWDAIR} → \code{meat_cull_cow}
#'   \item cattle → \code{meat_beef}; swine → \code{meat_pork};
#'     poultry → \code{meat_chicken}; others → \code{meat}.
#' }
#' Multiple yield metrics are computed (per animal sold, per observed
#' animal).
#'
#' ## Step 5 — Living Animal Outputs (Rearing Sales)
#' Animals sold for reproduction or further fattening (\code{SRN},
#' \code{SRV}) are extracted from \code{herd_data}. Output values are
#' pro-rated from \code{TO} proportionally to rearing sales value over
#' total sales value.
#'
#' @param df_harmonized A \code{\link[tibble]{tibble}} or
#'   \code{\link[base]{data.frame}} containing harmonised FADN variables in
#'   wide format. Must include \code{id_cols} columns and any animal product
#'   output variables matching recognised FADN output codes.
#' @param crop_data A \code{\link[tibble]{tibble}} as returned by
#'   \code{\link{.parse_crop_data}}, containing one row per farm × year ×
#'   crop with at minimum \code{FADN_code_letter}, \code{species},
#'   \code{prod_t}, \code{sales_t}, \code{yield}, \code{SV}, and \code{TO}.
#' @param herd_data A \code{\link[tibble]{tibble}} as returned by
#'   \code{\link{.parse_herd_data}}, containing one row per farm × year ×
#'   livestock category with at minimum \code{FADN_code_letter},
#'   \code{species}, \code{Qobs}, \code{SSN}, \code{SSV}, \code{SRN},
#'   \code{SRV}, \code{SV}, and \code{TO}.
#' @param id_cols A \code{character} vector of column names used as farm ×
#'   year identifiers (e.g., \code{c("FADN_ID", "YEAR")}).
#'
#' @return A named \code{list} of four \code{\link[tibble]{tibble}}s:
#' \describe{
#'   \item{\code{crop}}{One row per farm × year × crop. Columns:
#'     \code{id_cols}, \code{FADN_code_letter}, \code{output},
#'     \code{species}, \code{prod_t} (t), \code{sales_t} (t),
#'     \code{sales_e} (EUR), \code{output_e} (EUR), \code{yield}
#'     (t ha\eqn{^{-1}}).}
#'   \item{\code{other_herd_products}}{One row per farm × year × output
#'     product × producing livestock category. Columns: \code{id_cols},
#'     \code{FADN_code_letter_output}, \code{output}, \code{species},
#'     \code{prod_t} (t), \code{sales_t} (t), \code{sales_e} (EUR),
#'     \code{output_e} (EUR), \code{FADN_code_letter} (producing livestock
#'     category), \code{Qobs} (head), \code{yield} (t head\eqn{^{-1}}).}
#'   \item{\code{meat}}{One row per farm × year × livestock category.
#'     Columns: \code{id_cols}, \code{FADN_code_letter}, \code{output},
#'     \code{species}, \code{sales_nb} (head), \code{prod_t} (t),
#'     \code{sales_t} (t), \code{sales_e} (EUR), \code{output_e} (EUR),
#'     \code{yield_t_sales_nb} (t head\eqn{^{-1}}),
#'     \code{prop_sales_Qobs}, \code{yield_t_Qobs}
#'     (t head\eqn{^{-1}}), \code{yield_e_Qobs} (EUR head\eqn{^{-1}}).}
#'   \item{\code{living_animals}}{One row per farm × year × livestock
#'     category. Columns: \code{id_cols}, \code{FADN_code_letter},
#'     \code{output}, \code{species}, \code{prod_nb} (head),
#'     \code{sales_nb} (head), \code{sales_e} (EUR),
#'     \code{output_e} (EUR).}
#' }
#'
#' @seealso
#' \code{\link{.parse_crop_data}}, \code{\link{.parse_herd_data}},
#' \code{\link{.parse_farm_data}}, \code{\link{data_4FADN2Footprint}},
#' \code{\link{data_extra}}
#'
#' @importFrom dplyr select filter mutate left_join rename coalesce case_when if_else all_of matches starts_with pull
#' @importFrom tidyr pivot_longer pivot_wider extract separate_longer_delim
#'
#' @export
#' @concept data-preparation
#'
#' @keywords internal
#'
.parse_output_data <- function(df_harmonized, crop_data, herd_data, id_cols) {
  # 1. Setup Metadata -------------------------------------------------------
  # Extract valid output codes for animal products
  output_meta <- data_extra$output |>
    dplyr::filter(!is.na(output))

  output_codes <- sort(unique(output_meta$FADN_code_letter), decreasing = TRUE)
  output_regex <- paste(output_codes, collapse = "|")

  # Informative message (kept from original, but shorter)
  message(
    "Production variables must use dictionary units (EUR or tonnes).\n",
    "Animal products considered: ",
    paste(output_codes, collapse = ", "),
    "\nCrop production and slaughtered animals are included."
  )

  # 2. Crops Output ---------------------------------------------------------
  output_crops <- crop_data |>
    dplyr::mutate(
      output = "crop",
      sales_e = SV,
      output_e = TO
    ) |>
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter,
      output,
      species,
      prod_t,
      sales_t,
      sales_e,
      output_e,
      yield
    ) |>
    dplyr::filter(prod_t > 0 | sales_e > 0)

  # 3. Other Animal Products (Milk, Wool, Eggs) -----------------------------
  # Strategy: Pivot Long -> Clean Code -> Pivot Wide -> Join Meta -> Join Herd
  output_herd_products <- df_harmonized |>
    dplyr::select(
      dplyr::all_of(id_cols),
      dplyr::matches(output_regex),
      -dplyr::matches("_X$")
    ) |>
    tidyr::pivot_longer(
      cols = -dplyr::all_of(id_cols),
      names_to = "raw_var",
      values_to = "value"
    ) |>
    # Create code variables
    # Regex explanation:
    # ^(output_regex): Match the code at start (Group 1)
    # _(.*): Match underscore, then everything else is the variable (Group 2)
    tidyr::extract(
      col = raw_var,
      into = c("FADN_code_letter", "variable"),
      regex = paste0("^(", output_regex, ")_(.*)"),
      convert = FALSE
    ) |>
    # Remove entries that didn't match valid codes (NAs generated by extract)
    dplyr::filter(!is.na(FADN_code_letter) & !is.na(variable)) |>
    # Pivot back to columns
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(c(id_cols, "FADN_code_letter")),
      names_from = variable,
      values_from = value
    ) |>
    # Add metadata
    dplyr::left_join(
      output_meta |> dplyr::select(FADN_code_letter, output, species),
      by = "FADN_code_letter"
    ) |>
    # Standardize column names
    dplyr::rename(
      prod_t = PRQ,
      sales_t = SQ,
      sales_e = SV,
      output_e = TO
    ) |>
    # filter for production or sales
    dplyr::filter(prod_t > 0 | sales_e > 0) |>
    # Prepare mapping for Producer Animals (One-to-Many handling)
    # Output codes (e.g., Milk) map to Livestock codes (e.g., Dairy Cows)
    (\(x) {
      products_df <- x

      # Prepare mapping table
      map_livestock <- output_meta |>
        dplyr::select(FADN_code_letter, from_livestock_category) %>%
        dplyr::filter(!is.na(from_livestock_category)) %>%
        tidyr::separate_longer_delim(from_livestock_category, ";")

      # Prepare herd data for joining
      herd_subset <- herd_data |>
        dplyr::select(dplyr::all_of(id_cols), FADN_code_letter, Qobs) |>
        dplyr::rename(from_livestock_category = FADN_code_letter) |>
        dplyr::left_join(
          map_livestock,
          by = "from_livestock_category", # livestock code
          relationship = "many-to-many"
        )

      # Join Products -> Mapping -> Herd Size
      products_df |>
        dplyr::left_join(
          herd_subset,
          by = c(id_cols, "FADN_code_letter") # output code
        )
    })() |>
    # Calculate Yields
    dplyr::mutate(yield = prod_t / Qobs) |>
    # Clean up structure
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter_output = FADN_code_letter,
      output,
      species,
      prod_t,
      sales_t,
      sales_e,
      output_e,
      FADN_code_letter = from_livestock_category,
      Qobs,
      yield
    )

  # Convert eggs from thousands to tonne
  ## we consider that an egg weight 60g
  ## https://oeuf-info.fr/les-chiffres-cles/
  ## "Elle s’établit à 957 000 téoc (tonnes équivalent oeuf coquille), soit environ 15,9 milliards d’oeufs." ⇒ 6*10^-5 t / oeuf
  output_herd_products <- output_herd_products |>
    dplyr::mutate(
      prod_t = ifelse(output == "eggs", prod_t * 1000 * 6 * 10^-5, prod_t)
    )

  # 4. Meat Output ----------------------------------------------------------

  # Default animal live weights (kg head-1) by FADN category, country and year
  livestock_weights <- UNFCCC_data$table3As2 |>
    dplyr::filter(!is.na(FADN_code_letter)) |>
    dplyr::summarise(
      live_weight_kg = h_weighted_mean_or_na(Weight),
      .by = c(FADN_code_letter, Country_ISO_3166_1_A3, YEAR)
    )

  # Animals sold for slaughter
  output_herd_meat <- herd_data |>
    # add country iso names
    # dplyr::left_join(
    #  data_extra$country_names |>
    #    dplyr::select(COUNTRY = country_FADN,
    #                  Country_ISO_3166_1_A3),
    #  by = 'COUNTRY'
    # ) |>
    # add animal live weights (kg head-1); missing country-years fall back to
    # the country mean across years, then to the FADN category mean
    h_unfccc_fallback(
      livestock_weights,
      values = "live_weight_kg",
      category = "FADN_code_letter"
    ) |>
    # define output
    dplyr::mutate(
      # Categorize Output
      output = dplyr::case_when(
        FADN_code_letter == "LBOV1" ~ "meat_veal",
        FADN_code_letter == "LCOWDAIR" ~ "meat_cull_cow",
        species == "cattle" ~ "meat_beef",
        species == "swine" ~ "meat_pork",
        species == "poultry" ~ "meat_chicken",
        TRUE ~ "meat"
      ),
      # Meat Logic
      ## estimate number of animals sold for slaughter
      sales_nb = dplyr::coalesce(SSN, 0),
      ## estimate live weight meat quantity
      prod_t = sales_nb * (live_weight_kg / 1000), # kg to tonnes
      sales_t = prod_t,
      sales_e = dplyr::coalesce(SSV, 0),

      # Handle Division by Zero for Output Value pro-rating
      # Logic: output_e = TO * (Sales_Value_Slaughter / Total_Sales_Value)
      output_e = dplyr::if_else(
        SV > 0,
        TO * (dplyr::coalesce(SSV, 0) / SV),
        0
      ),

      # Yields
      yield_t_sales_nb = live_weight_kg / 1000,
      prop_sales_Qobs = dplyr::if_else(Qobs > 0, sales_nb / Qobs, 0),
      yield_t_Qobs = dplyr::if_else(Qobs > 0, sales_t / Qobs, 0),
      yield_e_Qobs = dplyr::if_else(Qobs > 0, sales_e / Qobs, 0)
    ) |>
    # Clean
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter,
      output,
      species,
      sales_nb,
      prod_t,
      sales_t,
      sales_e,
      output_e,
      yield_t_sales_nb,
      prop_sales_Qobs,
      yield_t_Qobs,
      yield_e_Qobs
    ) |>
    dplyr::filter(prod_t > 0 | sales_e > 0)

  # 5. Living Animals (Rearing) ---------------------------------------------
  output_herd_animals <- herd_data |>
    dplyr::mutate(
      output = "living_animals",
      prod_nb = dplyr::coalesce(SRN, 0), # Number of animals
      sales_nb = prod_nb,
      sales_e = dplyr::coalesce(SRV, 0),
      # Pro-rate Total Output based on Rearing Sales vs Total Sales
      output_e = dplyr::if_else(
        SV > 0,
        TO * (dplyr::coalesce(SRV, 0) / SV),
        0
      )
    ) |>
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter,
      output,
      species,
      prod_nb,
      sales_nb,
      sales_e,
      output_e
    ) |>
    dplyr::filter(prod_nb > 0 | sales_e > 0)

  # 6. Return List ----------------------------------------------------------
  list(
    crop = output_crops,
    living_animals = output_herd_animals,
    meat = output_herd_meat,
    other_herd_products = output_herd_products
  )
}
