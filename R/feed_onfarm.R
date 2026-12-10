#' Estimate on‑farm produced livestock feed quantities and qualities
#'
#' @description
#' f_feed_onfarm estimates the quantity and nutritional quality of feed
#' produced on each farm in a FADN2Footprint object. It combines crop
#' production/use data from the FADN object with theoretical livestock rations
#' (from f_feed_theo_ration) and external feed‑tables to (1) estimate how much
#' of on‑farm crop production is used as livestock feed, (2) allocate produced
#' feed across livestock categories, and (3) compute nutritional summaries
#' (dry matter, gross energy, crude protein, ash) for the produced feed.
#'
#' @details
#' The function implements the following main steps:
#' - validate that `object` is an S4 object of class "FADN2Footprint";
#' - use cached results from object@practices$herding$feed$feed_produced when
#'   available and `overwrite = FALSE`;
#' - compute theoretical livestock rations with f_feed_theo_ration(object);
#' - identify crops that are used as feed (using package data_extra$crops
#'   feed_type) and compute on‑farm feed quantity as production minus sales;
#' - join theoretical ration lines to FADN crop codes using a Sailley
#'   crosswalk (data_extra$Sailley_2021_feed_flows) restricted to flows marked
#'   as produced on farm, then allocate on‑farm crop feed to livestock
#'   categories in proportion to the theoretical crop demand (th_DMI_t_livcat_y);
#' - attach average feed quality values (GE, CP, Ash) from feed tables
#'   (data_extra$feed_table_all_as_fed) aggregated by Sailley feed name and
#'   compute per‑farm totals: DM_t_livcat, GE (MJ and kcal), CP_t_livcat, Ash_t_livcat;
#' - return a tibble with one (or more) rows per farm/crop/feed line containing
#'   the produced feed quantity and nutritional summaries.
#'
#' Important assumptions and notes:
#' - Crop production is treated as as-fed, except production imputed from
#'   Copernicus dry-matter forage yields. The yield is converted to dry matter
#'   using whole-crop references where available, or otherwise the existing
#'   crop-to-feed crosswalk. The latter can include processed feeds: for
#'   example, green maize is matched to grain maize and grass to dehydrated
#'   grass, so their dry matter fractions are approximations.
#' - The function assumes co‑products (e.g. oilseed meals, bran) are treated as
#'   purchased rather than produced on farm (see TODO in code). Only crops
#'   flagged as feed in data_extra$crops are considered.
#' - The theoretical ration is used only to allocate produced feed across
#'   livestock categories, not to change total on‑farm production quantities.
#' - The function depends on package data tables (data_extra$crops,
#'   data_extra$Sailley_2021_feed_flows, data_extra$feed_table_all_as_fed) and on
#'   the helper f_feed_theo_ration; these must be available in the package
#'   environment and compatible with the FADN2Footprint object structure.
#'
#' @param object An object of class \code{\link{FADN2Footprint}}.
#' @param overwrite Logical (default FALSE). If FALSE and cached results exist,
#'   the function returns
#'   the cached object and no recomputation is performed. If TRUE, existing
#'   cached GHGE results are ignored and computations are re-run.
#' @param ... Additional arguments.
#'
#' @return A tibble/data.frame with one or more rows per traceable farm and
#' feed line containing:
#' - traceability id columns (as in object@traceability$id_cols),
#' - FADN_code_letter (crop FADN code) and FADN_code_feed (mapped feed code),
#' - feed_type and Sailley_feed (feed naming used for feed tables),
#' - yield (crop yield in tonnes of dry matter per hectare, when available),
#' - DM_t_livcat: produced feed dry matter (tonnes),
#' - GE_MJ_livcat, GE_kcal_livcat: gross energy totals for the produced feed,
#' - CP_t_livcat: crude protein (tonnes) contained in the produced feed,
#' - Ash_t_livcat: ash (tonnes) contained in the produced feed.
#'
#' Rows with zero produced DM are filtered out.
#'
#' @examples
#' \dontrun{
#' # f is a prepared FADN2Footprint object
#' # Estimate on‑farm produced feed (uses cache unless overwrite = TRUE)
#' feed_prod <- f_feed_onfarm(f)
#' head(feed_prod)
#'
#' # Force recomputation
#' feed_prod2 <- f_feed_onfarm(f, overwrite = TRUE)
#' }
#'
#' @seealso f_feed_theo_ration
#'
#' @concept practice-herding
#' @export
#' @importFrom dplyr filter pull mutate select rename left_join group_by ungroup summarise across all_of coalesce
#' @importFrom tidyr separate_longer_delim


f_feed_onfarm <- function(object,
                          overwrite = FALSE,
                          ...) {
  if (!inherits(object, "FADN2Footprint")) {
    stop("Input must be a valid 'FADN2Footprint' object.")
  }
  if (!is.null(object@practices$herding$feed$feed_produced) && !overwrite) {
    message("Using cached values stored in object@practices$herding$feed$feed_produced.")
    return(object@practices$herding$feed$feed_produced) # use cached value
  }

  id_cols <- object@traceability$id_cols

  # Estimate theoretical livestock feed ration and value ---------------------------------------------------------------------------------
  th_feed <- f_feed_theo_ration(object)

  # On farm produced feed quantity ---------------------------------------------------------------------------------
  ## Steps:
  ## 1. Estimate on-farm produced feed quantity
  ### To estimate the amount of feed produced at the farm, we use the farm use value variable registered in the FADN and convert values to tonnes using EUROSTAT data
  ## 2. Add theoretical feed ration estimated through f_feed_theo_ration(object)
  ### TODO: check the following hypothesis
  ### While farmers can purchase grains, co products, and rough feed, we consider that only grains and rough feed are produced on farm, co products (such as wheat bran, soymeal,) are only purchased by farmer
  ## 3. Estimate share of produced feed quantity per livestock category

  ## 1. Estimate on-farm produced feed quantity


  # We consider only crops used to feed livestock
  crop_feed <- data_extra$crops |>
    dplyr::filter(!is.na(feed_type)) |>
    dplyr::pull(FADN_code_letter)

  crop_data <- object@crop
  for (flag in c("default_forage_yield", "default_forage_prod", "default_sales_to_prod")) {
    if (!flag %in% names(crop_data)) {
      warning("Missing crop provenance flag ", flag, "; assuming FALSE.", call. = FALSE)
      crop_data[[flag]] <- FALSE
    }
  }

  onfarm_feed_prod <- crop_data |>
    # filter crops used as feed
    dplyr::filter(FADN_code_letter %in% crop_feed) |>
    dplyr::left_join(.crop_dry_matter(), by = "FADN_code_letter") |>
    # estimate produced feed quantity
    dplyr::mutate(
      production_is_dm = default_forage_prod %in% TRUE &
        default_forage_yield %in% TRUE &
        !(default_sales_to_prod %in% TRUE),
      yield = dplyr::if_else(
        default_forage_yield %in% TRUE,
        yield,
        yield * crop_dm_fraction
      )
    )
  .warn_missing_crop_dm(onfarm_feed_prod$FADN_code_letter[
    !is.finite(onfarm_feed_prod$crop_dm_fraction) &
      !(onfarm_feed_prod$default_forage_yield %in% TRUE) &
      is.finite(onfarm_feed_prod$prod_t) & onfarm_feed_prod$prod_t > 0
  ])
  onfarm_feed_prod <- onfarm_feed_prod |>
    dplyr::filter(is.finite(prod_t), prod_t > 0) |>
    # add feed_type corresponding to the crop registered in FADN
    dplyr::left_join(
      data_extra$crops |>
        dplyr::select(FADN_code_letter, feed_type),
      by = "FADN_code_letter"
    ) |>
    # select
    dplyr::select(
      dplyr::all_of(id_cols), FADN_code_letter, prod_t, sales_t,
      production_is_dm, yield, feed_type
    ) |>
    rename(FADN_code_feed = FADN_code_letter)

  ## 2. Add theoretical feed ration estimated through f_feed_theo_ration(object) ----
  feed_produced_qty <- th_feed$th_feed_ration |>
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter, Qobs, Sailley_livestock,
      Sailley_feed, th_DMI_t_livcat_y
    ) |>
    # Add FADN-to-Sailley name match
    dplyr::left_join(
      data_extra$Sailley_2021_feed_flows |>
        dplyr::filter(feed_produced_onfarm == TRUE) |>
        dplyr::select(Sailley_feed, FADN_code_feed) |>
        tidyr::separate_longer_delim(FADN_code_feed, ";"),
      by = "Sailley_feed",
      relationship = "many-to-many"
    ) |>
    # Add on farm feed production
    dplyr::left_join(
      onfarm_feed_prod,
      by = c(id_cols, "FADN_code_feed")
    ) |>
    # 3. Estimate share of produced feed for each livestock category ----
    ## sum theoretical ration for each feed category
    dplyr::mutate(
      sum_th_DMI_t_livcat_y = sum(th_DMI_t_livcat_y, na.rm = T),
      .by = c(dplyr::all_of(id_cols), FADN_code_feed, feed_type)
    ) |>
    # Allocate produced feed to livestock categories
    dplyr::mutate(
      feed_share = th_DMI_t_livcat_y / sum_th_DMI_t_livcat_y
    )


  # Estimate Feed quality ------------------------------------------------------
  ## Feed composition is expressed per unit of as-fed feed.

  # average crop quality
  ## average GE, DM, CP and ash
  Sailley_crop_qlty <- data_extra$Sailley_2021_feed_flows |>
    dplyr::select(Sailley_feed, feed_tables, NZ_feed_DE) |>
    tidyr::separate_longer_delim(feed_tables, ";") |>
    tidyr::separate_longer_delim(NZ_feed_DE, ";") |>
    # add feed nutritional values
    dplyr::left_join(
      data_extra$feed_table_all_as_fed,
      by = c("feed_tables")
    ) |>
    # add feed digestibility
    dplyr::left_join(
      data_extra$NZ_feed_DE,
      by = dplyr::join_by(NZ_feed_DE == Feed_Description)
    ) |>
    # summarise by Sailley crop name
    dplyr::summarise(
      GE_MJ_kg = mean(`GE MJ/kg`, na.rm = T),
      GE_kcal_kg = mean(`GE kcal/kg`, na.rm = T),
      DM_pc = mean(`DM %`, na.rm = T),
      CP_pc = mean(`CP %`, na.rm = T),
      Ash_pc = mean(`Ash %`, na.rm = T),
      DE_pc = mean(Dry_Matter_Digestibility_pct, na.rm = T),
      .by = "Sailley_feed"
    ) |>
    # the grazed fresh grass is a third of the value estimated from dehydrated grass
    ## Manzocchi, E. et al. Feeding cows with hay, silage, or fresh herbage on pasture or indoors affects sensory properties and chemical composition of milk and cheese. Journal of Dairy Science 104, 5285–5302 (2021).
    dplyr::mutate(
      GE_MJ_kg = dplyr::if_else(Sailley_feed == "Herbe_paturee", GE_MJ_kg / 3, GE_MJ_kg),
      GE_kcal_kg = dplyr::if_else(Sailley_feed == "Herbe_paturee", GE_kcal_kg / 3, GE_kcal_kg),
      DM_pc = dplyr::if_else(Sailley_feed == "Herbe_paturee", DM_pc / 3, DM_pc),
      CP_pc = dplyr::if_else(Sailley_feed == "Herbe_paturee", CP_pc / 3, CP_pc),
      Ash_pc = dplyr::if_else(Sailley_feed == "Herbe_paturee", Ash_pc / 3, Ash_pc)
    )

  ## Total GE, DM, CP, and DE
  feed_produced_qlty <- feed_produced_qty |>
    dplyr::select(
      all_of(id_cols),
      FADN_code_letter, FADN_code_feed, feed_type, Sailley_feed,
      prod_t, sales_t, production_is_dm, feed_share, yield
    ) |>
    # add average feed quality
    dplyr::left_join(
      Sailley_crop_qlty,
      by = c("Sailley_feed")
    ) |>
    # convert
    dplyr::mutate(
      feed_prod_t_livcat = (
        dplyr::if_else(production_is_dm, prod_t / (DM_pc / 100), prod_t) -
          dplyr::coalesce(sales_t, 0)
      ) * feed_share,
      DM_t_livcat = feed_prod_t_livcat * (DM_pc / 100),
      GE_MJ_livcat = feed_prod_t_livcat * 10^3 * GE_MJ_kg,
      GE_kcal_livcat = feed_prod_t_livcat * 10^3 * GE_kcal_kg,
      CP_t_livcat = feed_prod_t_livcat * (CP_pc / 100),
      Ash_t_livcat = feed_prod_t_livcat * (Ash_pc / 100)
    )

  missing_feed <- unique(feed_produced_qlty$Sailley_feed[
    is.finite(feed_produced_qlty$prod_t) &
      feed_produced_qlty$prod_t > 0 &
      is.finite(feed_produced_qlty$feed_share) &
      feed_produced_qlty$feed_share > 0 &
      !is.finite(feed_produced_qlty$DM_pc)
  ])
  if (length(missing_feed) > 0) {
    warning("Missing as-fed dry matter for feed: ", paste(missing_feed, collapse = ", "), call. = FALSE)
  }

  # Output ---------------------------------------------------------------------
  feed_produced <- feed_produced_qlty |>
    dplyr::select(
      all_of(id_cols),
      FADN_code_letter,
      FADN_code_feed, feed_type, Sailley_feed,
      yield, DM_t_livcat, GE_MJ_livcat, GE_kcal_livcat, CP_t_livcat, Ash_t_livcat, DE_pc
    ) |>
    dplyr::filter(DM_t_livcat > 0)

  return(feed_produced)
}
