#' Estimate off‑farm (purchased) livestock feed quantities and qualities
#'
#' @description
#' f_feed_offfarm estimates the quantity and nutritional quality of feed
#' purchased by each farm in a FADN2Footprint object. It combines farm
#' purchase values recorded in the FADN input table with theoretical livestock
#' ration/value shares (from f_feed_theo_ration) and external feed tables to:
#' (1) allocate purchased feed value to feed types and crops, (2) convert
#' allocated value to tonnes using price/€-to-tonne conversion factors, and
#' (3) compute nutritional summaries (dry matter, gross energy, crude protein,
#' ash) for the purchased feed.
#'
#' @details
#' The function executes the following sequence:
#' - validate that `object` inherits from the S4 class "FADN2Footprint";
#' - return cached results from object@practices$herding$feed$feed_purchased if
#'   present and `overwrite = FALSE`;
#' - compute theoretical ration/value shares using f_feed_theo_ration(object);
#' - extract farm purchase variables (columns matching "feed_purch_*") from
#'   object@input and pivot to long format to obtain per‑farm feed purchase
#'   values in EUR. The function recognises concentrate vs rough feed and maps
#'   to species groups (grazing, swine, poultry) based on the purchase variable
#'   name;
#' - join theoretical per‑crop/per‑feed value shares to the purchase values and
#'   allocate purchased value among crops and livestock categories using the
#'   th_feed$th_feed_value table (th_crop_value_p100_feed_type);
#' - convert allocated values to physical tonnes using an euros_t conversion
#'   factor (expected to be supplied in th_feed tables);
#' - attach average feed quality values (GE, CP, Ash) from feed tables
#'   (data_extra$feed_table_all_as_fed aggregated by Sailley feed) and compute
#'   per‑farm totals: DM_t_crop, GE (MJ and kcal), CP_t_crop, Ash_t_crop;
#' - return a tibble with one (or more) rows per farm / feed line with produced
#'   purchased feed quantities and nutritional summaries. Rows with zero DM are
#'   filtered out.
#'
#' Important assumptions and notes:
#' - The conversion from euros to tonnes (euros_t) is provided by the theoretical
#'   ration/value outputs (th_feed) and reflects price information or default
#'   conversion data; the function does not itself estimate prices.
#' - Theoretical ration/value shares come from f_feed_theo_ration(object) and
#'   must include fields used for joining and allocation (feed_type, species,
#'   th_crop_value_p100_feed_type, euros_t, FADN_code_letter, Sailley_feed, ...).
#' - The function depends on package data tables (data_extra$Sailley_2021_feed_flows,
#'   data_extra$feed_table_all_as_fed) and on the helper f_feed_theo_ration;
#'   these must be present and consistent with the FADN2Footprint object.
#' - Purchased-feed yields use average FADN crop yields, assumed as-fed and
#'   converted using whole-crop references where available or the existing
#'   crop-to-feed crosswalk otherwise. Processed feeds in the crosswalk
#'   provide approximate, not necessarily fresh-crop, dry matter fractions.
#'   A warning identifies feed categories whose average yield excludes crops
#'   without a dry matter reference. This does not imply that feed dry matter
#'   content is missing: that is estimated separately from the as-fed table.
#'
#' @param object An S4 object of class "FADN2Footprint". The object must
#'   contain the usual slots used by the package (for example:
#'   object@input, object@traceability$id_cols) and be prepared so helper
#'   functions (f_feed_theo_ration) operate correctly.
#' @param overwrite Logical (default FALSE). If FALSE and cached results exist,
#'   the function returns
#'   the cached object and no recomputation is performed. If TRUE, existing
#'   cached GHGE results are ignored and computations are re-run.
#'
#' @return A tibble/data.frame with one or more rows per traceable farm and
#' feed line containing:
#' - traceability id columns (as in object@traceability$id_cols),
#' - FADN_code_letter (crop FADN code),
#' - feed_type and Sailley_feed (feed naming used for feed tables),
#' - yield: average crop yield in tonnes of dry matter per hectare,
#' - DM_t_crop: purchased feed dry matter (tonnes),
#' - GE_MJ_crop, GE_kcal_crop: gross energy totals for the purchased feed,
#' - CP_t_crop: crude protein (tonnes) contained in the purchased feed,
#' - Ash_t_crop: ash (tonnes) contained in the purchased feed.
#'
#' Rows with zero purchased DM are filtered out.
#'
#' @examples
#' \dontrun{
#' # f is a prepared FADN2Footprint object
#' # Estimate purchased feed (uses cache unless overwrite = TRUE)
#' feed_purch <- f_feed_offfarm(f)
#' head(feed_purch)
#'
#' # Force recomputation
#' feed_purch2 <- f_feed_offfarm(f, overwrite = TRUE)
#' }
#'
#' @seealso f_feed_theo_ration, f_feed_onfarm
#'
#' @concept practice-herding
#' @export
#' @importFrom dplyr select filter mutate left_join group_by ungroup summarise across matches
#' @importFrom tidyr pivot_longer separate_longer_delim
#' @importFrom tidyselect all_of matches
#' @importFrom rlang .data

f_feed_offfarm <- function(object, overwrite = FALSE) {
  if (!inherits(object, "FADN2Footprint")) {
    stop("Input must be a valid 'FADN2Footprint' object.")
  }
  if (!is.null(object@practices$herding$feed$feed_purchased) && !overwrite) {
    message(
      "Using cached values stored in object@practices$herding$feed$feed_purchased."
    )
    return(object@practices$herding$feed$feed_purchased) # use cached value
  }

  id_cols <- object@traceability$id_cols

  # Estimate theoretical livestock feed ration and value ---------------------------------------------------------------------------------
  th_feed <- f_feed_theo_ration(object)

  # Impute purchased feed value for animals reared under contract ------------
  ## Farms rearing animals under contract often do not record feed purchases
  ## because the feed is supplied and paid for by the integrator. We impute the
  ## corresponding purchased feed value (EUR) from the contract sales values.
  # feed_contract <- f_feed_offfarm_animals_under_contract(object)

  # Farms purchased feed quantity ---------------------------------------------------------------------------------
  ## Steps:
  ## 1. Retrieve farm purchases values for concentrate and rough feed
  ##    (incl. imputed values for animals under contract)
  ## 2. Add theoretical feed values estimated through f_feed_theo_ration(object)
  ## 3. Estimate share of purchased feed value per livestock category and per crop
  ## 4. Convert estimated feed value in ton
  feed_purchased_qty0 <- object@input |>
    # Retrieve farm purchases values for concentrate and rough feed
    dplyr::select(dplyr::all_of(id_cols), dplyr::matches("feed_purch")) |>
    ## Purchased concentrated feedstuffs for grazing stock (equines, ruminants) Value in EUR
    ## feed_purch_concent_graz = IGRFEDCNCTRPUR_V,
    ## Purchased coarse fodder for grazing stock (equines, ruminants) Value in EUR
    ## feed_purch_rough_graz = IGRFEDCRSPUR_V,
    ## Purchased feedstuffs for pigs Value in EUR
    ## feed_purch_concent_pigs = IPIGFEDPUR_V,
    ## Purchased feedstuffs for poultry and other small animals Value in EUR
    ## feed_purch_concent_poultry = IPLTRFEDPUR_V,
    tidyr::pivot_longer(
      cols = tidyselect::matches("feed_purch"),
      names_to = "feed_var",
      values_to = "feed_purch_value"
    ) |>
    # add purchased feed value imputed for animals under contract (EUR)
    # dplyr::left_join(
    #  feed_contract,
    #  by = c(id_cols, "feed_var")
    # ) |>
    # dplyr::mutate(
    #  feed_purch_value = pmax(dplyr::coalesce(feed_purch_value, 0),
    #    dplyr::coalesce(feed_purch_value_contract, 0))
    # ) |>
    # dplyr::select(-feed_purch_value_contract) |>
    dplyr::filter(feed_purch_value > 0) |>
    dplyr::mutate(
      feed_type = dplyr::case_when(
        feed_var == "feed_purch_rough_graz" ~ "feed_rough",
        .default = "feed_concent"
      ),
      species = dplyr::case_when(
        feed_var %in%
          c("feed_purch_concent_graz", "feed_purch_rough_graz") ~ "grazing",
        feed_var == "feed_purch_concent_pigs" ~ "swine",
        feed_var == "feed_purch_concent_poultry" ~ "poultry"
      )
    ) |>
    # filter(feed_purch_value >0) |> # keep null purchases for traceability
    # Add theoretical values
    dplyr::left_join(
      th_feed$th_feed_value |>
        dplyr::filter(th_crop_value_p100_feed_type > 0) |>
        dplyr::select(
          dplyr::all_of(id_cols),
          species,
          FADN_code_letter,
          feed_type,
          Sailley_feed,
          th_crop_value_p100_feed_type,
          euros_t
        ),
      by = c(id_cols, "feed_type", "species")
    ) |>
    # Estimate share of purchased feed value per livestock category and per crop
    dplyr::mutate(
      feed_purch_value_share = feed_purch_value * th_crop_value_p100_feed_type
    ) |>
    # Convert estimated value in ton
    dplyr::mutate(
      feed_purch_t_livcat = feed_purch_value_share / euros_t
    )

  ## Estimate average yields
  Sailley_feed_yield <- data_extra$Sailley_2021_feed_flows |>
    dplyr::select(Sailley_feed, FADN_code_feed) |>
    tidyr::separate_longer_delim(FADN_code_feed, ";") |>
    dplyr::filter(!is.na(FADN_code_feed)) |>
    ## add average yields
    dplyr::left_join(
      FADN_averages$crop_yields |>
        dplyr::summarise(
          avrg_FADN_yield = mean(avrg_FADN_yield, na.rm = TRUE),
          .by = FADN_code_letter
        ),
      by = dplyr::join_by(FADN_code_feed == FADN_code_letter)
    ) |>
    dplyr::left_join(
      .crop_dry_matter(),
      by = c("FADN_code_feed" = "FADN_code_letter")
    ) |>
    dplyr::mutate(
      avrg_FADN_yield = avrg_FADN_yield * crop_dm_fraction
    ) |>
    # average
    dplyr::summarise(
      yield = mean(avrg_FADN_yield, na.rm = TRUE),
      .by = c(Sailley_feed)
    )

  feed_purchased_qty <- feed_purchased_qty0 |>
    # add average yields
    dplyr::left_join(
      Sailley_feed_yield,
      by = "Sailley_feed"
    ) |>
    # NB: some farms have NAs because they had purchased feed without any livestock corresponding to the feed
    ## we filter these rows out
    dplyr::filter(!is.na(th_crop_value_p100_feed_type))

  missing_yield <- unique(feed_purchased_qty$Sailley_feed[
    is.finite(feed_purchased_qty$feed_purch_t_livcat) &
      feed_purchased_qty$feed_purch_t_livcat > 0 &
      !is.finite(feed_purchased_qty$yield)
  ])
  if (length(missing_yield) > 0) {
    warning("Missing dry-matter yield for purchased feed: ",
      paste(missing_yield, collapse = ", "),
      call. = FALSE
    )
  }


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
      by = "feed_tables"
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

  ## Total GE, DM & CP
  feed_purchased_qlty <- feed_purchased_qty |>
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter,
      feed_type,
      Sailley_feed,
      feed_purch_t_livcat,
      yield
    ) |>
    # add average feed quality
    dplyr::left_join(
      Sailley_crop_qlty,
      by = c("Sailley_feed")
    ) |>
    # convert
    dplyr::mutate(
      DM_t_livcat = feed_purch_t_livcat * (DM_pc / 100),
      GE_MJ_livcat = feed_purch_t_livcat * (GE_MJ_kg * 10^3),
      GE_kcal_livcat = feed_purch_t_livcat * (GE_kcal_kg * 10^3),
      CP_t_livcat = feed_purch_t_livcat * (CP_pc / 100),
      Ash_t_livcat = feed_purch_t_livcat * (Ash_pc / 100)
    )

  missing_feed <- unique(feed_purchased_qlty$Sailley_feed[
    is.finite(feed_purchased_qlty$feed_purch_t_livcat) &
      feed_purchased_qlty$feed_purch_t_livcat > 0 &
      !is.finite(feed_purchased_qlty$DM_pc)
  ])
  if (length(missing_feed) > 0) {
    warning("Missing as-fed dry matter for feed: ", paste(missing_feed, collapse = ", "), call. = FALSE)
  }

  # Output ---------------------------------------------------------------------
  feed_purchased <- feed_purchased_qlty |>
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter,
      feed_type,
      Sailley_feed,
      yield,
      DM_t_livcat,
      GE_MJ_livcat,
      GE_kcal_livcat,
      CP_t_livcat,
      Ash_t_livcat,
      DE_pc
    ) |>
    dplyr::filter(DM_t_livcat > 0)

  return(feed_purchased)
}
