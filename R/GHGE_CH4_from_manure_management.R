#' Calculate CH4 Emissions from Manure Management
#'
#' @description
#' Estimates methane (CH4) emissions from manure management for all livestock
#' categories using IPCC Tier 2/3 methodology (IPCC 2006, 2019 Refinements),
#' anchored on country-specific parameters reported to the UNFCCC.
#' The function follows a five-step approach:
#' \enumerate{
#'   \item Retrieval of the observed herd structure from the \code{FADN2Footprint}
#'     object, enriched with IPCC and UNFCCC category codes and country ISO codes.
#'   \item Estimation of livestock feed intake (both on-farm produced and purchased
#'     feed), including dry matter (DM), digestibility (DE), gross energy (GE), crude protein (CP),
#'     and ash content (see \code{\link{f_herd_feed}}).
#'  \item Calculation of volatile solid (VS) excretion rates per animal per day
#'   \item Collection of country-specific maximum methane producing capacity (Bo)
#'    from UNFCCC national submissions (Table 3.B(a)s1).
#'   \item Derivation of effective methane conversion factors (MCF) weighted by
#'     animal waste management system fractions (AWMS) per country and UNFCCC
#'     livestock category (Table 3.B(a)s2).
#'   \item Calculation of CH4 emission factors (IPCC Equation 10.23) and total
#'     emissions, converted to CO2 equivalents using the GWP of CH4.
#' }
#'
#' @details
#' ## Volatile Solid Excretion (Equation 10.24)
#' Volatile solid excretion per animal per day is estimated as:
#' \deqn{VS = \left(GE \times \left(1 - \frac{DE}{100}\right) + UE_{GE}\right)
#'   \times \frac{1 - ASH}{18.45}}
#' where:
#' \itemize{
#'   \item \eqn{GE} = gross energy intake (MJ head\eqn{^{-1}} day\eqn{^{-1}})
#'          (see \code{\link{f_herd_feed}})
#'   \item \eqn{DE} = digestibility of feed (\%)  (see \code{\link{f_herd_feed}})
#'   \item \eqn{UE_{GE}} = urinary energy as a dimensionless fraction
#'     is set to 0.04 by default (IPCC 2019, Eq. 10.24).
#'     It is reduced to 0.02 for swine, or for any
#'     livestock category whose concentrate feed share (dry matter basis)
#'     is ≥ 85% of the total diet, following the IPCC guidance for
#'     grain-fed animals. The concentrate share is computed from the
#'     detail-level feed intake table (\code{feed_type == "feed_concent"}).
#'   \item \eqn{ASH} = ash content of feed as a fraction of dry matter intake,
#'     estimated from feed composition data
#'   \item 18.45 = conversion factor for dietary GE per kg of dry matter
#'     (MJ kg\eqn{^{-1}})
#' }
#'
#' ## CH4 Emission Factor from Manure Management (Equation 10.23)
#' \deqn{EF_T = VS_T \times 365 \times B_{o,T} \times 0.67
#'   \times \sum_{S,k} MCF_{S,k} \times AWMS_{T,S,k}}
#' where:
#' \itemize{
#'   \item \eqn{EF_T} = annual CH4 emission factor for livestock category \eqn{T}
#'     (kg CH4 head\eqn{^{-1}} yr\eqn{^{-1}})
#'   \item \eqn{VS_T} = daily volatile solid excretion for livestock category
#'     \eqn{T} (kg VS head\eqn{^{-1}} day\eqn{^{-1}})
#'   \item \eqn{B_{o,T}} = maximum methane producing capacity for livestock
#'     category \eqn{T} (m\eqn{^3} CH4 kg\eqn{^{-1}} VS), weighted by population
#'     size across UNFCCC animal subcategories
#'   \item 0.67 = conversion factor from m\eqn{^3} CH4 to kg CH4
#'   \item \eqn{MCF_{S,k}} = methane conversion factor for manure management
#'     system \eqn{S} in climate region \eqn{k} (\%)
#'   \item \eqn{AWMS_{T,S,k}} = fraction of livestock category \eqn{T}'s manure
#'     handled using management system \eqn{S} in climate region \eqn{k}
#'     (dimensionless)
#' }
#' The term \eqn{\sum_{S,k} MCF_{S,k} \times AWMS_{T,S,k}} is pre-computed
#' using population and climate allocations from Table 3.B(a)s1 and management
#' system shares and MCF values from Table 3.B(a)s2. The reported system shares
#' are percentages of the total animal-subcategory population, so they are
#' converted to within-region shares before weighting by regional population.
#'
#' ## Total Emissions
#' \deqn{CH4_{MM} = EF_T \times N_T}
#' where \eqn{N_T} is the observed number of animals of category \eqn{T}.
#'
#' ## CO2 Equivalents Conversion
#' All CH4 emissions are converted to CO2 equivalents using the GWP coefficient
#' stored in \code{\link{GWP}}.
#'
#' @note
#' \itemize{
#'   \item Country-specific Bo, VS, MCF, AWMS, and DE values are sourced from
#'     UNFCCC national inventory submissions compiled in
#'     \code{\link{UNFCCC_data}}.
#'   \item Climate region allocation currently follows the country-level assignment
#'     in UNFCCC national submissions. Multi-climate-region countries are handled
#'     by population-weighted averaging. Adaptation for overseas territories or
#'     sub-national climate regions is not yet implemented (TODO).
#'   \item An all-zero climate allocation is replaced by the average climate
#'     distribution of other FADN categories in the same country and year.
#'     Allocations are normalized to 100\%. Missing or inconsistent allocations
#'     for a positive management-system share, or missing population sizes, make
#'     the country-year factor unavailable. Missing MCF x AWMS factors use
#'     the preceding year's factor for the same country and FADN category,
#'     or the mean for other countries in the same year and category. A warning
#'     is issued when a factor remains unavailable.
#'   \item Digestibility (DE) values fall back to a cross-country population-weighted
#'     mean when country-specific UNFCCC submissions are unavailable for a given
#'     UNFCCC livestock category.
#'   \item Quality checks comparing estimated VS, Bo, sum_MCF_AWMS, and EF values
#'     against UNFCCC reported values are included as internal comments for
#'     validation purposes.
#' }
#' @note
#' \itemize{
#'   \item The urinary energy fraction \eqn{UE_{GE}} is currently hardcoded
#'     to 0.02 for swine and 0.04 for all other livestock categories;
#'     the IPCC-recommended adjustment to 0.02 for animals fed ≥ 85\% grain
#'     is not yet implemented.
#'   \item The ash content is derived from feed composition data via the
#'     column \code{Ash_p100} (percentage), converted to a fraction
#'     (\code{ASH = Ash_p100 / 100}).
#'   \item Gross energy is originally retrieved from the feed module as
#'     \code{GE_MJ_anim} (MJ animal\eqn{^{-1}} yr\eqn{^{-1}}) and converted to
#'     daily units by dividing by 365.
#'   \item Digestibility \code{DE_pc} is expressed as a percentage and is
#'     divided by 100 in the VS equation to match the IPCC fractional form.
#'   \item Country-specific Bo, VS, MCF, AWMS, and DE values are sourced from
#'     UNFCCC national inventory submissions compiled in
#'     \code{\link{UNFCCC_data}}.
#' }
#'
#' @param object An object of class \code{\link{FADN2Footprint}}.
#' @param overwrite Logical (default FALSE). If FALSE and cached results exist,
#'   the function returns
#'   the cached object and no recomputation is performed. If TRUE, existing
#'   cached GHGE results are ignored and computations are re-run.
#' @param ... Additional arguments.
#'
#' @return A \code{\link[tibble]{tibble}} containing one row per farm-livestock
#' category combination, with the following columns:
#' \describe{
#'   \item{...}{Traceability identifier columns as defined in
#'     \code{object@traceability$id_cols} (e.g., farm ID, year, NUTS2 region).}
#'   \item{FADN_code_letter}{\code{character}. FADN livestock category code.}
#'   \item{species}{\code{character}. Livestock species.}
#'   \item{Qobs}{\code{numeric}. Observed number of animals (heads).}
#'   \item{CH4_MM_kgCO2e_livcat}{\code{numeric}. Total CH4 emissions from manure
#'     management expressed in kg CO2 equivalents per year.}
#' }
#'
#' @references
#' IPCC (2006). \emph{2006 IPCC Guidelines for National Greenhouse Gas Inventories,
#' Volume 4: Agriculture, Forestry and Other Land Use, Chapter 10: Emissions from
#' Livestock and Manure Management}. Eggleston H.S., Buendia L., Miwa K., Ngara T.
#' and Tanabe K. (eds). IGES, Japan.
#'
#' IPCC (2019). \emph{2019 Refinement to the 2006 IPCC Guidelines for National
#' Greenhouse Gas Inventories, Volume 4: Agriculture, Forestry and Other Land Use,
#' Chapter 10: Emissions from Livestock and Manure Management}.
#' Calvo Buendia, E., Tanabe, K., Kranjc, A., Baasansuren, J., Fukuda, M.,
#' Ngarize, S., Osako, A., Pyrozhenko, Y., Shermanau, P. and Federici, S. (eds).
#' IPCC, Switzerland.
#'
#' UNFCCC National Inventory Submissions.
#' \url{https://unfccc.int/ghg-inventories-annex-i-parties/2023}
#'
#' @seealso
#' \code{\link{f_GHGE_ch4_enteric}}, \code{\link{f_feed_onfarm}},
#' \code{\link{f_feed_offfarm}}, \code{\link{GWP}},
#' \code{\link{UNFCCC_data}}, \code{\linkS4class{FADN2Footprint}}
#'
#' @importFrom dplyr left_join filter select rename inner_join mutate group_by summarise across all_of bind_rows case_when join_by distinct
#'
#' @importFrom stringr str_detect
#'
#' @concept footprint-ghge
#' @export

f_GHGE_ch4_manure <- function(object, overwrite = FALSE, ...) {
  if (!inherits(object, "FADN2Footprint")) {
    stop("Input must be a valid 'FADN2Footprint' object.")
  }

  id_cols <- object@traceability$id_cols

  ## Steps:
  ## 1. Retrieve observed herd structure
  ## 2. Estimate livestock intake of feed (both produced and purchased)
  ## 3. Calculate the total CH4 emissions from manure management in accordance with IPCC recommendations (IPCC, 2019, 2006)
  ### Conversion to CO2 equivalents: data("GWP")

  # 1. Retrieve observed herd structure ---------------------------------------------------------------------------------

  herd_data <- object@herd |>
    dplyr::select(dplyr::all_of(id_cols), FADN_code_letter, species, Qobs) |>
    # add country ISO codes
    dplyr::left_join(
      data_extra$country_names |>
        dplyr::select(country_FADN, Country_ISO_3166_1_A3) |>
        dplyr::distinct(),
      by = dplyr::join_by(COUNTRY == country_FADN)
    )

  # 2. Estimate livestock intake of feed (both produced and purchased) ---------------------------------------------------------------------------------

  # feed
  feed_intake <- f_herd_feed(object, overwrite = overwrite)

  # Extract total feed per animal category (current behavior)
  feed_intake_total <- feed_intake$feed_intake$total |>
    dplyr::select(-dplyr::matches("Qobs"))

  # Compute concentrate share from the DETAIL table (which retains feed_type)
  feed_concent_share <- feed_intake$feed_intake$detail |>
    dplyr::summarise(
      DM_t_anim_concent = sum(
        DM_t_anim[feed_type == "feed_concent"],
        na.rm = TRUE
      ),
      DM_t_anim_total = sum(DM_t_anim, na.rm = TRUE),
      .by = c(dplyr::all_of(id_cols), FADN_code_letter, species)
    ) |>
    dplyr::mutate(
      concentrate_share = DM_t_anim_concent / DM_t_anim_total
    ) |>
    dplyr::select(
      dplyr::all_of(id_cols),
      FADN_code_letter,
      species,
      concentrate_share
    )

  # Join concentrate share back to total feed intake
  feed_intake <- feed_intake_total |>
    dplyr::left_join(
      feed_concent_share,
      by = c(id_cols, "FADN_code_letter", "species")
    )

  # UNFCCC country-specific references by FADN livestock category ----
  ## Bo = maximum methane producing capacity, m3 CH4 kg-1 VS (population-weighted)
  ref_Bo <- UNFCCC_data$table3Bas1 |>
    dplyr::filter(!is.na(FADN_code_letter)) |>
    dplyr::summarise(
      Bo = h_weighted_mean_or_na(
        `CH4_producing_potential_(Bo)(2)_(average)`,
        Population__size
      ),
      .by = c(FADN_code_letter, Country_ISO_3166_1_A3, YEAR)
    )

  ## Dimensionless MCF x AWMS, weighted by population in each climate region.
  ref_MCF_AWMS <- h_unfccc_ch4_mcf_awms(
    UNFCCC_data$table3Bas1, UNFCCC_data$table3Bas2
  )

  # IPCC 2019 Ref to 2006 Guidlines vol4 p10.127 ???

  # 3. Calculate the total CH4 emissions from manure management ---------------------------------------------------------------------------------

  ## TIER 3
  ### Step 1: Collect population data based on the Livestock Population Characterization (see Section 10.2).
  ### Step 2: Identify default (Table 10A.5) [or collect country-specific [...] typical animal mass (TAM) values.
  #### Calculate volatile solid excretion according to Equation 10.22a or develop country- specific volatile solid excretion rates according to Equation 10.24.
  ### Step 3: Collect country-specific information on manure management system methods and develop country-specific manure management system fractions or use default manure storage fractions presented in Annex Tables 10A.6 to Tables 10A.9.
  ### Step 4: Identify either default emission factors Table 10.14 or build country-specific emission factors for each livestock subcategory based on climate zones and manure management system fractions. • Tier 1: Identify default values (Table 10.14) for emission factors for each livestock category in terms of grams of methane per kg VS per year for the appropriate climate zone and productivity class if using advanced Tier 1a. • Tier 2: Select local manure management specific methane conversion factors (MCF’s, Table 10.17) for different climate zones and the animal categories specific maximum methane producing capacity (B0).
  ### Step 5: Calculate methane emission for each livestock subcategory. According to Equation 10.23, for each livestock category and climate zone calculate the country-specific emission factor based on the country-specific or default quantity of volatile solids (Step 2 ), the manure management system fraction (AWMS) and the MCF and B0 factors ( Step 4); To estimate total emissions, the country specific emission factor is then multiplied by the population number (Step 1).

  # Animal waste management system (manure management systems) data have been collected for regions and countries by the FAO and average manure fractions treated by different management systems are presented in Annex 10A.2, Tables 10A.6 to 10A.9.

  tmp_CH4_MM <- herd_data |>

    # add feed intake data
    dplyr::inner_join(
      feed_intake,
      by = c(id_cols, "FADN_code_letter", 'species')
    ) |>

    # add UNFCCC country specific values for:
    ## Bo = maximum methane producing capacity for manure produced by livestock category T, m3 CH4 kg-1 of VS excreted
    ## MCF = methane conversion factors for each manure management system S by climate region k, percent
    ## AWMS = fraction of livestock category T's manure handled using animal waste management system S in climate region k, dimensionless
    ## DE: digestibility of feed expressed as a fraction of gross energy (digestible energy/gross energy*100, i.e. DE%)

    # Bo uses the usual UNFCCC fallback; MCF x AWMS uses the previous year
    # or the mean of other countries in the same year.
    h_unfccc_fallback(ref_Bo, values = "Bo", category = "FADN_code_letter") |>
    h_unfccc_ch4_mcf_fallback(ref_MCF_AWMS) |>

    # estimate
    dplyr::mutate(
      # EQUATION 10.24 VOLATILE SOLID EXCRETION RATES
      ## VS = volatile solid excretion per day on a dry-organic matter basis, kg VS day-1
      ## GE = gross energy intake, MJ day-1
      GE = GE_MJ_anim / 365,
      ## DE% = digestibility of the feed in percent (e.g. 60%)
      ## (UE •GE) = urinary energy expressed as fraction of GE. Typically 0.04GE can be considered urinary energy excretion by most ruminants (reduce to 0.02 for ruminants fed with 85 percent or more grain in the diet or for swine). Use country-specific values where available.
      UE_GE = dplyr::case_when(
        species == "swine" ~ 0.02 * GE,
        concentrate_share >= 0.85 ~ 0.02 * GE,
        TRUE ~ 0.04 * GE
      ),
      ## ASH = the ash content of feed calculated as a fraction of the dry matter feed intake (e.g., 0.06 for sows: Dämmgen et al. 2011). Use country-specific values where available.
      ASH = Ash_p100 / 100,
      ## 18.45 = conversion factor for dietary GE per kg of dry matter (MJ kg-1). This value is relatively constant across a wide range of forage and grain-based feeds commonly consumed by livestock.
      VS = (GE * (1 - (DE_pc / 100)) + (UE_GE)) * ((1 - ASH) / 18.45),

      # EQUATION 10.23 CH4 EMISSION FACTOR FROM MANURE MANAGEMENT
      ## EF = annual CH4 emission factor for livestock category T, kg CH4 animal-1 yr-1
      ## VS = daily volatile solid excreted for livestock category T, kg dry matter animal-1 day-1
      ## 365 = basis for calculating annual VS production, days yr-1
      ## Bo = maximum methane producing capacity for manure produced by livestock category T, m3 CH4 kg-1 of VS excreted
      ## 0.67 = conversion factor of m3 CH4 to kilograms CH4
      ## MCF = methane conversion factors for each manure management system S by climate region k, percent
      ## AWMS = fraction of livestock category T's manure handled using animal waste management system S in climate region k, dimensionless

      EF = (VS * 365) * (Bo * 0.67 * sum_MCF_AWMS),

      # Total CH4 emission from manure management
      ## To estimate total emissions, the country specific emission factor is then multiplied by the population number (Step 1).
      ## CH4 = CH4 emissions from Manure Management in the country, kg CH4 yr-1
      # N = number of head of livestock species/category T in the country, for productivity system P, when applicable
      CH4_MM = EF * Qobs,

      ### Conversion of CH4 to CO2 equivalents
      CH4_MM_kgCO2e_livcat = CH4_MM * GWP[["CH4"]]
    )

  # quality check => WIP pb avec sum_MCF_AWMS
  ## VS
  ## TABLE 10.13A (NEW) DEFAULT VALUES FOR VOLATILE SOLID EXCRETION RATE (KG VS (1000 KG ANIMAL MASS)-1 DAY-1)
  ### Dairy cattle in Western EU = 8.4 / Eastern EU = 6.7
  # quantile(tmp_cattle_CH4_MM$VS[tmp_cattle_CH4_MM$country_UNFCCC == 'FRA' & tmp_cattle_CH4_MM$FADN_code_letter == 'LCOWDAIR'])
  ## Bo
  ## TABLE 10.16A (UPDATED) DEFAULT VALUES FOR MAXIMUM METHANE PRODUCING CAPACITY (B0) (M3 CH4 KG-1 VS)
  ### Dairy cattle 0.24
  # quantile(tmp_cattle_CH4_MM$Bo[tmp_cattle_CH4_MM$COUNTRY == 'DAN' & tmp_cattle_CH4_MM$IPCC_mix_cat == 'cows_milk_prod'])

  ## UNFCCC sum_MCF_AWMS
  ## DNM_2023_2018_14042023_135925 <- read_excel("data_raw/DNM_2023_2018_14042023_135925.xlsx", sheet = "Table3.B(a)s1")
  ## weigthed sum 0.1299
  # unique(tmp_cattle_CH4_MM$sum_MCF_AWMS[tmp_cattle_CH4_MM$COUNTRY == 'DAN' & tmp_cattle_CH4_MM$IPCC_mix_cat == 'cows_milk_prod'])
  ## UNFCCC EF
  ## DNM_2023_2018_14042023_135925 <- read_excel("data_raw/DNM_2023_2018_14042023_135925.xlsx", sheet = "Table3.B(a)s1")
  ### EF Dairy cattle = 56.66 (kg CH4/head/yr)
  # quantile(tmp_cattle_CH4_MM$EF[tmp_cattle_CH4_MM$COUNTRY == 'DAN' & tmp_cattle_CH4_MM$IPCC_mix_cat == 'cows_milk_prod'])

  # Output ----

  CH4_MM <- tmp_CH4_MM |>
    dplyr::select(
      dplyr::all_of(object@traceability$id_cols),
      FADN_code_letter,
      species,
      Qobs,
      CH4_MM_kgCO2e_livcat
    )

  return(CH4_MM)
}

#' Calculate population-weighted UNFCCC manure methane factors
#'
#' @param activity Table 3.B(a)s1, with population size and climate allocations
#'   in percent for each animal category.
#' @param systems Table 3.B(a)s2, with MCF and AWMS in percent; AWMS is a
#'   percentage of the total population of the animal category.
#' @return A data frame with one dimensionless `sum_MCF_AWMS` per FADN category,
#'   country, and year. Inconsistent or missing population and climate allocations
#'   yield `NA`, allowing the manure CH4 factor fallback to be used.
#' @noRd
h_unfccc_ch4_mcf_awms <- function(activity, systems) {
  animal_keys <- c(
    "Animal_cat", "FADN_code_letter", "Country_ISO_3166_1_A3", "YEAR"
  )
  reference_keys <- c("FADN_code_letter", "Country_ISO_3166_1_A3", "YEAR")

  climate_population <- h_unfccc_climate_population(activity)

  regional_factors <- systems |>
    dplyr::filter(
      !is.na(FADN_code_letter), !is.na(MCF), !is.na(AWMS), AWMS > 0
    ) |>
    dplyr::select(
      dplyr::all_of(animal_keys), climate_region, MCF, AWMS
    ) |>
    dplyr::left_join(
      climate_population,
      by = c(animal_keys, "climate_region"),
      relationship = "many-to-one"
    ) |>
    dplyr::filter(is.na(Population__size) | Population__size != 0) |>
    dplyr::mutate(
      valid_allocation = is.finite(Population__size) & Population__size > 0 &
        is.finite(climate_allocation) & climate_allocation > 0 &
        climate_allocation <= 100,
      regional_population = Population__size * climate_allocation / 100,
      regional_contribution = dplyr::if_else(
        valid_allocation,
        regional_population * (MCF / 100) * (AWMS / climate_allocation),
        NA_real_
      )
    ) |>
    dplyr::summarise(
      Population__size = dplyr::first(Population__size),
      regional_contribution = sum(regional_contribution),
      .by = dplyr::all_of(animal_keys)
    )

  invalid <- sum(is.na(regional_factors$regional_contribution))
  if (invalid > 0) {
    warning(
      invalid, " UNFCCC animal-category records have missing or invalid ",
      "climate allocation or population; their country-year factors will ",
      "use the manure CH4 factor fallback.",
      call. = FALSE
    )
  }

  regional_factors |>
    dplyr::summarise(
      sum_MCF_AWMS = if (any(is.na(regional_contribution))) {
        NA_real_
      } else {
        sum(regional_contribution) / sum(Population__size)
      },
      .by = dplyr::all_of(reference_keys)
    )
}

#' Join manure methane factors with previous-year and peer-country fallbacks
#'
#' @param data Data frame with FADN category, country and year.
#' @param reference Data frame with at most one dimensionless `sum_MCF_AWMS`
#'   per FADN category, country and year.
#' @return `data` with the dimensionless `sum_MCF_AWMS` column added. Factors
#'   remain `NA` if neither the preceding year nor same-year peer countries
#'   have an observed factor.
#' @noRd
h_unfccc_ch4_mcf_fallback <- function(data, reference) {
  country_keys <- c("FADN_code_letter", "Country_ISO_3166_1_A3", ".mcf_year")
  peer_keys <- c("FADN_code_letter", ".mcf_year")
  ref <- reference |>
    dplyr::mutate(.mcf_year = as.numeric(as.character(YEAR))) |>
    dplyr::select(dplyr::all_of(country_keys), sum_MCF_AWMS) |>
    dplyr::filter(
      dplyr::if_all(dplyr::all_of(country_keys), ~ !is.na(.x)),
      !is.na(sum_MCF_AWMS)
    )
  if (anyDuplicated(ref[country_keys]) > 0) {
    stop("Manure CH4 reference must have one factor per category, country and year.")
  }

  previous <- ref |>
    dplyr::mutate(.mcf_year = .data$.mcf_year + 1) |>
    dplyr::rename(.mcf_previous = sum_MCF_AWMS)
  peers <- ref |>
    dplyr::summarise(.mcf_peers = mean(sum_MCF_AWMS), .by = dplyr::all_of(peer_keys))

  out <- data |>
    dplyr::mutate(.mcf_year = as.numeric(as.character(YEAR))) |>
    dplyr::left_join(ref, by = country_keys, na_matches = "never") |>
    dplyr::left_join(previous, by = country_keys, na_matches = "never") |>
    dplyr::left_join(peers, by = peer_keys, na_matches = "never") |>
    dplyr::mutate(
      sum_MCF_AWMS = dplyr::coalesce(
        sum_MCF_AWMS, .data$.mcf_previous, .data$.mcf_peers
      )
    ) |>
    dplyr::select(-dplyr::all_of(c(".mcf_year", ".mcf_previous", ".mcf_peers")))

  missing <- sum(is.na(out$sum_MCF_AWMS))
  if (missing > 0) {
    warning(missing, " manure CH4 factor(s) remain unavailable after fallback.",
            call. = FALSE)
  }
  out
}

#' Normalize UNFCCC climate allocations and fill all-zero distributions
#'
#' @param activity Table 3.B(a)s1, with population size and climate allocations
#'   in percent for each animal category.
#' @return A data frame with population and climate allocation (percent) by
#'   animal category, FADN category, country, year, and climate region.
#'   All-zero distributions without other usable FADN categories remain zero.
#' @noRd
h_unfccc_climate_population <- function(activity) {
  animal_keys <- c(
    "Animal_cat", "FADN_code_letter", "Country_ISO_3166_1_A3", "YEAR"
  )
  reference_keys <- c("FADN_code_letter", "Country_ISO_3166_1_A3", "YEAR")
  country_year <- c("Country_ISO_3166_1_A3", "YEAR")

  climate_population <- activity |>
    dplyr::select(
      dplyr::all_of(animal_keys), Population__size,
      alloc_clim_reg_Cool, alloc_clim_reg_Temperate, alloc_clim_reg_Warm
    ) |>
    tidyr::pivot_longer(
      dplyr::starts_with("alloc_clim_reg_"),
      names_to = "climate_region",
      names_prefix = "alloc_clim_reg_",
      values_to = "climate_allocation"
    ) |>
    dplyr::mutate(
      allocation_total = sum(climate_allocation, na.rm = TRUE),
      allocation_valid = any(!is.na(climate_allocation)) &&
        all(
          is.na(climate_allocation) |
            (is.finite(climate_allocation) & climate_allocation >= 0 &
               climate_allocation <= 100)
        ),
      climate_allocation = dplyr::case_when(
        !allocation_valid ~ NA_real_,
        allocation_total > 0 ~ dplyr::coalesce(climate_allocation, 0) *
          100 / allocation_total,
        TRUE ~ 0
      ),
      .by = dplyr::all_of(animal_keys)
    )

  # Average subcategories within each FADN code before averaging peer codes.
  peer_distributions <- climate_population |>
    dplyr::filter(
      !is.na(FADN_code_letter), allocation_valid, allocation_total > 0
    ) |>
    dplyr::summarise(
      peer_allocation = mean(climate_allocation),
      .by = c(dplyr::all_of(reference_keys), climate_region)
    ) |>
    dplyr::rename(peer_fadn_code = FADN_code_letter)

  peer_average <- climate_population |>
    dplyr::filter(
      !is.na(FADN_code_letter), allocation_valid, allocation_total == 0
    ) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(reference_keys))) |>
    dplyr::inner_join(
      peer_distributions, by = country_year,
      relationship = "many-to-many", na_matches = "never"
    ) |>
    dplyr::filter(FADN_code_letter != peer_fadn_code) |>
    dplyr::summarise(
      peer_allocation = mean(peer_allocation),
      .by = c(dplyr::all_of(reference_keys), climate_region)
    )

  climate_population |>
    dplyr::left_join(
      peer_average, by = c(reference_keys, "climate_region"),
      relationship = "many-to-one", na_matches = "never"
    ) |>
    dplyr::mutate(
      climate_allocation = dplyr::if_else(
        allocation_valid & allocation_total == 0 & !is.na(peer_allocation),
        peer_allocation, climate_allocation
      )
    ) |>
    dplyr::select(
      dplyr::all_of(animal_keys), Population__size,
      climate_region, climate_allocation
    )
}
