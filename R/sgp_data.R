#' Sheep and Goat Pox Example Data
#'
#' Input tables, model expressions and data keys for the sheep and goat pox
#' (SGP) introduction-risk example, which estimates the risk of introducing
#' SGP into Spain through legal imports. The example is illustrative and does
#' not describe the current risk of SGP introduction into Spain.
#'
#' @format Files stored in `inst/extdata/sgp/`, read with
#'   `system.file("extdata", "sgp", "<file>", package = "mcmodule")`:
#' \describe{
#'   \item{`imports_by_country_commodity.csv`}{Trade imports by exporting
#'   country, species and commodity. Keys: `country_code`, `species`,
#'   `commodity`. Columns: `country_code` (ISO 3166-1 alpha-3), `taric`
#'   (commodity code), `species` (`"sheep"` or `"goat"`), `commodity`,
#'   `category`, `pathway` (`"live_animals"` or `"products"`),
#'   `comtrade_records`, `import_unit`, `import_qty_mode`, `import_qty_max`,
#'   `import_qty_min`, `camara_comercio_records`, `import_operations_mode`,
#'   `import_operations_max`, `import_operations_min`.}
#'   \item{`disease_by_country.csv`}{Disease status and outbreak history.
#'   Key: `country_code`. Columns: `present`, `new_outbreaks`,
#'   `n_years_outbreaks`, `n_years_info`, `n_border_present`,
#'   `n_border_years_outbreaks`, `n_border_years_info`, `border_present`.}
#'   \item{`census_by_country.csv`}{Small-ruminant census. Keys:
#'   `country_code`, `species`. Columns: `census_heads`, `census_holdings`,
#'   `source` (`"eurostat"` or `"fao"`).}
#'   \item{`other_param.csv`}{Single-row table of distribution parameters
#'   shared across countries, species and commodities (no keys). Columns:
#'   `time_det_min`, `time_det_mode`, `time_det_max` (days from outbreak to
#'   detection), `escape_min`, `escape_mode`, `escape_max` (transmission
#'   beyond the protection zone), `r0_min`, `r0_mode`, `r0_max` (within-herd
#'   basic reproduction number), `inf_period_min`, `inf_period_mode`,
#'   `inf_period_max` (infectious period, days), `n_herds_pos_min`,
#'   `n_herds_pos_mode`, `n_herds_pos_max` (infected herds before detection),
#'   `p_animal_survival_min`, `p_animal_survival_mode`,
#'   `p_animal_survival_max` (probability of survival of infected animals),
#'   `p_contam_product_min`, `p_contam_product_mode`, `p_contam_product_max`
#'   (probability of product contamination), `p_contag_product_min`, `p_contag_product_mode`,
#'   `p_contag_product_max` (probability of product infectiousness), `p_elimin_min`,
#'   `p_elimin_mode`, `p_elimin_max` (probability of removal by visual screening),
#'   `p_virus_survival_min`, `p_virus_survival_mode`, `p_virus_survival_max`
#'   (probability of virus survival), `qty_per_animal_mean`, `qty_per_animal_sd` (product
#'   quantity per source animal), `p_exposure_min`, `p_exposure_mode`,
#'   `p_exposure_max` (probability of exposure after entry), `p_contam_exposure_min`,
#'   `p_contam_exposure_max` (probability of contamination at exposure),
#'   `p_indir_trans_min`, `p_indir_trans_max` (probability of indirect transmission).}
#'   \item{`sgp_mctable.csv`}{`mcnode` specification table consumed by
#'   [set_mctable()]. Columns: `mcnode`, `description`, `mc_func`,
#'   `from_variable`, `transformation`, `sample_space`.}
#'   \item{`sgp_data_keys.R`}{Data keys list for [set_data_keys()]; requires
#'   the three country tables to be loaded.}
#'   \item{`sgp_expressions.R`}{Quoted model expressions: `inf_origin_exp`
#'   (recent undetected infection at origin, shared by both pathways),
#'   `animal_entry_exp` (live-animal pathway) and `products_entry_exp`
#'   (animal-products pathway).}
#'   \item{`run_sgp_example.R`}{Script that runs the complete example:
#'   loads the data, builds the baseline and two surveillance scenarios,
#'   evaluates and combines both pathways and summarises the results.}
#' }
#'
#' @details
#' Trade quantities and import operations are taken from UN Comtrade and the
#' Spanish Chamber of Commerce (2022--2025); disease status and outbreak
#' histories from WOAH WAHIS, including the status of neighbouring countries;
#' and small-ruminant census data from Eurostat, with FAO 2000 World Census
#' data (1996--2005) for countries not covered by Eurostat. Trade quantities
#' are summarised as the minimum, median (mode) and maximum over the
#' available records within each country--commodity combination, and import
#' operations likewise from the Chamber of Commerce records.
#'
#' Epidemiological parameters in `other_param.csv` are specified as PERT
#' (minimum, mode, maximum) or normal (mean, sd) distributions. They were
#' compiled from EFSA opinions on sheep and goat pox (EFSA AHAW Panel, 2014,
#' 2021), the ANSES assessment of the risk of introduction of lumpy skin
#' disease into France, used as a proxy where no sheep/goat pox assessment
#' exists (ANSES, 2017), qualitative assessments of capripoxvirus entry
#' through hides, skins and wool (Gale et al., 2016), a generic
#' livestock-disease incursion risk tool (De Vos et al., 2022) and
#' transmission parameters from the PARAMETRA database (Antonopoulos et al.,
#' 2025; records from Tadesse et al., 2024; Bhanuprakash et al., 2006).
#' These values were supplemented with outbreak data reported to WAHIS and
#' with expert opinion where published estimates were unavailable.
#'
#' The `sample_space` column of `sgp_mctable.csv` is not used by the example.
#' Its bounds are reasonable parameter ranges for exploring model behaviour and
#' stability in a sample design-based sensitivity analysis, and they may differ
#' from the data or from the distribution parameters. See the
#' [sensitivity analysis vignette](https://nataliaciria.com/mcmodule/articles/sensitivity_analysis.html)
#' for [mctable_bounds()], [mctable_sobol_matrices()] and sample-design
#' workflows.
#'
#' The three scenarios in the example are the baseline (`"0"`) and two
#' interventions that increase surveillance at destination or at origin
#' while retaining trade and census data.
#'
#' @source Derived data for the sheep and goat pox example. Raw extracts and
#'   scripts used to prepare the tables are archived in the package source
#'   repository (`data-raw/sgp/`).
#'
#' @references
#' ANSES (2017). \emph{Opinion on the risk of introduction of lumpy skin
#'   disease into France}. ANSES Opinion and Collective Expert Report,
#'   Request No. 2016-SA-0120. Maisons-Alfort, France: French Agency for Food,
#'   Environmental and Occupational Health & Safety.
#'   \doi{10.13140/RG.2.2.32701.97764}.
#'
#' Antonopoulos, A., Ciria, N., Regan, Á., Tubay, J., Ciaravino, G., Hayes,
#'   B., Lambert, S., Vergne, T., Velkers, F., Biebaut, E., Viltrop, A.,
#'   Dewulf, J., Charlier, J., Fischer, E., & Palau, A. A. (2025). PARAMETRA:
#'   A transmission modelling database for livestock diseases.
#'   \emph{Preventive Veterinary Medicine}, 245, 106668.
#'   \doi{10.1016/j.prevetmed.2025.106668}.
#'
#' Bhanuprakash, V., Indrani, B. K., Hosamani, M., & Singh, R. K. (2006).
#'   The current status of sheep pox disease. \emph{Comparative Immunology,
#'   Microbiology and Infectious Diseases}, 29(1), 27--60.
#'   \doi{10.1016/j.cimid.2005.12.001}.
#'
#' CCE (2026). \emph{Cámara de Comercio de España - Base de datos de Comercio
#'   Exterior}. \url{https://aduanas.camara.es/}.
#'
#' De Vos, C. J., Petie, R., Van Klink, E. G. M., & Swanenburg, M. (2022).
#'   Rapid risk assessment tool (RRAT) to prioritize emerging and re-emerging
#'   livestock diseases for risk management. \emph{Frontiers in Veterinary
#'   Science}, 9, 963758. \doi{10.3389/fvets.2022.963758}.
#'
#' EFSA AHAW Panel (2014). Scientific opinion on sheep and goat pox.
#'   \emph{EFSA Journal}, 12(11), 3885. \doi{10.2903/j.efsa.2014.3885}.
#'
#' EFSA AHAW Panel (2021). Assessment of the control measures of the category
#'   A diseases of Animal Health Law: sheep and goat pox. \emph{EFSA Journal},
#'   19(12), e06933. \doi{10.2903/j.efsa.2021.6933}.
#'
#' Eurostat (2026). \emph{Livestock population database}.
#'   \url{https://ec.europa.eu/eurostat/web/main/data/database?node_code=apro_mt_ls}.
#'
#' FAO (2013). \emph{2000 World Census of Agriculture: Analysis and
#'   International Comparison of the Results (1996-2005)}. FAO Statistical
#'   Development Series 13. Rome: Food and Agriculture Organization of the
#'   United Nations. ISBN 978-92-5-107026-0.
#'
#' Gale, P., Kelly, L., & Snary, E. L. (2016). Qualitative assessment of the
#'   entry of capripoxviruses into Great Britain from the European Union
#'   through importation of ruminant hides, skins and wool. \emph{Microbial
#'   Risk Analysis}, 1, 13--18. \doi{10.1016/j.mran.2015.07.001}.
#'
#' Tadesse, B., Aregahagn, S., Muluneh, B. T., & Worku, Y. (2024).
#'   Spatio-temporal distribution and transmission dynamics of sheep pox and
#'   goat pox diseases in South Wollo Zone north east Ethiopia.
#'   \emph{Heliyon}, 10(5), e27470. \doi{10.1016/j.heliyon.2024.e27470}.
#'
#' UN (2026). \emph{Comtrade - Commodity Trade Statistics Database}.
#'   \url{https://comtradeplus.un.org/}.
#'
#' WOAH (2026). \emph{WAHIS - World Animal Health Information System}.
#'   \url{https://wahis.woah.org/}.
#'
#' @seealso [set_data_keys()], [set_mctable()], [eval_module()],
#'   [trial_totals()], [mctable_bounds()], [mctable_sobol_matrices()]
#' @examples
#' list.files(system.file("extdata", "sgp", package = "mcmodule"))
#'
#' @name sgp_data
#' @docType data
#' @keywords datasets
NULL
