# Model expressions for the sheep and goat pox example.
#
# Quoted R code evaluated by eval_module(). Each block builds on the
# mcnode inputs created from the CSV tables and the sgp_mctable.csv
# specification.
#
# Within-herd prevalence (w_prev) is not an input: it is derived here from
# the within-herd basic reproduction number (r0), the infectious period
# (inf_period) and the detection delay (time_det), so that the epidemic
# curve is consistent with the herd size of each country
# (census_heads / census_holdings). Sources: r0 from Tadesse et al. (2024)
# and EFSA (2021); inf_period from Bhanuprakash et al. (2006).

# Probability of recent undetected infection in the origin country
inf_origin_exp <- quote({
  # Proportion of years with recorded outbreaks
  p_years_outbreaks <- n_years_outbreaks / n_years_info

  # Numbers of holdings and animals included in surveillance
  n_herd_surveillance <- p_herds_surveillance * census_holdings
  herd_size <- census_heads / census_holdings
  n_animals_inspected <- p_animals_inspected * herd_size

  # Surveillance programme design prevalences
  herd_design_prev <- 0.1
  system_design_prev <- 0.001

  # Herd- and system-level surveillance sensitivity
  herd_se <- 1 -
    (1 - n_animals_inspected * clinical_se_origin / herd_size)^(
      herd_design_prev * herd_size
    )

  system_se <- 1 -
    (1 - system_design_prev * herd_se)^n_herd_surveillance

  # WITHIN-HERD EPIDEMIC AT DETECTION
  # Early exponential growth rate of the within-herd epidemic (per day)
  growth_rate <- (r0 - 1) / inf_period

  # Final size of a within-herd SIR epidemic (fraction of the herd), from
  # fixed-point iteration of the final-size equation
  i <- 0
  z <- 0.5
  final_size <- {
    for (i in 1:30) {
      z <- 1 - exp(-r0 * z)
    }
    z
  }

  # Logistic epidemic curve starting from one index animal per infected herd
  # and asymptoting at final_size:
  #   N(t) = K / (1 + (K / N0 - 1) * exp(-r * t)),  N0 = 1, K = z * herd_size
  w_prev <- final_size /
    (1 + (final_size * herd_size - 1) * exp(-growth_rate * time_det))

  # DISEASE NOT PRESENT IN THE COUNTRY
  # In countries where the disease has been reported
  # Probability of at least one new outbreak not yet detected
  p_new <- 1 - exp(-p_years_outbreaks * time_det / 365)

  # Probability that a new outbreak escapes the protection zone
  p_scaped <- present * p_new * escape

  # In countries with neighbours that have reported the disease
  # Proportion of years with recorded outbreaks in neighbouring countries
  p_border <- mcnode_na_rm(
    n_border_years_outbreaks / n_border_years_info
  )
  # Probability of an introduction not detected by surveillance
  p_intro <- border_present * p_border * (1 - system_se)

  # Combined probability of recent undetected infection at origin
  p_recent <- 1 - (1 - p_scaped) * (1 - p_intro)

  # DISEASE PRESENT IN THE COUNTRY
  # Probability of outbreak
  p_outbreak <- present * p_years_outbreaks

  # Combine outbreak and recent undetected infection
  p_infected <- 1 -
    (1 - p_recent) * (1 - p_outbreak)
})

# Live-animal pathway
animal_entry_exp <- quote({
  # Number of infected animals before detection
  n_animals_pos <- n_herds_pos * w_prev *
    (census_heads / census_holdings)

  # Mean number of live animals per import operation
  import_size <- import_qty / import_operations

  # Probability that an animal is infected
  p_inf_animal <- n_animals_pos / census_heads

  # Share of infected animals that are symptomatic and therefore infectious.
  # EFSA (2014): about 80% of infected animals show clinical signs in
  # disease-free areas. Previously this step reused w_prev as
  # p_contag_animal, which counted the infected animals twice.
  p_symptomatic <- 0.8

  # Probability of disease entry through one live animal,
  # conditional on infection at origin
  p_entry_animal <- p_inf_animal *
    p_animal_survival *
    (1 - clinical_se_dest) *
    p_symptomatic
})

# Animal-products pathway
products_entry_exp <- quote({
  # Number and proportion of infected animals
  herd_size <- census_heads / census_holdings
  n_animals_pos <- n_herds_pos * w_prev * herd_size
  p_inf_animal <- n_animals_pos / census_heads

  # Mean number of animals by product per import operation
  import_size <- import_qty / qty_per_animal / import_operations

  # Probability that contamination reaches the destination through products
  p_entry_product <- p_inf_animal *
    (1 - p_animal_mortality) *
    (1 - clinical_se_origin) *
    p_contam_product *
    p_contag_product *
    (1 - p_elimin) *
    p_virus_survival

  # Probability of infecting animals through contaminated products
  p_product_inf_animal <- p_entry_product *
    p_exposure *
    p_contam_exposure *
    p_indir_trans
})
