# =============================================================================
# config.R
#
# This is the ONE file you should need to edit to point the whole pipeline at
# a new study / new dataset. Everything under R/ and the .Rmd report is
# written generically against these settings — no study-specific column
# names, file paths, or sex labels are hard-coded anywhere else.
#
# To adapt to a new project:
#   1. Point sample_file / population_file at the new CSVs.
#   2. Update id_var / sex_var if your cleaned column names differ.
#   3. Update population_filters if the population needs subsetting per group.
#   4. Add/remove derived_vars (e.g. BMI, combo-leg) as needed.
#   5. Update exclude_cols to drop any non-anthropometric columns from the
#      sample-vs-population comparison.
#   6. Update bivariate_pairs to the dimension pairs you want plotted.
# =============================================================================

study_config <- list(

  # --- identity ---------------------------------------------------------
  study_name      = "CT145E FAcT",   # label written to the "source" column & legends
  population_name = "CAESAR",

  # --- input / output paths ----------------------------------------------
  sample_file     = "Data/participant_CT145E.csv",
  population_file = "Data/CAESAR_FAcT.csv",
  output_dir      = "output",
  plot_dir        = "plots",

  # --- key columns --------------------------------------------------------
  # NOTE: these are the names AFTER janitor::clean_names() has run
  # (lower_snake_case), not the raw column headers in the CSV.
  id_var  = "id",
  sex_var = "sex",

  # --- per-group population filters ---------------------------------------
  # Named by the raw value of sex_var. Each entry is either TRUE (no filter)
  # or an rlang expression evaluated inside dplyr::filter() on the
  # population data for that group only.
  # Example below reproduces the original study's restriction to Regular
  # Force (service == 2) for the male comparison population.
  population_filters = list(
    M = TRUE, #rlang::expr(service == 2),
    F = TRUE
  ),

  # --- derived variables ---------------------------------------------------
  # Computed identically on both sample and population data right after
  # loading. Add more entries here (e.g. combo_leg) as your study needs them.
  # NOTE: participant_data.csv has no Weight/Stature columns, so `bmi` below
  # will be auto-skipped (with a warning) for the sample data -- it just
  # won't be available to compare. Delete this entry if you don't want the
  # warning, or add Weight/Stature back to the sample file to compute it.
  derived_vars = list(
    bmi = function(df) round(df$weight / (df$stature / 1000)^2, 2)
  ),

  # --- columns excluded from the sample-vs-population comparison ----------
  # (identifiers and grouping columns that aren't anthropometric variables)
  exclude_cols = c("sex", "source", "id", "weight"),

  # --- accommodation / percentile settings ---------------------------------
  accommodation_level = 90,  # percent, used for percentile ellipses, CI, and PCA accommodation boundary

  # --- PCA settings ----------------------------------------------------------
  # PCA is fit on the population data (per group), restricted to whichever
  # anthropometric columns the sample and population have in common (same
  # set the percentile comparison uses) -- there's no separate "variables of
  # interest" list to maintain here.
  pca = list(
    rotate   = TRUE,  # apply a varimax rotation to the retained components?
    nfactors = 2       # number of components/factors to retain
  ),

  # --- bivariate plots to generate -----------------------------------------
  # Each entry is one x/y pair (column names, post clean_names) to plot.
  # Add as many pairs as you like; the report loops over all of them.
  bivariate_pairs = list(
    list(x = "buttock_knee_length", y = "eye_height_sitting",
         title = "Buttock Knee Length vs Eye Height Sitting")
  )
)
