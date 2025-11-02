run_pca_analysis <- function(pca_ready_data, vars_pca) {
  vars_pca <- c(
    "perc_12yrs_or_less_no_diploma",
    "perc_16plus_yrs_schooling",
    "perc_white_collar",
    "perc_families_below_poverty",
    "perc_crowding",
    "perc_no_highspeed_internet",
    "perc_no_vehicle",
    "perc_incomplete_plumbing",
    "income_disparity",
    "median_household_income",
    "median_gross_rent",
    "median_home_value",
    "median_monthly_mortgage",
    "perc_one_parent_households",
    "perc_owner_occupied",
    "perc_below_150_poverty",
    "perc_unemployed",
    "perc_uninsured"
  )

  pca_recipe <- recipe(~., data = pca_ready_data) |>
    step_rm(geoid) |>
    step_impute_median(all_numeric_predictors()) |>
    step_normalize(all_numeric_predictors()) |>
    step_pca(all_numeric_predictors(), num_comp = 5)

  pca_prep <- prep(pca_recipe)

  list(
    recipe = pca_recipe,
    prepped = pca_prep,
    transformed = bake(pca_prep, new_data = NULL)
  )
}

calculate_cdi_scores <- function(pca_results, coalesced_data) {
  # Extract PC1 scores and join back with geoid
  pca_scores <- pca_results$transformed |>
    bind_cols(coalesced_data |> select(geoid))

  # Calculate CDI based on PC1 (first principal component)
  pca_scores |>
    mutate(
      cdi_raw = PC1,
      cdi_percentile = percent_rank(PC1) * 100
    ) |>
    select(geoid, cdi_raw, cdi_percentile, everything())
}

write_cdi_to_db <- function(db, cdi_scores) {
  conn <- duckdb::dbConnect(duckdb::duckdb(db))
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  duckdb::dbWriteTable(
    conn = conn,
    name = "cdi_scores",
    value = cdi_scores,
    overwrite = TRUE
  )

  message("CDI scores written to database")
  invisible(cdi_scores)
}
