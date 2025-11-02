join_geographic_levels <- function(
  db,
  blockgroup_estimates,
  tract_estimates,
  county_estimates,
  state_estimates,
  output_table = "all_geographies_coalesced"
) {
  conn <- duckdb::dbConnect(duckdb::duckdb(db))
  on.exit(try(duckdb::dbDisconnect(conn, shutdown = TRUE), silent = TRUE))

  dat_joined_estimates <- tbl(conn, blockgroup_estimates) |>
    rename(blockgroup_geoid = geoid) |>
    mutate(
      tract_geoid = substr(blockgroup_geoid, 1, 11),
      county_geoid = substr(blockgroup_geoid, 1, 5),
      state_geoid = substr(blockgroup_geoid, 1, 2)
    ) |>
    left_join(
      tbl(conn, tract_estimates),
      by = join_by(tract_geoid == geoid, year),
      suffix = c(".blockgroup", ".tract")
    ) |>
    left_join(
      tbl(conn, county_estimates) |>
        rename_with(~ paste0(., ".county"), !geoid),
      by = join_by(county_geoid == geoid, year == year.county),
      suffix = c("", ".county")
    ) |>
    left_join(
      tbl(conn, state_estimates) |>
        rename_with(~ paste0(., ".state"), !geoid),
      by = join_by(state_geoid == geoid, year == year.state),
      suffix = c("", ".state")
    ) |>
    relocate(year, blockgroup_geoid, tract_geoid, county_geoid, state_geoid)

  dat_joined_estimates |>
    compute(I("all_geographies"), temporary = FALSE, overwrite = TRUE)

  # Return Table String name
  "all_geographies"
}

coalesce_geographic_levels <- function(db, joined_data) {
  conn <- duckdb::dbConnect(duckdb::duckdb(db))
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  dat_coalesced <- tbl(conn, joined_data) |>
    transmute(
      year = year,
      blockgroup_geoid = blockgroup_geoid,
      tract_geoid = tract_geoid,
      county_geoid = county_geoid,
      state_geoid = state_geoid,
      perc_below_150_poverty = coalesce(
        perc_below_150_poverty.blockgroup,
        perc_below_150_poverty.tract,
        perc_below_150_poverty.county,
        perc_below_150_poverty.state
      ),
      perc_families_below_poverty = coalesce(
        perc_families_below_poverty.blockgroup,
        perc_families_below_poverty.tract,
        perc_families_below_poverty.county,
        perc_families_below_poverty.state
      ),
      income_disparity = coalesce(
        income_disparity.blockgroup,
        income_disparity.tract,
        income_disparity.county,
        income_disparity.state
      ),
      perc_unemployed = coalesce(
        perc_unemployed.blockgroup,
        perc_unemployed.tract,
        perc_unemployed.county,
        perc_unemployed.state
      ),
      perc_one_parent_households = coalesce(
        perc_one_parent_households.blockgroup,
        perc_one_parent_households.tract,
        perc_one_parent_households.county,
        perc_one_parent_households.state
      ),
      perc_owner_occupied = coalesce(
        perc_owner_occupied.blockgroup,
        perc_owner_occupied.tract,
        perc_owner_occupied.county,
        perc_owner_occupied.state
      ),
      perc_crowding = coalesce(
        perc_crowding.blockgroup,
        perc_crowding.tract,
        perc_crowding.county,
        perc_crowding.state
      ),
      perc_no_vehicle = coalesce(
        perc_no_vehicle.blockgroup,
        perc_no_vehicle.tract,
        perc_no_vehicle.county,
        perc_no_vehicle.state
      ),
      perc_incomplete_plumbing = coalesce(
        perc_incomplete_plumbing.blockgroup,
        perc_incomplete_plumbing.tract,
        perc_incomplete_plumbing.county,
        perc_incomplete_plumbing.state
      ),
      median_gross_rent = coalesce(
        median_gross_rent.blockgroup,
        median_gross_rent.tract,
        median_gross_rent.county,
        median_gross_rent.state
      ),
      median_home_value = coalesce(
        median_home_value.blockgroup,
        median_home_value.tract,
        median_home_value.county,
        median_home_value.state
      ),
      median_monthly_mortgage = coalesce(
        median_monthly_mortgage.blockgroup,
        median_monthly_mortgage.tract,
        median_monthly_mortgage.county,
        median_monthly_mortgage.state
      ),
      perc_uninsured = coalesce(
        perc_uninsured.blockgroup,
        perc_uninsured.tract,
        perc_uninsured.county,
        perc_uninsured.state
      ),
      perc_12yrs_or_less_no_diploma = coalesce(
        perc_12yrs_or_less_no_diploma.blockgroup,
        perc_12yrs_or_less_no_diploma.tract,
        perc_12yrs_or_less_no_diploma.county,
        perc_12yrs_or_less_no_diploma.state
      ),
      perc_16plus_yrs_schooling = coalesce(
        perc_16plus_yrs_schooling.blockgroup,
        perc_16plus_yrs_schooling.tract,
        perc_16plus_yrs_schooling.county,
        perc_16plus_yrs_schooling.state
      ),
      perc_white_collar = coalesce(
        perc_white_collar.blockgroup,
        perc_white_collar.tract,
        perc_white_collar.county,
        perc_white_collar.state
      ),
      perc_no_highspeed_internet = coalesce(
        perc_no_highspeed_internet.blockgroup,
        perc_no_highspeed_internet.tract,
        perc_no_highspeed_internet.county,
        perc_no_highspeed_internet.state
      ),
      median_household_income = coalesce(
        median_household_income.blockgroup,
        median_household_income.tract,
        median_household_income.county,
        median_household_income.state
      )
    )

  compute(
    dat_coalesced,
    "all_geographies_coalesced",
    temporary = FALSE,
    overwrite = TRUE
  )

  message(paste(output_table, "was successfully created."))
}
