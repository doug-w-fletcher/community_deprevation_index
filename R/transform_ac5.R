transform_estimates <- function(db, geography) {
  conn <- duckdb::dbConnect(duckdb::duckdb(db))
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  dat_transformed <- tbl(conn, I(geography)) |>
    group_by(year) |>
    mutate(across(!geoid, ~ na_if(., 0))) |>
    transmute(
      geoid = geoid,
      # Component 1: 12 years or less of education, no diploma, %
      perc_12yrs_or_less_no_diploma = (b15003_002_estimate +
        b15003_003_estimate +
        b15003_004_estimate +
        b15003_005_estimate +
        b15003_006_estimate +
        b15003_007_estimate +
        b15003_008_estimate +
        b15003_009_estimate +
        b15003_010_estimate +
        b15003_011_estimate +
        b15003_012_estimate +
        b15003_013_estimate +
        b15003_014_estimate +
        b15003_015_estimate +
        b15003_016_estimate) /
        b15003_001_estimate,

      # Component 2: 16+ years of schooling, %
      perc_16plus_yrs_schooling = (b15003_022_estimate +
        b15003_023_estimate +
        b15003_024_estimate +
        b15003_025_estimate) /
        b15003_001_estimate,

      # Component 3: Employed in white collar jobs, %
      perc_white_collar = (c24010_003_estimate +
        c24010_027_estimate +
        c24010_039_estimate +
        c24010_063_estimate) /
        c24010_001_estimate,

      # Component 4: Families living below 100% of the federal poverty line, %
      perc_families_below_poverty = b17010_002_estimate / b17010_001_estimate,

      # Component 5: Crowding (households with more than 1 person per room), %
      perc_crowding = (b25014_005_estimate +
        b25014_006_estimate +
        b25014_007_estimate +
        b25014_011_estimate +
        b25014_012_estimate +
        b25014_013_estimate) /
        b25014_001_estimate,

      # Component 6: Households without high-speed internet, %
      perc_no_highspeed_internet = (b28002_003_estimate +
        b28002_013_estimate) /
        b28002_001_estimate,

      # Component 7: Households with no vehicle, %
      perc_no_vehicle = (b25044_003_estimate +
        b25044_010_estimate) /
        b25044_001_estimate,

      # Component 8: Households with incomplete plumbing, %
      perc_incomplete_plumbing = b25047_003_estimate / b25047_001_estimate,

      # Component 9: Income disparity
      income_disparity = log(
        100 *
          ((b19001_002_estimate + b19001_003_estimate + b19001_004_estimate) /
            (b19001_014_estimate +
              b19001_015_estimate +
              b19001_016_estimate +
              b19001_017_estimate))
      ),

      # Component 10: Median household income ($)
      median_household_income = b19013_001_estimate,
      median_household_income_moe = b19013_001_moe,

      # Component 11: Median gross rent ($)
      median_gross_rent = b25064_001_estimate,

      # Component 12: Median home value ($)
      median_home_value = b25077_001_estimate,

      # Component 13: Median monthly mortgage ($)
      median_monthly_mortgage = b25088_002_estimate,

      # Component 14: One-parent households, %
      perc_one_parent_households = (b11003_010_estimate +
        b11003_016_estimate) /
        b11003_001_estimate,

      # Component 15: Owner occupied housing, %
      perc_owner_occupied = b25003_002_estimate / b25003_001_estimate,

      # Component 16: Population living below 150% of the federal poverty line, %
      perc_below_150_poverty = (c17002_002_estimate +
        c17002_003_estimate +
        c17002_004_estimate +
        c17002_005_estimate) /
        c17002_001_estimate,

      # Component 17: Unemployed, %
      perc_unemployed = b23025_005_estimate / b23025_002_estimate,

      # Component 18: Uninsured, %
      perc_uninsured = (b27010_017_estimate +
        b27010_033_estimate +
        b27010_050_estimate +
        b27010_066_estimate) /
        b27010_001_estimate,

      # Validation fields
      total_population = b01001_001_estimate,
      total_housing_units = b25032_001_estimate
    )

  dat_transformed |>
    compute(I(paste0(geography, "_transformed")), temporary = FALSE)
}
