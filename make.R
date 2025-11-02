suppressPackageStartupMessages({
  library(tidycensus)
  library(duckdb)
  library(duckplyr)
  library(keyring)
  library(readr)
  library(here)
  library(purrr)
  library(tidyr)
  library(stringr)
  library(glue)
  library(tidymodels)
  library(dplyr)
})

# ----------------------------------------------------------------------------------------------- #
# Helper functions
# ----------------------------------------------------------------------------------------------- #
`%notin%` <- Negate(`%in%`)

# ----------------------------------------------------------------------------------------------- #
# Helper Functions
# -----------------------------------------------------------------------------------------------

db = here::here("data", "acs5_raw.duckdb")
# con <- dbConnect(duckdb(db))

# Only run this if intending to; this will download and overwrite values
# in the target database and takes a while to run
if (FALSE) {
  get_acs_values(db = db)
}

transform_estimates(db, "blockgroup")
transform_estimates(db, "tract")
transform_estimates(db, "county")
transform_estimates(db, "state")

join_geographic_levels(
  db = db,
  blockgroup_estimates = "blockgroup_transformed",
  tract_estimates = "tract_transformed",
  county_estimates = "county_transformed",
  state_estimates = "state_transformed",
)

coalesce_geographic_levels(db = db, "all_geographies")
