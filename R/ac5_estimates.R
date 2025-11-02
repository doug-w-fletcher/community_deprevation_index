get_acs_values <- function(db, years = c(2018, 2019, 2020, 2021, 2022, 2023)) {
  conn <- duckdb::dbConnect(duckdb::duckdb(db))
  on.exit(duckdb::dbDisconnect(conn, shutdown = TRUE))

  vec_acs_vars <- readr::read_csv(here("data", "acs_vars.csv")) |>
    pull(raw_variable_name) |>
    toupper()

  state_fips <- tidycensus::fips_codes |>
    distinct(state, state_code) |>
    filter(state %notin% c("AS", "GU", "MP", "PR", "UM", "VI")) |>
    pull(state_code)

  download_index <- expand_grid(
    year = years,
    geography = c("blockgroup", "tract", "county", "state"),
    state_fips = state_fips
  )

  purrr::map(
    split(download_index, seq_len(nrow(download_index)))[
      2:nrow(download_index)
    ],
    ~ {
      tidycensus::get_acs(
        geography = .x$geography,
        variables = vec_acs_vars,
        year = .x$year,
        state = .x$state_fips
      ) |>
        select(!c(NAME)) |>
        as_duckdb_tibble() |>
        pivot_wider(
          names_from = variable,
          values_from = c(estimate, moe),
          names_glue = "{variable}_{.value}",
        ) |>
        rename_with(tolower) |>
        mutate(year = .x$year) |>
        relocate(year, .before = geoid) |>
        DBI::dbAppendTable(
          conn = conn,
          name = str_remove_all(.x$geography, " "),
          value = _,
        )

      # Be nice to the API
      Sys.sleep(0.5)

      message(paste("Saving dataset:", x$geography, .x$year, .x$state_fips))
    }
  )
}
