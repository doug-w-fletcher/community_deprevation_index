connect_duckdb <- function(db, create_tables = FALSE) {
  conn <- duckdb::dbConnect(duckdb::duckdb(db))

  # Create a table in data base for each geography unit
  if (create_tables) {
    walk(
      c("blockgroup", "tract", "county", "state"),
      ~ {
        sql_query <- glue_sql(
          read_file(here("queries", "setup.sql")),
          geography = dbQuoteIdentifier(conn, .x),
          .con = conn
        )
        DBI::dbExecute(conn, sql_query)
      }
    )
  }

  # Return connection string
  conn
}
