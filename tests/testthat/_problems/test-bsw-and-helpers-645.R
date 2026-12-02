# Extracted from test-bsw-and-helpers.R:645

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "canpumf", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
.bsw_cache <- function() getOption("canpumf.cache_path", "")
.make_bsw_dir <- function(tmp) {
  vdir     <- file.path(tmp, "FAKE", "2099")
  meta_dir <- file.path(vdir, "metadata")
  dir.create(meta_dir, recursive = TRUE)
  vars <- tibble::tibble(
    name = c("ID", "WEIGHT"),
    label_en = c("Record ID", "Survey weight"),
    label_fr = c("Identifiant", "Poids"),
    type = c("numeric", "numeric"),
    decimals = c(0L, 0L),
    missing_low = c(NA_real_, NA_real_),
    missing_high = c(NA_real_, NA_real_)
  )
  readr::write_csv(vars, file.path(meta_dir, "variables.csv"))
  readr::write_csv(
    tibble::tibble(name = character(), val = character(),
                   label_en = character(), label_fr = character()),
    file.path(meta_dir, "codes.csv")
  )
  readr::write_csv(
    tibble::tibble(ID = as.character(1:20), WEIGHT = as.character(rep(100L, 20))),
    file.path(vdir, "survey.csv")
  )
  writeLines("", file.path(vdir, "sentinel.txt"))
  vdir
}
.bsw_db <- function(df, env = parent.frame(), series = "ROWT", version = "2020") {
  cache   <- withr::local_tempdir(.local_envir = env)
  s <- list(cache = cache, series = series, version = version, lang = "eng")
  s$db_path <- .pumf_db_path(s$series, s$version, cache)
  dir.create(dirname(s$db_path), recursive = TRUE, showWarnings = FALSE)
  s$tname <- .pumf_table_name(s$series, s$version, s$lang)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path)
  DBI::dbWriteTable(con, s$tname, df)
  DBI::dbDisconnect(con, shutdown = TRUE)
  s
}
.bsw_open <- function(s, read_only = FALSE, tname = s$tname) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path, read_only = read_only)
  t   <- dplyr::tbl(con, tname)
  .pumf_register_con(con, s$series, s$version, s$cache, s$lang)
  t
}
.bsw_append <- function(s, df) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, s$tname, df, append = TRUE)
}
.bsw_read <- function(s, table = "pumf_bsw_wt", order = '"ID"') {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbGetQuery(con, sprintf('SELECT * FROM "%s" ORDER BY %s', table, order))
}
.bsw_stored_tables <- function(db_path) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbListTables(con)
}
.bsw_reps <- function(x, prefix = "CPBSW")
  grep(paste0("^", prefix, "[0-9]+$"), colnames(x), value = TRUE)

# test -------------------------------------------------------------------------
s <- .bsw_db(data.frame(ID = c(1, 1, 2, NA), K = 1:4, wt = c(1, 2, 3, 4)))
t <- .bsw_open(s, read_only = TRUE)
on.exit(try(close_pumf(t), silent = TRUE))
expect_error(
    suppressMessages(add_bootstrap_weights(t, "wt", id_col = "ID", n_replicates = 2L)),
    regexp = "does not identify the rows")
expect_error(
    suppressMessages(add_bootstrap_weights(t, "wt", id_col = "NOPE", n_replicates = 2L)),
    regexp = "neither a column")
