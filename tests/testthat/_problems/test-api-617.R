# Extracted from test-api.R:617

# prequel ----------------------------------------------------------------------
.sentinel_db <- function(with_companion = TRUE, env = parent.frame()) {
  cache <- withr::local_tempdir(.local_envir = env)
  s <- list(cache = cache, series = "SENT", version = "2099", lang = "eng")
  s$db_path <- .pumf_db_path(s$series, s$version, cache)
  dir.create(dirname(s$db_path), recursive = TRUE, showWarnings = FALSE)
  s$tname <- .pumf_table_name(s$series, s$version, s$lang)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path)
  DBI::dbWriteTable(con, s$tname,
    data.frame(pumf_row_id = 1:4, INC = c(10, NA, NA, 40), HRS = c(NA, 2, 3, 4)))
  if (with_companion)
    DBI::dbWriteTable(con, .sentinel_table_name(s$tname),
      data.frame(pumf_row_id = c(1L, 2L, 3L),
                 INC = factor(c(NA, "Not available", "Not applicable")),
                 HRS = factor(c("Not applicable", NA, NA))))
  DBI::dbDisconnect(con, shutdown = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = s$db_path, read_only = TRUE)
  .pumf_register_con(con, s$series, s$version, cache, s$lang)
  dplyr::tbl(con, s$tname)
}

# test -------------------------------------------------------------------------
t <- .sentinel_db(with_companion = FALSE)
on.exit(close_pumf(t), add = TRUE)
con <- t$src$con
args <- list(con, "SENT", "2099", "eng", "eng", "/tmp/stamp-a.duckdb")
msg <- NULL
withCallingHandlers(
    spoke <- do.call(.pumf_check_build_stamp, args),
    message = function(m) { msg <<- conditionMessage(m); invokeRestart("muffleMessage") })
expect_true(spoke)
expect_match(msg, "SENT 2099 \\[eng\\] was built by canpumf before 0.6.1")
expect_match(msg, "codes that share a label are merged")
expect_match(msg, "refresh = TRUE.*list_pumf_cache\\(\\).*canpumf.stale_cache_message")
expect_silent(again <- do.call(.pumf_check_build_stamp, args))
expect_false(again)
expect_message(.pumf_check_build_stamp(con, "SENT", "2099", "fra", "fra",
                                         "/tmp/stamp-b.duckdb"),
                 "SENT 2099 \\[fra\\]")
vdir <- withr::local_tempdir()
db3  <- file.path(vdir, "stamped.duckdb")
wcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = db3)
DBI::dbWriteTable(wcon, "eng", data.frame(pumf_row_id = 1:2, X = 1:2))
.write_build_info(wcon, "eng")
DBI::dbDisconnect(wcon, shutdown = TRUE)
rcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = db3, read_only = TRUE)
on.exit(DBI::dbDisconnect(rcon, shutdown = TRUE), add = TRUE)
expect_message(res <- .pumf_check_build_stamp(rcon, "S", "v", "eng", "eng", db3),
                 "S v \\[eng\\] was built by a canpumf 0.6.1 development version.*refresh = TRUE")
expect_true(res)
dir.create(file.path(vdir, "metadata"))
.write_codes_applied(data.frame(name = "X", val = "1", label_en = "a", label_fr = "a"),
                       file.path(vdir, "metadata"))
expect_silent(res <- .pumf_check_build_stamp(rcon, "S", "v", "fra", "fra", db3))
expect_false(res)
