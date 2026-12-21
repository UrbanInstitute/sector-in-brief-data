.write_daf_fixture <- function(rows) {
  tmp <- tempfile(fileext = ".csv")
  utils::write.csv(rows, tmp, row.names = FALSE, na = "")
  tmp
}

test_that("read_daf_orgs sums DAF + OTH parallel columns", {
  fx <- .write_daf_fixture(data.frame(
    EIN2 = c("A", "B"),
    TAX_YEAR = c(2022, 2022),
    SD_01_TOT_NUM_EOY_DAF        = c(5, NA),
    SD_01_TOT_NUM_EOY_OTH        = c(2, 3),
    SD_01_AGGREGATE_CONTR_DAF    = c(100, 50),
    SD_01_AGGREGATE_CONTR_OTH    = c(50,  NA),
    SD_01_AGGREGATE_GRANT_DAF    = c(NA, NA),
    SD_01_AGGREGATE_GRANT_OTH    = c(NA, NA),
    SD_01_AGGREGATE_VALUE_EOY_DAF = c(1000, 2000),
    SD_01_AGGREGATE_VALUE_EOY_OTH = c(0,    500)
  ))
  out <- read_daf_orgs(fx, tax_year = 2022)
  expect_equal(out$num_dafs,      c(7, 3))
  expect_equal(out$contributions, c(150, 50))
  expect_true(all(is.na(out$grants)))            # both components NA → NA
  expect_equal(out$value,         c(1000, 2500))
})

test_that("read_daf_orgs filters to the requested tax_year", {
  fx <- .write_daf_fixture(data.frame(
    EIN2 = c("A", "B"),
    TAX_YEAR = c(2022, 2021),
    SD_01_TOT_NUM_EOY_DAF = c(1, 1),
    SD_01_TOT_NUM_EOY_OTH = c(0, 0),
    SD_01_AGGREGATE_CONTR_DAF = c(NA, NA), SD_01_AGGREGATE_CONTR_OTH = c(NA, NA),
    SD_01_AGGREGATE_GRANT_DAF = c(NA, NA), SD_01_AGGREGATE_GRANT_OTH = c(NA, NA),
    SD_01_AGGREGATE_VALUE_EOY_DAF = c(NA, NA), SD_01_AGGREGATE_VALUE_EOY_OTH = c(NA, NA)
  ))
  out <- read_daf_orgs(fx, tax_year = 2022)
  expect_equal(nrow(out), 1L)
  expect_equal(out$ein, nccsdata::nccs_normalize_ein("A"))
})

test_that("daf_paths returns one row per orgs year with absolute URLs", {
  cfg <- list(inputs = list(daf = list(
    orgs = list(`2022` = "u1", `2023` = "u2")
  )))
  out <- daf_paths(cfg)
  expect_equal(names(out), c("tax_year", "orgs_url"))
  expect_equal(out$tax_year, c(2022L, 2023L))
  expect_equal(out$orgs_url, c("u1", "u2"))
})

# One return per element. Every amount is reported in the donor-advised fund
# columns; the "other similar funds" columns stay blank.
.daf_returns <- function(count, contributions, grants, value) {
  n <- length(count)
  .write_daf_fixture(data.frame(
    EIN2 = sprintf("EIN-%02d-0000000", seq_len(n)), TAX_YEAR = rep(2022, n),
    SD_01_TOT_NUM_EOY_DAF = count,             SD_01_TOT_NUM_EOY_OTH = rep(NA, n),
    SD_01_AGGREGATE_CONTR_DAF = contributions, SD_01_AGGREGATE_CONTR_OTH = rep(NA, n),
    SD_01_AGGREGATE_GRANT_DAF = grants,        SD_01_AGGREGATE_GRANT_OTH = rep(NA, n),
    SD_01_AGGREGATE_VALUE_EOY_DAF = value,     SD_01_AGGREGATE_VALUE_EOY_OTH = rep(NA, n)
  ))
}

test_that("a fund count that equals a dollar amount on the same return is blanked", {
  # The first return repeats its end-of-year value as its number of funds.
  fx <- .daf_returns(count = c(8561935, 190193), contributions = c(0, 12.6e9),
                     grants = c(0, 10.3e9), value = c(8561935, 55.9e9))

  out <- read_daf_orgs(fx, tax_year = 2022)

  expect_equal(out$num_dafs, c(NA, 190193))
  expect_equal(out$value, c(8561935, 55.9e9))   # dollars are kept
  expect_equal(out$has_daf, c(1L, 1L))          # still an organization with funds
})

test_that("a large fund count with no dollars behind it is blanked", {
  # 1: a million funds and no dollars at all. 2: many small accounts with real
  # giving (about $3 a fund held, $22 a fund contributed). 3: $100 a fund held.
  fx <- .daf_returns(count = c(1004412, 1543203, 2000),
                     contributions = c(NA, 34e6, NA), grants = c(NA, 30e6, NA),
                     value = c(NA, 5.2e6, 200000))

  expect_equal(read_daf_orgs(fx, tax_year = 2022)$num_dafs, c(NA, 1543203, 2000))
})

test_that("a fund count under 1,000 is never blanked", {
  fx <- .daf_returns(count = c(999, 208), contributions = c(NA, 0),
                     grants = c(NA, 0), value = c(NA, 208))

  expect_equal(read_daf_orgs(fx, tax_year = 2022)$num_dafs, c(999, 208))
})

test_that("daf_blanked_fund_counts lists each blanked return with the count as filed", {
  fx <- .daf_returns(count = c(5700, 1004412, 12), contributions = c(0, NA, 100),
                     grants = c(0, NA, 50), value = c(5700, NA, 9000))

  listed <- daf_blanked_fund_counts(read_daf_orgs(fx, tax_year = 2022))

  expect_equal(listed$num_dafs_as_filed, c(1004412, 5700))   # largest first
  expect_equal(listed$num_dafs_blanked_reason,
               c(DAF_BLANKED_NO_DOLLARS, DAF_BLANKED_EQUALS_DOLLARS))
})

test_that("daf_large_sponsors_absent lists a large sponsor with no return in the next year", {
  daf <- tibble::tibble(
    ein      = c("11-1111111", "22-2222222", "33-3333333", "22-2222222", "33-3333333"),
    tax_year = c(2022L, 2022L, 2022L, 2023L, 2023L),
    value    = c(55.9e9, 31.5e9, 1e6, 41e9, 1e6)
  )

  absent <- daf_large_sponsors_absent(daf, sponsors_checked = 2)

  expect_equal(absent$ein, "11-1111111")
  expect_equal(absent$tax_year, 2023L)
  expect_equal(absent$value_year_before, 55.9e9)
})

.daf_filing_rows <- function(ein, period_end, time_stamp, num_daf, value_daf) {
  n <- length(ein)
  data.frame(
    EIN2 = ein, TAX_YEAR = rep(2022, n),
    TAX_PERIOD_END_DATE = period_end, RETURN_TIME_STAMP = time_stamp,
    OBJECTID = paste0("OID-", seq_len(n)),
    SD_01_TOT_NUM_EOY_DAF = num_daf,        SD_01_TOT_NUM_EOY_OTH = rep(NA, n),
    SD_01_AGGREGATE_CONTR_DAF = rep(NA, n), SD_01_AGGREGATE_CONTR_OTH = rep(NA, n),
    SD_01_AGGREGATE_GRANT_DAF = rep(NA, n), SD_01_AGGREGATE_GRANT_OTH = rep(NA, n),
    SD_01_AGGREGATE_VALUE_EOY_DAF = value_daf, SD_01_AGGREGATE_VALUE_EOY_OTH = rep(NA, n)
  )
}

test_that("read_daf_orgs keeps only the newest filing of a return", {
  # Organization A filed twice for the same period: an original, then a later
  # version with a corrected count. Organization B filed once.
  fx <- .write_daf_fixture(.daf_filing_rows(
    ein        = c("EIN-11-1111111", "EIN-11-1111111", "EIN-22-2222222"),
    period_end = c("2022-12-31", "2022-12-31", "2022-12-31"),
    time_stamp = c("2024-02-15T01:27:41-06:00", "2023-11-14T01:36:34-06:00",
                   "2023-05-01T10:00:00-05:00"),
    num_daf    = c(300, 279, 5),
    value_daf  = c(700, 635, 50)
  ))

  out <- read_daf_orgs(fx, tax_year = 2022)

  expect_equal(nrow(out), 2L)
  expect_equal(out$num_dafs[out$ein == nccsdata::nccs_normalize_ein("EIN-11-1111111")], 300)
  expect_equal(sum(out$value), 750)
})

test_that("read_daf_orgs compares filing times across time zones", {
  # The second row was filed one hour later, although its clock time is earlier.
  fx <- .write_daf_fixture(.daf_filing_rows(
    ein        = c("EIN-11-1111111", "EIN-11-1111111"),
    period_end = c("2022-12-31", "2022-12-31"),
    time_stamp = c("2023-11-14T10:00:00-05:00", "2023-11-14T08:00:00-08:00"),
    num_daf    = c(1, 2),
    value_daf  = c(10, 20)
  ))

  expect_equal(read_daf_orgs(fx, tax_year = 2022)$num_dafs, 2)
})

test_that("read_daf_orgs keeps two returns of one organization that end on different dates", {
  fx <- .write_daf_fixture(.daf_filing_rows(
    ein        = c("EIN-11-1111111", "EIN-11-1111111"),
    period_end = c("2022-06-30", "2022-12-31"),
    time_stamp = c("2023-01-10T10:00:00-05:00", "2023-06-10T10:00:00-05:00"),
    num_daf    = c(4, 6),
    value_daf  = c(40, 60)
  ))

  expect_equal(sort(read_daf_orgs(fx, tax_year = 2022)$num_dafs), c(4, 6))
})

test_that("the filing time is read the same from text and from a date-time", {
  as_text      <- "2023-11-14T08:00:00-08:00"
  as_date_time <- as.POSIXct("2023-11-14 16:00:00", tz = "UTC")

  expect_equal(.daf_filing_time_in_seconds(as_text), as.numeric(as_date_time))
  expect_equal(.daf_filing_time_in_seconds(as_date_time), as.numeric(as_date_time))
  expect_equal(.daf_filing_time_in_seconds("2023-11-14T16:00:00Z"), as.numeric(as_date_time))
  expect_true(is.na(.daf_filing_time_in_seconds(NA_character_)))
})

test_that("a filing with no time is kept only when the return has no other filing", {
  filings <- data.frame(
    EIN2 = c("EIN-11-1111111", "EIN-11-1111111", "EIN-22-2222222"),
    TAX_PERIOD_END_DATE = c("2022-12-31", "2022-12-31", "2022-12-31"),
    RETURN_TIME_STAMP = c(NA, "2023-11-14T08:00:00-08:00", NA),
    OBJECTID = c("OID-3", "OID-1", "OID-2")
  )

  kept <- .daf_newest_filing_per_return(filings)

  expect_equal(sort(kept$OBJECTID), c("OID-1", "OID-2"))
})

test_that("two filings received at the same time: the one with the higher IRS id is kept", {
  filings <- data.frame(
    EIN2 = c("EIN-11-1111111", "EIN-11-1111111"),
    TAX_PERIOD_END_DATE = c("2022-12-31", "2022-12-31"),
    RETURN_TIME_STAMP = c("2023-11-14T08:00:00-08:00", "2023-11-14T08:00:00-08:00"),
    OBJECTID = c("OID-1", "OID-2")
  )

  expect_equal(.daf_newest_filing_per_return(filings)$OBJECTID, "OID-2")
})

test_that("rows with no period end are all kept", {
  filings <- data.frame(
    EIN2 = c("EIN-11-1111111", "EIN-11-1111111"),
    TAX_PERIOD_END_DATE = c(NA, NA),
    RETURN_TIME_STAMP = c("2023-11-14T08:00:00-08:00", "2024-01-14T08:00:00-08:00"),
    OBJECTID = c("OID-1", "OID-2")
  )

  expect_equal(nrow(.daf_newest_filing_per_return(filings)), 2L)
})
