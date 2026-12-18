.DAF_ORG_COLS <- c("EIN2", "TAX_YEAR",
                   "SD_01_TOT_NUM_EOY_DAF",       "SD_01_TOT_NUM_EOY_OTH",
                   "SD_01_AGGREGATE_CONTR_DAF",   "SD_01_AGGREGATE_CONTR_OTH",
                   "SD_01_AGGREGATE_GRANT_DAF",   "SD_01_AGGREGATE_GRANT_OTH",
                   "SD_01_AGGREGATE_VALUE_EOY_DAF","SD_01_AGGREGATE_VALUE_EOY_OTH")

# The DAF e-file groups counts/dollars into two sub-totals per metric — DAFs
# proper plus "other similar funds" — and the dashboard reports the combined
# value. Helper: NA-preserving sum-of-two so we don't fabricate 0s when both
# components are NA.
.daf_sum2 <- function(a, b) {
  ifelse(is.na(a) & is.na(b), NA_real_,
         ifelse(is.na(a), b,
                ifelse(is.na(b), a, a + b)))
}

# Columns that say which filing a row is: the end of the period the return
# covers, when the IRS received the filing, and the IRS id of the filing.
.DAF_FILING_COLS <- c("TAX_PERIOD_END_DATE", "RETURN_TIME_STAMP", "OBJECTID")

# When the IRS received a filing, as seconds since 1970, so that filings from
# different time zones compare correctly. The CSV reader returns the column
# as a date-time when it recognizes the format and as text when it does not,
# so both are handled. The text form is ISO 8601 with the zone offset written
# "-05:00"; R reads an offset as "-0500", so the colon is removed first.
.daf_filing_time_in_seconds <- function(time_stamp) {
  if (inherits(time_stamp, "POSIXct")) {
    return(as.numeric(time_stamp))
  }

  offset_without_colon <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", as.character(time_stamp))
  filed_at <- as.POSIXct(offset_without_colon, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
  return(as.numeric(filed_at))
}

# Keep one row per return, where a return is one organization and one period
# end. An organization can file a return more than once (an original and a
# later corrected version), and the source table carries every filing. Without
# this step its funds and dollars are counted once per filing. The newest
# filing is kept because it is the organization's latest word. Two returns of
# one organization that end on different dates (a change of fiscal year) are
# different returns and both stay.
.daf_newest_filing_per_return <- function(df) {
  filed_at <- .daf_filing_time_in_seconds(df$RETURN_TIME_STAMP)

  # Newest first; a missing time sorts last; the filing id settles a tie.
  newest_first <- order(-filed_at, as.character(df$OBJECTID), decreasing = c(FALSE, TRUE),
                        na.last = TRUE, method = "radix")
  df <- df[newest_first, , drop = FALSE]

  # A row with no period end cannot be matched to another filing of the same
  # return, so it is always kept.
  has_period_end  <- !is.na(df$TAX_PERIOD_END_DATE)
  is_older_filing <- has_period_end &
    duplicated(df[, c("EIN2", "TAX_PERIOD_END_DATE"), drop = FALSE])
  return(df[!is_older_filing, , drop = FALSE])
}

#' Read the DAF "orgs" e-file CSV (one tax year)
#'
#' Source: `SD-P01-T00-ORGS-DONOR-ADVISED-FUNDS-OTH-{YYYY}.CSV`. The schedule
#' reports DAFs and "other similar funds" as parallel column families
#' (`*_DAF` / `*_OTH`); we collapse each metric to a single canonical column
#' by summing the two with NA-preservation. When an organization filed the
#' same return more than once, only the newest filing is read.
#'
#' @param path local path or HTTP(S) URL to the orgs CSV.
#' @param tax_year integer; rows where the source `TAX_YEAR` does not match
#'   are dropped (the raw files contain filings reported in year YYYY whose
#'   `TAX_YEAR` is most often YYYY but can spill).
#' @return tibble with `ein`, `tax_year`, `num_dafs`, `contributions`,
#'   `grants`, `value`.
#' @export
read_daf_orgs <- function(path, tax_year) {
  tax_year <- as.integer(tax_year)
  df <- arrow::read_csv_arrow(path) |> as.data.frame()
  for (col in setdiff(.DAF_ORG_COLS, "EIN2")) {
    if (!col %in% names(df)) df[[col]] <- NA_real_
  }
  for (col in setdiff(.DAF_FILING_COLS, names(df))) df[[col]] <- NA_character_
  df <- df[, c(.DAF_ORG_COLS, .DAF_FILING_COLS), drop = FALSE]

  num_cols <- setdiff(.DAF_ORG_COLS, c("EIN2", "TAX_YEAR"))
  for (col in num_cols) df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  df$TAX_YEAR <- suppressWarnings(as.integer(df$TAX_YEAR))
  df <- df[!is.na(df$TAX_YEAR) & df$TAX_YEAR == tax_year, , drop = FALSE]
  df <- .daf_newest_filing_per_return(df)

  tibble::tibble(
    ein           = nccsdata::nccs_normalize_ein(df$EIN2),
    tax_year      = df$TAX_YEAR,
    num_dafs      = .daf_sum2(df$SD_01_TOT_NUM_EOY_DAF,        df$SD_01_TOT_NUM_EOY_OTH),
    contributions = .daf_sum2(df$SD_01_AGGREGATE_CONTR_DAF,    df$SD_01_AGGREGATE_CONTR_OTH),
    grants        = .daf_sum2(df$SD_01_AGGREGATE_GRANT_DAF,    df$SD_01_AGGREGATE_GRANT_OTH),
    value         = .daf_sum2(df$SD_01_AGGREGATE_VALUE_EOY_DAF,df$SD_01_AGGREGATE_VALUE_EOY_OTH)
  )
}

#' Build the per-year DAF source URLs from config
#'
#' Returns a tibble with `tax_year` and `orgs_url`, one row per year present in
#' `config$inputs$daf$orgs`. The Schedule D "orgs" extract is the only DAF
#' source consumed (the F9-P10 balance-sheet family was never read and was
#' removed 2026-05-30).
#'
#' @param config list from [read_config].
#' @return tibble with `tax_year`, `orgs_url`.
#' @export
daf_paths <- function(config) {
  orgs  <- config$inputs$daf$orgs
  years <- names(orgs)
  tibble::tibble(
    tax_year = as.integer(years),
    orgs_url = unlist(orgs[years], use.names = FALSE)
  )
}

#' Read multiple years of DAF orgs e-files and stack
#'
#' @param paths tibble with `tax_year` and `orgs_url` (from [daf_paths] or
#'   from a local materialization step).
#' @return stacked tibble in [read_daf_orgs] schema.
#' @export
read_daf <- function(paths) {
  stopifnot(all(c("tax_year", "orgs_url") %in% names(paths)))
  dplyr::bind_rows(lapply(seq_len(nrow(paths)), function(i) {
    read_daf_orgs(paths$orgs_url[i], paths$tax_year[i])
  }))
}

# No sponsor is known to hold close to a million donor-advised funds; the
# largest national sponsors report a few hundred thousand. A count above this
# is treated as a filing error to look at, not as a real count.
DAF_IMPLAUSIBLE_FUND_COUNT <- 1000000

#' List returns that report an implausible number of donor-advised funds
#'
#' Some organizations enter a dollar amount, or another wrong value, in the
#' field for the number of funds. The build publishes the values as filed.
#' This function does not change or remove anything: it lists the returns so
#' that each build shows them, and a person can decide what to do.
#'
#' @param daf tibble from [read_daf], with `ein`, `tax_year`, `num_dafs` and
#'   `value`.
#' @param limit numeric; a count above this is listed.
#' @return tibble with `ein`, `tax_year`, `num_dafs` and `value`, one row per
#'   listed return, largest count first. Zero rows when none is above `limit`.
#' @export
daf_implausible_fund_counts <- function(daf, limit = DAF_IMPLAUSIBLE_FUND_COUNT) {
  is_above_limit <- !is.na(daf$num_dafs) & daf$num_dafs > limit
  listed <- daf[is_above_limit, c("ein", "tax_year", "num_dafs", "value"), drop = FALSE]
  listed <- listed[order(-listed$num_dafs), , drop = FALSE]
  return(listed)
}
