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
# "-05:00", or "Z" for no offset; R reads an offset as "-0500", so "Z" becomes
# "+0000" and the colon is removed first.
.daf_filing_time_in_seconds <- function(time_stamp) {
  if (inherits(time_stamp, "POSIXct")) {
    return(as.numeric(time_stamp))
  }

  offset_in_digits <- sub("Z$", "+00:00", as.character(time_stamp))
  offset_without_colon <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", offset_in_digits)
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

# ---- Fund counts that are reporting errors ----------------------------------
# Some organizations enter a dollar amount, or another wrong value, as their
# number of funds. These made up about 93% of all funds counted in tax years
# 2021 to 2023. The build blanks such a count and keeps the return and its
# dollar amounts. The rule, its reasons and its limits are in ADR 0062
# (nccs-contracts/decisions/).
#
# Terms used below:
#   fund count  the number of funds at the end of the year, as filed
#   family      one of the two sets of columns on the schedule: donor-advised
#               funds (`*_DAF`) and other similar funds (`*_OTH`)
#   value       the end-of-year value of the funds, in dollars

# A fund count below this is never blanked: small numbers match by chance.
DAF_FUND_COUNT_CHECKED_FROM <- 1000
# A real sponsor holds at least this many dollars for each fund ...
DAF_VALUE_PER_FUND_EXPECTED <- 100
# ... or, when its funds hold little, takes in or grants at least this many
# dollars for each fund in the year (giving platforms with small accounts).
DAF_FLOW_PER_FUND_EXPECTED <- 10

DAF_BLANKED_EQUALS_DOLLARS <- "equals a dollar amount on the same return"
DAF_BLANKED_NO_DOLLARS     <- "no dollars behind the count"

# TRUE where a fund count of one family is large enough to check and equals
# the contributions, grants or value of the same family.
.daf_count_equals_own_dollars <- function(fund_count, contributions, grants, value) {
  is_checked <- !is.na(fund_count) & fund_count >= DAF_FUND_COUNT_CHECKED_FROM
  equals_a_dollar_amount <- fund_count == contributions | fund_count == grants | fund_count == value

  # A blank dollar amount equals nothing.
  return(is_checked & dplyr::coalesce(equals_a_dollar_amount, FALSE))
}

# Why the fund count of each return is blanked, or blank where it is kept.
# `df` holds the source columns of the newest filing of each return; the other
# arguments are the two families added together.
.daf_fund_count_blanked_reason <- function(df, fund_count, contributions, grants, value) {
  equals_own_dollars <-
    .daf_count_equals_own_dollars(df$SD_01_TOT_NUM_EOY_DAF, df$SD_01_AGGREGATE_CONTR_DAF,
                                  df$SD_01_AGGREGATE_GRANT_DAF, df$SD_01_AGGREGATE_VALUE_EOY_DAF) |
    .daf_count_equals_own_dollars(df$SD_01_TOT_NUM_EOY_OTH, df$SD_01_AGGREGATE_CONTR_OTH,
                                  df$SD_01_AGGREGATE_GRANT_OTH, df$SD_01_AGGREGATE_VALUE_EOY_OTH)

  is_checked <- !is.na(fund_count) & fund_count >= DAF_FUND_COUNT_CHECKED_FROM
  holds_too_little <- is.na(value) | value < DAF_VALUE_PER_FUND_EXPECTED * fund_count
  # The larger of contributions and grants; zero when both are blank.
  largest_flow <- pmax(0, contributions, grants, na.rm = TRUE)
  moves_too_little <- largest_flow < DAF_FLOW_PER_FUND_EXPECTED * fund_count
  has_no_dollars_behind_it <- is_checked & holds_too_little & moves_too_little

  reason <- dplyr::case_when(
    equals_own_dollars       ~ DAF_BLANKED_EQUALS_DOLLARS,
    has_no_dollars_behind_it ~ DAF_BLANKED_NO_DOLLARS,
    .default = NA_character_
  )
  return(reason)
}

#' Read the DAF "orgs" e-file CSV (one tax year)
#'
#' Source: `SD-P01-T00-ORGS-DONOR-ADVISED-FUNDS-OTH-{YYYY}.CSV`. The schedule
#' reports DAFs and "other similar funds" as parallel column families
#' (`*_DAF` / `*_OTH`); we collapse each metric to a single canonical column
#' by summing the two with NA-preservation. When an organization filed the
#' same return more than once, only the newest filing is read. A fund count
#' that is a reporting error is blanked (see ADR 0062); the return and its
#' dollar amounts are kept.
#'
#' @param path local path or HTTP(S) URL to the orgs CSV.
#' @param tax_year integer; rows where the source `TAX_YEAR` does not match
#'   are dropped (the raw files contain filings reported in year YYYY whose
#'   `TAX_YEAR` is most often YYYY but can spill).
#' @return tibble with `ein`, `tax_year`, `num_dafs`, `contributions`,
#'   `grants`, `value`, and three columns about the fund count: `has_daf`
#'   (1 when the return reports a fund count above zero, blanked or not),
#'   `num_dafs_as_filed` and `num_dafs_blanked_reason` (blank when the count
#'   is kept).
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

  fund_count_as_filed <- .daf_sum2(df$SD_01_TOT_NUM_EOY_DAF,         df$SD_01_TOT_NUM_EOY_OTH)
  contributions       <- .daf_sum2(df$SD_01_AGGREGATE_CONTR_DAF,     df$SD_01_AGGREGATE_CONTR_OTH)
  grants              <- .daf_sum2(df$SD_01_AGGREGATE_GRANT_DAF,     df$SD_01_AGGREGATE_GRANT_OTH)
  value               <- .daf_sum2(df$SD_01_AGGREGATE_VALUE_EOY_DAF, df$SD_01_AGGREGATE_VALUE_EOY_OTH)
  blanked_reason <- .daf_fund_count_blanked_reason(df, fund_count_as_filed,
                                                   contributions, grants, value)

  returns <- tibble::tibble(
    ein           = nccsdata::nccs_normalize_ein(df$EIN2),
    tax_year      = df$TAX_YEAR,
    num_dafs      = dplyr::if_else(is.na(blanked_reason), fund_count_as_filed, NA_real_),
    contributions = contributions,
    grants        = grants,
    value         = value,
    # Taken from the count as filed, so that a blanked count does not turn the
    # organization into one without funds.
    has_daf       = as.integer(!is.na(fund_count_as_filed) & fund_count_as_filed > 0),
    num_dafs_as_filed       = fund_count_as_filed,
    num_dafs_blanked_reason = blanked_reason
  )
  return(returns)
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

#' List the returns whose fund count the build blanked
#'
#' @param daf tibble from [read_daf].
#' @return tibble with `ein`, `tax_year`, `num_dafs_as_filed`, `value` and
#'   `num_dafs_blanked_reason`, one row per blanked return, largest count
#'   first. Zero rows when no count was blanked.
#' @export
daf_blanked_fund_counts <- function(daf) {
  blanked <- daf |>
    dplyr::filter(!is.na(.data$num_dafs_blanked_reason)) |>
    dplyr::select("ein", "tax_year", "num_dafs_as_filed", "value", "num_dafs_blanked_reason") |>
    dplyr::arrange(dplyr::desc(.data$num_dafs_as_filed))
  return(blanked)
}

#' List large sponsors that have no return in the following tax year
#'
#' Returns reach the IRS over several years, so a recent year can lack the
#' return of a very large sponsor, and its totals then fall for that reason
#' alone. This function does not change or remove anything: it lists the gaps
#' so that each build shows them.
#'
#' @param daf tibble from [read_daf], with `ein`, `tax_year` and `value`.
#' @param sponsors_checked integer; how many of each year's largest sponsors,
#'   by end-of-year value, to look for in the following year.
#' @return tibble with `ein`, `tax_year` (the year with no return) and
#'   `value_year_before`, largest first. Zero rows when none is absent.
#' @export
daf_large_sponsors_absent <- function(daf, sponsors_checked = 10) {
  value_by_sponsor <- daf |>
    dplyr::summarise(value = sum(.data$value, na.rm = TRUE), .by = c("ein", "tax_year"))

  # Each year's largest sponsors, labeled with the year in which to look for them.
  largest_the_year_before <- value_by_sponsor |>
    dplyr::slice_max(.data$value, n = sponsors_checked, by = "tax_year", with_ties = FALSE) |>
    dplyr::transmute(ein = .data$ein, tax_year = .data$tax_year + 1L,
                     value_year_before = .data$value) |>
    dplyr::filter(.data$tax_year %in% daf$tax_year)

  absent <- largest_the_year_before |>
    dplyr::anti_join(value_by_sponsor, by = c("ein", "tax_year")) |>
    dplyr::arrange(dplyr::desc(.data$value_year_before))
  return(absent)
}
