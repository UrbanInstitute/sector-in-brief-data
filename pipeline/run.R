# Top-level pipeline entrypoint.
# Usage:
#   Rscript pipeline/run.R                  # full run, publish to sandbox
#   Rscript pipeline/run.R --dry-run        # stage locally, no S3 upload
#   Rscript pipeline/run.R --prod           # publish to prod prefix (gated)
#
# Reads config.yml from the cwd, materializes inputs from S3 into a local
# cache, runs the panels, and publishes the vintage.

suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tibble); library(nccsdata)
})

# Source package functions (no devtools dependency at runtime).
for (f in list.files("R", "\\.R$", full.names = TRUE)) source(f)

args     <- commandArgs(trailingOnly = TRUE)
dry_run  <- "--dry-run" %in% args
to_prod  <- "--prod"    %in% args

cfg <- read_config()
message("Vintage: ", cfg$vintage,
        if (to_prod) "  (PROD)" else "  (SANDBOX)")

cache <- cfg$local$cache_dir
dir.create(cache, recursive = TRUE, showWarnings = FALSE)

# ---- 1. BMF -----------------------------------------------------------------
bmf_local <- file.path(cache, basename(cfg$inputs$bmf))
if (!file.exists(bmf_local)) {
  message("Downloading BMF ...")
  system2("aws", c("s3", "cp", cfg$inputs$bmf, bmf_local,
                   "--profile", cfg$aws$profile), stdout = FALSE)
}
# County FIPS crosswalk (nccs-data-bmf) — optional. When present it canonicalizes
# the county dimension across every output; when absent, labels pass through.
county_xw <- NULL
xw_uri <- cfg$inputs$county_crosswalk
if (!is.null(xw_uri)) {
  xw_local <- file.path(cache, basename(xw_uri))
  if (!file.exists(xw_local)) {
    message("Downloading county crosswalk ...")
    system2("aws", c("s3", "cp", xw_uri, xw_local,
                     "--profile", cfg$aws$profile), stdout = FALSE, stderr = FALSE)
  }
  if (file.exists(xw_local)) {
    county_xw <- read_county_crosswalk(xw_local)
    message("county crosswalk rows: ", format(nrow(county_xw), big.mark = ","))
  } else {
    message("  county crosswalk unavailable (", xw_uri,
            ") — skipping county canonicalization")
  }
}

# CBSA crosswalk (nccs-data-bmf) — optional. county FIPS -> OMB Metro/Micro area.
# When present it assigns Metro/Micro Area + CBSA Code off the resolved county
# FIPS; when absent those columns are NA and no cbsa artifact is published.
cbsa_xw <- NULL
cbsa_uri <- cfg$inputs$cbsa_crosswalk
if (!is.null(cbsa_uri)) {
  cbsa_local <- file.path(cache, basename(cbsa_uri))
  if (!file.exists(cbsa_local)) {
    message("Downloading CBSA crosswalk ...")
    system2("aws", c("s3", "cp", cbsa_uri, cbsa_local,
                     "--profile", cfg$aws$profile), stdout = FALSE, stderr = FALSE)
  }
  if (file.exists(cbsa_local)) {
    cbsa_xw <- read_cbsa_crosswalk(cbsa_local)
    message("cbsa crosswalk rows: ", format(nrow(cbsa_xw), big.mark = ","))
  } else {
    message("  cbsa crosswalk unavailable (", cbsa_uri,
            ") — Metro/Micro Area will be NA")
  }
}

# CT planning-region crosswalk (nccs-data-bmf) — optional. Connecticut's retired
# counties span multiple 2022 planning regions, so CT is unresolvable by label;
# this crosswalk lets read_bmf resolve CT rows by coordinate. When absent, CT
# rows stay unassigned (the pre-2026.08 behavior).
ct_xw <- NULL
ct_uri <- cfg$inputs$ct_planning_region_crosswalk
if (!is.null(ct_uri)) {
  ct_local <- file.path(cache, basename(ct_uri))
  if (!file.exists(ct_local)) {
    message("Downloading CT planning-region crosswalk ...")
    system2("aws", c("s3", "cp", ct_uri, ct_local,
                     "--profile", cfg$aws$profile), stdout = FALSE, stderr = FALSE)
  }
  if (file.exists(ct_local)) {
    ct_xw <- read_ct_planning_region_crosswalk(ct_local)
    message("CT planning-region crosswalk rows: ",
            format(nrow(ct_xw), big.mark = ","))
  } else {
    message("  CT planning-region crosswalk unavailable (", ct_uri,
            ") — Connecticut will stay unassigned")
  }
}

bmf <- read_bmf(bmf_local, cbsa_crosswalk = cbsa_xw, county_crosswalk = county_xw,
                ct_crosswalk = ct_xw)
message("BMF rows: ", format(nrow(bmf), big.mark = ","))

# ---- 2. CORE (for static Size) ---------------------------------------------
nn_range <- cfg$year_ranges$number_nonprofits
years_990 <- seq.int(nn_range[1], nn_range[2])
core_dir  <- file.path(cache, "core")
dir.create(core_dir, recursive = TRUE, showWarnings = FALSE)

core_990_uri_tbl <- core_990_paths(cfg, years_990)
core_pf_uris     <- core_pf_paths(cfg, years_990)

materialize <- function(uri, dest_dir = core_dir) {
  if (is.na(uri)) return(NA_character_)
  local <- file.path(dest_dir, basename(uri))
  if (file.exists(local)) return(local)
  status <- system2("aws", c("s3", "cp", uri, local,
                             "--profile", cfg$aws$profile),
                    stdout = FALSE, stderr = FALSE)
  if (status != 0) return(NA_character_)
  local
}

message("Downloading CORE 990combined (", nrow(core_990_uri_tbl), " years) ...")
core_990_uri_tbl$combined_local <- vapply(core_990_uri_tbl$combined_uri,
                                          materialize, character(1))
message("Downloading CORE 990 (modern, for Pt IX) ...")
core_990_uri_tbl$full_local     <- vapply(core_990_uri_tbl$full_uri,
                                          materialize, character(1))
message("Downloading CORE 990pf ...")
local_pf <- vapply(core_pf_uris, materialize, character(1))

missing_990 <- core_990_uri_tbl$year[is.na(core_990_uri_tbl$combined_local)]
missing_pf  <- names(local_pf)[is.na(local_pf)]
if (length(missing_990) > 0)
  message("  CORE 990combined missing for: ", paste(missing_990, collapse = ", "))
if (length(missing_pf) > 0)
  message("  CORE 990pf missing for: ",       paste(missing_pf, collapse = ", "))

core_990_uri_tbl <- core_990_uri_tbl[!is.na(core_990_uri_tbl$combined_local), , drop = FALSE]
local_pf <- local_pf[!is.na(local_pf)]

core_990 <- dplyr::bind_rows(lapply(seq_len(nrow(core_990_uri_tbl)), function(i) {
  row <- core_990_uri_tbl[i, ]
  full_local <- if (!is.na(row$full_local)) row$full_local else NULL
  read_core_990_year(row$year, row$combined_local, full_local)
}))
core_pf_raw <- dplyr::bind_rows(lapply(local_pf, read_core_990pf_raw))
core_pf     <- core_pf_raw[, intersect(names(core_pf_raw),
                                       c("ein","tax_year","source_form",
                                         "total_revenue","total_expenses",
                                         "total_assets","total_contributions",
                                         "total_benefits"))]
message("CORE 990 rows: ", format(nrow(core_990), big.mark = ","),
        "  |  CORE PF rows: ", format(nrow(core_pf), big.mark = ","))

# ---- 3. Org metadata --------------------------------------------------------
org_metadata <- build_org_metadata(bmf, core_990 = core_990, core_990pf = core_pf)

# ---- 4. Panels --------------------------------------------------------------
panels <- list()
panels$number_nonprofits <- build_number_nonprofits(org_metadata, years_990)
message("number_nonprofits rows: ", format(nrow(panels$number_nonprofits), big.mark = ","))

fin_range  <- cfg$year_ranges$finances
years_fin  <- seq.int(fin_range[1], fin_range[2])
panels$finances <- build_finances(core_990, core_pf, org_metadata, years_fin)
message("finances rows: ", format(nrow(panels$finances), big.mark = ","))

pfg_range  <- cfg$year_ranges$pf_grants
years_pfg  <- seq.int(pfg_range[1], pfg_range[2])
panels$pf_grants <- build_pf_grants(core_pf_raw, org_metadata, years_pfg)
message("pf_grants rows: ", format(nrow(panels$pf_grants), big.mark = ","))

# ---- 4b. efile panels (government_grants, program_related_investments) ------
# Two filing-grain metric tables from the efile Phase 0 slice (phase0/latest).
efile_dir <- file.path(cache, "efile")
dir.create(efile_dir, recursive = TRUE, showWarnings = FALSE)

gg_local  <- materialize(cfg$inputs$efile$government_grants, efile_dir)
pri_local <- materialize(cfg$inputs$efile$program_related_investments, efile_dir)

gg_range  <- cfg$year_ranges$government_grants
years_gg  <- seq.int(gg_range[1], gg_range[2])
if (!is.na(gg_local)) {
  gov_grants_raw <- read_government_grants_raw(gg_local)
  panels$government_grants <-
    build_government_grants(gov_grants_raw, org_metadata, years_gg)
  message("government_grants rows: ",
          format(nrow(panels$government_grants), big.mark = ","))
} else {
  message("  efile government_grants missing — skipping government_grants panel")
}

pri_range <- cfg$year_ranges$program_related_investments
years_pri <- seq.int(pri_range[1], pri_range[2])
if (!is.na(pri_local)) {
  pf_pri_raw <- read_program_related_investments_raw(pri_local)
  panels$program_related_investments <-
    build_program_related_investments(pf_pri_raw, org_metadata, years_pri)
  message("program_related_investments rows: ",
          format(nrow(panels$program_related_investments), big.mark = ","))
} else {
  message("  efile program_related_investments missing — ",
          "skipping program_related_investments panel")
}

# ---- 4c. DAF ----------------------------------------------------------------
daf_dir <- file.path(cache, "daf")
dir.create(daf_dir, recursive = TRUE, showWarnings = FALSE)
daf_url_tbl <- daf_paths(cfg)

# The download is kept in a folder named after the e-file release (the last
# folder of the URL, for example "efile_v3_1"). Every release uses the same
# file names, so without the folder a new release would reuse the old files.
materialize_url <- function(url) {
  release_dir <- file.path(daf_dir, basename(dirname(url)))
  dir.create(release_dir, recursive = TRUE, showWarnings = FALSE)
  local <- file.path(release_dir, basename(url))
  if (file.exists(local)) return(local)
  status <- utils::download.file(url, local, mode = "wb", quiet = TRUE)
  if (status != 0) return(NA_character_)
  local
}

message("Downloading DAF orgs (", nrow(daf_url_tbl), " years) ...")
daf_url_tbl$orgs_local <- vapply(daf_url_tbl$orgs_url, materialize_url, character(1))
daf_url_tbl <- daf_url_tbl[!is.na(daf_url_tbl$orgs_local), , drop = FALSE]
daf <- read_daf(tibble::tibble(tax_year = daf_url_tbl$tax_year,
                               orgs_url = daf_url_tbl$orgs_local))
message("DAF rows: ", format(nrow(daf), big.mark = ","))

# Fund counts the build blanked as reporting errors (ADR 0062). The list is
# printed and saved beside the downloads, so that the release note can carry it.
blanked_daf_counts <- daf_blanked_fund_counts(daf)
message("DAF returns whose fund count was blanked: ", nrow(blanked_daf_counts),
        ", holding ",
        round(100 * sum(blanked_daf_counts$num_dafs_as_filed) / sum(daf$num_dafs_as_filed, na.rm = TRUE)),
        "% of all funds as filed")
blanked_daf_counts_file <- file.path(daf_dir, "blanked_fund_counts.csv")
utils::write.csv(blanked_daf_counts, blanked_daf_counts_file, row.names = FALSE)
message("List saved to ", blanked_daf_counts_file)

# Large sponsors with no return in the following year. Nothing is removed.
absent_daf_sponsors <- daf_large_sponsors_absent(daf)
message("Large DAF sponsors with no return in the following tax year: ", nrow(absent_daf_sponsors))
if (nrow(absent_daf_sponsors) > 0L) {
  message(paste(utils::capture.output(print(as.data.frame(absent_daf_sponsors))),
                collapse = "\n"))
}

daf_range <- cfg$year_ranges$daf
years_daf <- seq.int(daf_range[1], daf_range[2])
panels$daf <- build_daf(daf, org_metadata, years_daf)
message("daf rows: ", format(nrow(panels$daf), big.mark = ","))

# ---- 4d. Static dimension files --------------------------------------------
panels$nested_geographies <- list(df = build_nested_geographies(bmf),
                                  format = "csv")
message("nested_geographies rows: ",
        format(nrow(panels$nested_geographies$df), big.mark = ","))

# County FIPS crosswalk artifact (canonical (state, county) -> FIPS), for
# downstream FIPS-keyed filtering. Only emitted when the upstream crosswalk
# was available this run.
if (!is.null(county_xw)) {
  panels$county_fips_crosswalk <- build_county_crosswalk(county_xw)
  message("county_fips_crosswalk rows: ",
          format(nrow(panels$county_fips_crosswalk), big.mark = ","))
}

# CBSA crosswalk artifact (county FIPS -> OMB Metro/Micro + CSA), for FIPS-keyed
# metro rollups + audit. DATA-DERIVED universe (see read_cbsa_crosswalk caveat).
# Only emitted when the upstream crosswalk was available this run.
if (!is.null(cbsa_xw)) {
  panels$cbsa_crosswalk <- build_cbsa_crosswalk(cbsa_xw)
  message("cbsa_crosswalk rows: ",
          format(nrow(panels$cbsa_crosswalk), big.mark = ","))
}

# ---- 4e. Data dictionary ----------------------------------------------------
# Build from the actual schemas + curated descriptions. Lives in the same
# vintage prefix so it's pinned to the data it documents.
dd_panels <- list()
for (nm in names(panels)) {
  entry <- panels[[nm]]
  fname <- if (inherits(entry, "data.frame"))
    paste0(nm, ".parquet")
  else
    paste0(nm, ".", entry$format %||% "parquet")
  dd_panels[[fname]] <- if (inherits(entry, "data.frame")) entry else entry$df
}
panels$data_dictionary <- build_data_dictionary(dd_panels)
message("data_dictionary rows: ",
        format(nrow(panels$data_dictionary), big.mark = ","))

# ---- 5. Publish -------------------------------------------------------------
publish_vintage(panels, cfg, sandbox = !to_prod, dry_run = dry_run)
