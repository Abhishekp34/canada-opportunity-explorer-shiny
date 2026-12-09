# =============================================================================
# 01_fetch_sources.R
# Canada Labour Market & Affordability Dashboard -- DATA*6200 project
#
# PURPOSE
#   Download every dataset the dashboard uses directly from the official
#   source and save ONE file per dataset in the data/ folder:
#
#   data/job_bank_postings.csv          Job Bank postings (last N months combined)
#   data/job_bank_wages.csv             Job Bank wages (last N years combined)
#   data/job_bank_outlooks.csv          Job Bank 3-year employment outlooks
#   data/statcan_labour_force_cma.csv   StatCan 14-10-0459-01
#   data/statcan_employment_occ_cma.csv StatCan 14-10-0467-03
#   data/statcan_vacancies_noc.csv      StatCan 14-10-0444-01
#   data/statcan_population_cma.csv     StatCan 17-10-0148-01
#   data/cmhc_rental_market.csv         CMHC Rental Market Survey (rent + vacancy)
#   data/download_manifest.csv          what was downloaded, from where, when
#
#   How each source is reached:
#     Job Bank  -> open.canada.ca CKAN API (httr + jsonlite, as in lecture 15)
#     StatCan   -> Statistics Canada Web Data Service (WDS) API
#     CMHC      -> cmhc R package (wrapper around CMHC's data portal)
#
#   Intermediate downloads (zips, monthly files, Excel) go to a temporary
#   folder and are deleted afterwards; only the final CSVs are kept.
#
# HOW TO RUN
#   1. Open the project folder in RStudio (the folder that has README.md).
#   2. Run:  source("R/01_fetch_sources.R")
#   The first run downloads about 1-2 GB and can take 10-30 minutes.
#   Datasets whose CSV already exists are skipped, so re-running is cheap.
#   Set FORCE_REDOWNLOAD <- TRUE to fetch everything again.
# =============================================================================


# ---- 0. Packages ------------------------------------------------------------

needed <- c("httr", "jsonlite", "dplyr", "purrr", "readr", "readxl",
            "stringr", "tibble", "cmhc")
missing <- needed[!needed %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)

library(httr)      # GET() requests to the APIs (lecture 15)
library(jsonlite)  # parse JSON responses (lecture 15)
library(dplyr)
library(purrr)
library(readr)
library(readxl)    # the outlook file is Excel
library(stringr)
library(tibble)
library(cmhc)      # CMHC Housing Market Information Portal


# ---- 1. Settings --------------------------------------------------------------

# Run from the project root so relative paths work.
if (!file.exists("README.md")) {
  stop("Set your working directory to the project root folder ",
       "(Session > Set Working Directory > To Project Directory).")
}

DATA_DIR         <- "data"
TMP_DIR          <- file.path(tempdir(), "raw_downloads")
FORCE_REDOWNLOAD <- FALSE

N_POSTING_MONTHS <- 12   # monthly Job Bank posting files to combine (newest first)
N_WAGE_YEARS     <- 2    # yearly Job Bank wage files to combine (newest first)

dir.create(DATA_DIR, showWarnings = FALSE)
dir.create(TMP_DIR,  showWarnings = FALSE, recursive = TRUE)
options(timeout = 3600)  # large files need more than the default 60 s

# open.canada.ca dataset IDs (from docs/SOURCE_LINKS_AND_UPDATE_GUIDE.md)
CKAN_API <- "https://open.canada.ca/data/api/action/package_show"
JOB_BANK_IDS <- c(
  postings = "ea639e28-c0fc-48bf-b5dd-b8899bd43072",
  wages    = "adad580f-76b0-4502-bd05-20c125de9116",
  outlooks = "b0e112e9-cf53-4e79-8838-23cd98debe5b"
)

# Statistics Canada tables: output file name -> 8-digit product ID
STATCAN_WDS <- "https://www150.statcan.gc.ca/t1/wds/rest/getFullTableDownloadCSV"
STATCAN_TABLES <- c(
  statcan_labour_force_cma   = "14100459",  # Labour force characteristics by CMA, monthly
  statcan_employment_occ_cma = "14100467",  # Employment by occupation and CMA
  statcan_vacancies_noc      = "14100444",  # Job vacancies & offered wage by NOC, quarterly
  statcan_population_cma     = "17100148"   # Population estimates by CMA/CA, annual
)

# The 10 dashboard cities with Census CMA codes for the CMHC API.
# The cmhc docs don't state the CMA code format, so we try the 5-digit
# (province + CMA) form first and the 3-digit CMA code as a fallback.
CITIES <- tribble(
  ~city_key,            ~city_name,                     ~cma_codes,
  "toronto",            "Toronto",                      c("35535", "535"),
  "vancouver",          "Vancouver",                    c("59933", "933"),
  "calgary",            "Calgary",                      c("48825", "825"),
  "edmonton",           "Edmonton",                     c("48835", "835"),
  "ottawa_gatineau",    "Ottawa-Gatineau",              c("35505", "505", "24505"),
  "montreal",           "Montréal",                     c("24462", "462"),
  "kitchener_waterloo", "Kitchener-Cambridge-Waterloo", c("35541", "541"),
  "halifax",            "Halifax",                      c("12205", "205"),
  "winnipeg",           "Winnipeg",                     c("46602", "602"),
  "guelph",             "Guelph",                       c("35550", "550")
)


# ---- 2. Helper functions ----------------------------------------------------

# Every source file is logged here and written to data/download_manifest.csv.
manifest <- tibble()
log_source <- function(dataset, url, status, note = NA) {
  manifest <<- bind_rows(manifest, tibble(
    dataset = dataset, source_url = url, status = status, note = note,
    retrieved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  ))
}

out_path <- function(name) file.path(DATA_DIR, paste0(name, ".csv"))

# TRUE if this dataset's CSV already exists and we are not forcing a refresh.
already_have <- function(name) {
  if (file.exists(out_path(name)) && !FORCE_REDOWNLOAD) {
    message("  - ", out_path(name), " already exists (skipping)")
    log_source(name, NA, "skipped_exists")
    return(TRUE)
  }
  FALSE
}

# Download one file to the temporary folder; returns the local path.
download_tmp <- function(url, file_name = basename(url)) {
  path <- file.path(TMP_DIR, file_name)
  message("  - downloading ", file_name)
  resp <- GET(url, write_disk(path, overwrite = TRUE), timeout(3600))
  stop_for_status(resp)
  path
}

# Ask the open.canada.ca CKAN API for the list of files in a dataset.
ckan_resources <- function(dataset_id) {
  resp <- GET(CKAN_API, query = list(id = dataset_id), timeout(120))
  stop_for_status(resp)
  parsed <- fromJSON(content(resp, as = "text", encoding = "UTF-8"))
  if (!isTRUE(parsed$success)) stop("CKAN API returned success = FALSE")

  res <- as_tibble(parsed$result$resources)
  # Resource names may come as plain text or as an en/fr pair.
  name_en <- if ("name_translated" %in% names(res)) res$name_translated$en else res$name
  res |>
    mutate(
      name_en = name_en,
      # 'language' is a list column, e.g. list("en") or list("en", "fr")
      lang    = map_chr(language, ~ paste(sort(unlist(.x)), collapse = ",")),
      created = as.POSIXct(created, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
    ) |>
    filter(!is.na(url), url != "")
}

# Read a Job Bank CSV whatever its encoding/delimiter. The postings files are
# UTF-16 and tab-separated (despite the .csv name); the wage files are not.
# Every column is read as text so files from different months stack cleanly.
read_job_bank_file <- function(path) {
  bom <- readBin(path, "raw", n = 2)
  if (identical(bom, as.raw(c(0xFF, 0xFE))) || identical(bom, as.raw(c(0xFE, 0xFF)))) {
    enc   <- if (bom[1] == as.raw(0xFF)) "UTF-16LE" else "UTF-16BE"
    con   <- file(path, encoding = enc)
    lines <- readLines(con, warn = FALSE)
    close(con)
    lines[1] <- sub("^﻿", "", lines[1])          # drop the byte-order mark
    delim <- if (str_count(lines[1], "\t") > str_count(lines[1], ",")) "\t" else ","
    return(read_delim(I(lines), delim = delim,
                      col_types = cols(.default = col_character())))
  }
  first <- readLines(path, n = 1, warn = FALSE)
  delim <- if (str_count(first, "\t") > str_count(first, ",")) "\t" else ","
  enc   <- if (validUTF8(first)) "UTF-8" else "latin1"
  read_delim(path, delim = delim, locale = locale(encoding = enc),
             col_types = cols(.default = col_character()))
}


# ---- 3. Job Bank postings -> data/job_bank_postings.csv --------------------

message("\n[1/6] Job Bank job postings")
if (!already_have("job_bank_postings")) {
  resources <- ckan_resources(JOB_BANK_IDS["postings"]) |>
    filter(lang == "en" | str_detect(basename(url), "-en[-.]"),
           !str_detect(basename(url), "-fr[-.]")) |>
    arrange(desc(created)) |>
    slice_head(n = N_POSTING_MONTHS)

  postings <- map2(resources$url, resources$name_en, function(u, nm) {
    df <- read_job_bank_file(download_tmp(u))
    log_source("job_bank_postings", u, "downloaded", paste(nrow(df), "rows"))
    df |> mutate(source_file = basename(u), source_resource = nm, .before = 1)
  }) |>
    bind_rows()

  write_csv(postings, out_path("job_bank_postings"))
  message("  - saved ", nrow(postings), " rows from ", nrow(resources), " monthly files")
}


# ---- 4. Job Bank wages -> data/job_bank_wages.csv ----------------------------

message("\n[2/6] Job Bank wages")
if (!already_have("job_bank_wages")) {
  resources <- ckan_resources(JOB_BANK_IDS["wages"]) |>
    mutate(wage_year = as.integer(str_extract(name_en, "\\d{4}"))) |>
    arrange(desc(wage_year)) |>
    slice_head(n = N_WAGE_YEARS)

  wages <- map2(resources$url, resources$wage_year, function(u, y) {
    df <- read_job_bank_file(download_tmp(u))
    log_source("job_bank_wages", u, "downloaded", paste(y, "-", nrow(df), "rows"))
    df |> mutate(wage_year = y, .before = 1)
  }) |>
    bind_rows()

  write_csv(wages, out_path("job_bank_wages"))
  message("  - saved ", nrow(wages), " rows for years ",
          paste(resources$wage_year, collapse = ", "))
}


# ---- 5. Job Bank outlooks -> data/job_bank_outlooks.csv -------------------

message("\n[3/6] Job Bank employment outlooks")
if (!already_have("job_bank_outlooks")) {
  # Latest English outlook file that uses NOC 2021 codes.
  latest <- ckan_resources(JOB_BANK_IDS["outlooks"]) |>
    filter(str_detect(name_en, "NOC 2021"),
           lang == "en" | str_detect(basename(url), "_en_")) |>
    mutate(start_year = as.integer(str_extract(name_en, "^\\d{4}"))) |>
    arrange(desc(start_year), desc(created)) |>
    slice_head(n = 1)

  xlsx <- download_tmp(latest$url)

  # The workbook may include notes sheets; keep the sheet with the most rows.
  sheets <- map(excel_sheets(xlsx), ~ read_excel(xlsx, sheet = .x, col_types = "text"))
  outlooks <- sheets[[which.max(map_int(sheets, nrow))]] |>
    mutate(outlook_period = str_extract(latest$name_en, "^\\d{4}-\\d{4}"), .before = 1)

  write_csv(outlooks, out_path("job_bank_outlooks"))
  log_source("job_bank_outlooks", latest$url, "downloaded",
             paste(latest$name_en, "-", nrow(outlooks), "rows"))
  message("  - saved ", nrow(outlooks), " rows (", latest$name_en, ")")
}


# ---- 6. Statistics Canada tables -> data/statcan_*.csv -------------------

# The WDS API returns JSON like
#   {"status":"SUCCESS","object":"https://www150.statcan.gc.ca/n1/tbl/csv/14100459-eng.zip"}
# We download that zip, take the data CSV out of it, and save it under our name.
# If the API is unavailable we use StatCan's documented direct-download address.
fetch_statcan_table <- function(name, pid) {
  if (already_have(name)) return(invisible(NULL))

  direct_url <- paste0("https://www150.statcan.gc.ca/n1/tbl/csv/", pid, "-eng.zip")
  zip_url <- tryCatch({
    info <- GET(paste0(STATCAN_WDS, "/", pid, "/en"), timeout(120)) |>
      content(as = "text", encoding = "UTF-8") |>
      fromJSON()
    if (identical(info$status, "SUCCESS")) info$object else direct_url
  }, error = function(e) direct_url)

  zip_path <- download_tmp(zip_url, paste0(pid, ".zip"))
  unzip(zip_path, files = paste0(pid, ".csv"), exdir = TMP_DIR)
  file.copy(file.path(TMP_DIR, paste0(pid, ".csv")), out_path(name), overwrite = TRUE)
  unlink(c(zip_path, file.path(TMP_DIR, paste0(pid, ".csv"))))

  log_source(name, zip_url, "downloaded",
             paste0(round(file.size(out_path(name)) / 1e6, 1), " MB"))
  message("  - saved ", out_path(name))
}

message("\n[4/6] Statistics Canada tables")
iwalk(STATCAN_TABLES, function(pid, name) {
  message(" ", name, " (", pid, ")")
  tryCatch(fetch_statcan_table(name, pid),
           error = function(e) {
             log_source(name, NA, "failed", conditionMessage(e))
             warning(name, " failed: ", conditionMessage(e))
           })
})


# ---- 7. CMHC Rental Market Survey -> data/cmhc_rental_market.csv ------------

message("\n[5/6] CMHC Rental Market Survey")

# Try each candidate CMA code for a city until one returns data.
get_cmhc_city <- function(series, city_key, city_name, cma_codes) {
  for (code in cma_codes) {
    result <- tryCatch(
      get_cmhc(survey = "Rms", series = series, dimension = "Bedroom Type",
               breakdown = "Historical Time Periods", geo_uid = code),
      error = function(e) NULL)
    if (!is.null(result) && nrow(result) > 0) {
      return(result |>
               mutate(series = series, city_key = city_key,
                      city_name = city_name, geo_uid_used = code, .before = 1))
    }
  }
  warning("CMHC ", series, ": no data for ", city_name)
  NULL
}

if (!already_have("cmhc_rental_market")) {
  cmhc_data <- map(c("Average Rent", "Vacancy Rate"), function(series) {
    message("  - ", series)
    pmap(CITIES, function(city_key, city_name, cma_codes) {
      get_cmhc_city(series, city_key, city_name, cma_codes)
    }) |>
      compact() |>
      bind_rows()
  }) |>
    bind_rows()

  write_csv(cmhc_data, out_path("cmhc_rental_market"))
  log_source("cmhc_rental_market", "cmhc::get_cmhc(survey = 'Rms')",
             if (nrow(cmhc_data) > 0) "downloaded" else "failed",
             paste(n_distinct(cmhc_data$city_key), "of", nrow(CITIES), "cities"))
  message("  - saved ", nrow(cmhc_data), " rows for ",
          n_distinct(cmhc_data$city_key), " cities")
}


# ---- 8. Manifest and summary --------------------------------------------------

message("\n[6/6] Writing manifest")
write_csv(manifest, file.path(DATA_DIR, "download_manifest.csv"))
unlink(TMP_DIR, recursive = TRUE)

message("\n========== FILES IN data/ ==========")
tibble(file = list.files(DATA_DIR)) |>
  mutate(size_mb = round(file.size(file.path(DATA_DIR, file)) / 1e6, 1)) |>
  print(n = Inf)

failed <- manifest |> filter(status == "failed")
if (nrow(failed) > 0) {
  message("\nSome downloads failed:")
  print(select(failed, dataset, note), n = Inf)
} else {
  message("\nAll sources downloaded. Next step: data cleaning.")
}
