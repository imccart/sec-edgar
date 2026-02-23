# Meta --------------------------------------------------------------------

## Author:        Ian McCarthy
## Date Created:  2/20/2026
## Description:   Download EDGAR bulk submissions, filter to healthcare SIC codes
##                (8000-8099), and extract entity-level metadata.


# Paths -------------------------------------------------------------------

raw_dir     <- "data/input/sec-edgar"
zip_file    <- file.path(raw_dir, "submissions.zip")
extract_dir <- file.path(raw_dir, "submissions")
output_file <- "data/output/edgar-healthcare-filers.csv"


# Download ----------------------------------------------------------------

if (!file.exists(zip_file)) {
  message("Downloading EDGAR bulk submissions (~1.4 GB)...")
  resp <- request("https://www.sec.gov/Archives/edgar/daily-index/bulkdata/submissions.zip") %>%
    req_headers(`User-Agent` = "HealthcareAtlas research@emory.edu") %>%
    req_timeout(1200) %>%
    req_perform(path = zip_file)
  message("Download complete.")
} else {
  message("submissions.zip already exists, skipping download.")
}


# Unzip -------------------------------------------------------------------

if (!dir.exists(extract_dir)) {
  message("Extracting submissions.zip (this may take several minutes)...")
  dir.create(extract_dir, recursive = TRUE)
  unzip(zip_file, exdir = extract_dir)
  message("Extraction complete.")
} else {
  message("Submissions already extracted, skipping.")
}


# Target CIKs: major healthcare systems that may file under non-healthcare SICs
target_ciks <- c(
  860730,   # HCA Healthcare
  70318,    # Tenet Healthcare (THC)
  352915,   # Universal Health Services (UHS)
  785161,   # Encompass Health (EHC)
  1108109,  # Community Health Systems (CYH)
  1520697,  # Acadia Healthcare (ACHC)
  1638833,  # Surgery Partners (SGRY)
  1320414,  # Select Medical Holdings (SEM)
  1756655,  # Ardent Health Partners (ARDT)
  1301611   # Quorum Health / Legacy LifePoint (QHC)
)


# Filter to healthcare SIC codes -----------------------------------------

healthcare_sic <- sprintf("%04d", 8000:8099)

json_files <- list.files(extract_dir, pattern = "^CIK\\d+\\.json$", full.names = TRUE)
n_files <- length(json_files)
message(sprintf("Scanning %s entity files for healthcare SIC codes + holding companies...",
                format(n_files, big.mark = ",")))

extract_entity <- function(filepath) {
  j <- fromJSON(filepath)

  tenk_idx <- which(j$filings$recent$form == "10-K")
  if (length(tenk_idx) > 0) {
    latest_10k_acc  <- j$filings$recent$accessionNumber[tenk_idx[1]]
    latest_10k_date <- j$filings$recent$filingDate[tenk_idx[1]]
  } else {
    latest_10k_acc  <- NA_character_
    latest_10k_date <- NA_character_
  }

  former_names <- if (is.data.frame(j$formerNames) && nrow(j$formerNames) > 0) {
    paste(j$formerNames$name, collapse = "; ")
  } else {
    NA_character_
  }

  data.table(
    cik              = j$cik %||% NA_character_,
    ein              = j$ein %||% NA_character_,
    name             = j$name %||% NA_character_,
    sic              = j$sic %||% NA_character_,
    sic_description  = j$sicDescription %||% NA_character_,
    entity_type      = j$entityType %||% NA_character_,
    category         = j$category %||% NA_character_,
    tickers          = paste(j$tickers %||% character(0), collapse = "; "),
    exchanges        = paste(j$exchanges %||% character(0), collapse = "; "),
    state_inc        = j$stateOfIncorporation %||% NA_character_,
    state            = j$addresses$business$stateOrCountry %||% NA_character_,
    city             = j$addresses$business$city %||% NA_character_,
    fiscal_year_end  = j$fiscalYearEnd %||% NA_character_,
    phone            = j$phone %||% NA_character_,
    former_names     = former_names,
    n_10k            = length(tenk_idx),
    latest_10k_acc   = latest_10k_acc,
    latest_10k_date  = latest_10k_date
  )
}

holding_sic <- "6719"
hc_keywords <- "healthcare|hospital|health\\s+system|medical|physician|nursing"

extract_if_healthcare <- function(filepath) {
  header <- readLines(filepath, n = 25, warn = FALSE)
  sic_line <- grep('"sic"\\s*:\\s*"', header, value = TRUE)
  if (length(sic_line) == 0) return(NULL)

  sic_val <- gsub('.*"sic"\\s*:\\s*"(\\d+)".*', '\\1', sic_line[1])

  # Pass: healthcare SIC codes (8000-8099)
  if (sic_val %in% healthcare_sic) return(extract_entity(filepath))

  # Pass: SIC 6719 (holding companies) with healthcare keywords in entity name
  if (sic_val == holding_sic) {
    name_line <- grep('"name"\\s*:\\s*"', header, value = TRUE)
    if (length(name_line) > 0) {
      entity_name <- gsub('.*"name"\\s*:\\s*"([^"]*)".*', '\\1', name_line[1])
      if (grepl(hc_keywords, entity_name, ignore.case = TRUE)) {
        return(extract_entity(filepath))
      }
    }
  }

  NULL
}

results <- rbindlist(
  lapply(seq_len(n_files), function(i) {
    if (i %% 100000 == 0) {
      message(sprintf("  %s / %s files...",
                      format(i, big.mark = ","), format(n_files, big.mark = ",")))
    }
    tryCatch(extract_if_healthcare(json_files[i]), error = function(e) NULL)
  }),
  fill = TRUE
)

message(sprintf("Found %d healthcare entities (SIC 8000-8099 + SIC 6719 keyword matches).",
                nrow(results)))
captured_ciks <- results$cik


# Pass 2: Target CIKs not already captured --------------------------------

missing_targets <- setdiff(target_ciks, as.integer(captured_ciks))
if (length(missing_targets) > 0) {
  message(sprintf("Checking %d target CIKs not captured by SIC filter...",
                  length(missing_targets)))

  target_results <- rbindlist(
    lapply(missing_targets, function(cik_int) {
      filepath <- file.path(extract_dir, sprintf("CIK%010d.json", cik_int))
      if (!file.exists(filepath)) return(NULL)
      tryCatch(extract_entity(filepath), error = function(e) NULL)
    }),
    fill = TRUE
  )

  if (nrow(target_results) > 0) {
    message(sprintf("  Added %d entities from target CIK list.", nrow(target_results)))
    results <- rbind(results, target_results, fill = TRUE)
    captured_ciks <- results$cik
  }
}


# Deduplicate by CIK -----------------------------------------------------

results <- unique(results, by = "cik")
message(sprintf("Total: %d unique healthcare-related entities.", nrow(results)))


# Save output -------------------------------------------------------------

fwrite(results, output_file)
message(sprintf("Output saved to %s", output_file))
