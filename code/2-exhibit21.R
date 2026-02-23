# Meta --------------------------------------------------------------------

## Author:        Ian McCarthy
## Date Created:  2/21/2026
## Description:   Download Exhibit 21 (subsidiary lists) from 10-K filings
##                for healthcare entities, then parse into structured data.


# Paths -------------------------------------------------------------------

exhibit_dir <- "data/input/sec-edgar/exhibit21"
progress_file <- file.path(exhibit_dir, "progress.txt")
output_subs <- "data/output/edgar-subsidiaries.csv"
output_log  <- "data/output/edgar-exhibit21-log.csv"

dir.create(exhibit_dir, recursive = TRUE, showWarnings = FALSE)


# Load filers with 10-K filings ------------------------------------------

filers <- fread("data/output/edgar-healthcare-filers.csv")
filers <- filers[latest_10k_acc != ""]
message(sprintf("Found %d filers with 10-K filings.", nrow(filers)))


# Phase 1: Find and download Exhibit 21 documents ------------------------

ua <- "HealthcareAtlas research@emory.edu"

# Resume support: track completed CIKs
completed_ciks <- if (file.exists(progress_file)) {
  as.integer(readLines(progress_file, warn = FALSE))
} else {
  integer(0)
}

find_exhibit21_url <- function(cik, acc) {
  acc_nodash <- gsub("-", "", acc)
  index_url <- sprintf(
    "https://www.sec.gov/Archives/edgar/data/%d/%s/index.json",
    cik, acc_nodash
  )

  resp <- request(index_url) %>%
    req_headers(`User-Agent` = ua) %>%
    req_throttle(rate = 10) %>%
    req_retry(max_tries = 3) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()

  if (resp_status(resp) != 200) return(NULL)

  # EDGAR returns text/html content type for JSON — parse manually
  idx <- fromJSON(resp_body_string(resp))
  items <- idx$directory$item
  if (is.null(items)) return(NULL)

  filenames <- if (is.data.frame(items)) items$name else sapply(items, function(x) x$name)
  match_idx <- grep("(^|[^0-9])ex.?21([^0-9]|$)|exhibit.?21", filenames, ignore.case = TRUE)
  if (length(match_idx) == 0) return(NULL)

  # Prefer first match
  exhibit_name <- filenames[match_idx[1]]
  sprintf(
    "https://www.sec.gov/Archives/edgar/data/%d/%s/%s",
    cik, acc_nodash, exhibit_name
  )
}

download_exhibit21 <- function(cik, acc) {
  url <- find_exhibit21_url(cik, acc)
  if (is.null(url)) return(list(status = "no_exhibit", url = NA_character_))

  dest <- file.path(exhibit_dir, paste0(cik, ".htm"))

  resp <- request(url) %>%
    req_headers(`User-Agent` = ua) %>%
    req_throttle(rate = 10) %>%
    req_retry(max_tries = 3) %>%
    req_error(is_error = function(resp) FALSE) %>%
    req_perform()

  if (resp_status(resp) != 200) {
    return(list(status = "download_error", url = url))
  }

  writeBin(resp_body_raw(resp), dest)
  list(status = "downloaded", url = url)
}

# Download loop
n_todo <- sum(!(filers$cik %in% completed_ciks))
message(sprintf("Downloading Exhibit 21 files: %d remaining of %d total.",
                n_todo, nrow(filers)))

download_log <- list()

for (i in seq_len(nrow(filers))) {
  cik <- filers$cik[i]
  if (cik %in% completed_ciks) next

  acc <- filers$latest_10k_acc[i]
  result <- tryCatch(
    download_exhibit21(cik, acc),
    error = function(e) list(status = "download_error", url = NA_character_)
  )

  download_log[[as.character(cik)]] <- result

  # Record progress
  cat(cik, "\n", file = progress_file, append = TRUE)

  if (i %% 50 == 0) {
    message(sprintf("  %d / %d filers processed...", i, nrow(filers)))
  }
}

message("Download phase complete.")


# Phase 2: Parse downloaded Exhibit 21 files -----------------------------

parse_html_table <- function(filepath) {
  doc <- tryCatch(read_html(filepath), error = function(e) NULL)
  if (is.null(doc)) return(NULL)

  tables <- html_table(doc, fill = TRUE)
  if (length(tables) == 0) return(NULL)

  # Score tables by keyword matches and row count
  keywords <- c("subsidiary", "subsidiaries", "name", "state",
                 "jurisdiction", "incorporation", "organization")

  score_table <- function(tbl) {
    if (nrow(tbl) < 2) return(-1)
    header_text <- tolower(paste(names(tbl), collapse = " "))
    first_row <- tolower(paste(as.character(tbl[1, ]), collapse = " "))
    text <- paste(header_text, first_row)
    keyword_hits <- sum(sapply(keywords, function(k) grepl(k, text)))
    keyword_hits * 10 + min(nrow(tbl), 50)
  }

  scores <- sapply(tables, score_table)
  best_idx <- which.max(scores)

  if (scores[best_idx] <= 0) return(NULL)

  tbl <- tables[[best_idx]]

  # Sometimes first row is the real header
  first_row_text <- tolower(paste(as.character(tbl[1, ]), collapse = " "))
  if (any(sapply(keywords, function(k) grepl(k, first_row_text)))) {
    names(tbl) <- as.character(tbl[1, ])
    tbl <- tbl[-1, ]
  }

  tbl
}

standardize_columns <- function(tbl) {
  if (is.null(tbl) || nrow(tbl) == 0) return(NULL)

  cnames <- tolower(names(tbl))

  # Find name column
  name_col <- grep("subsidiar|name|entity|company", cnames)[1]
  if (is.na(name_col)) name_col <- 1

  # Find state/jurisdiction column by header
  state_col <- grep("state|jurisdiction|incorporat|organiz", cnames)[1]

  # If no header match, detect by content: look for columns with US state names
  if (is.na(state_col) && ncol(tbl) >= 2) {
    us_states_short <- c("Alabama", "Alaska", "Arizona", "Arkansas", "California",
      "Colorado", "Connecticut", "Delaware", "Florida", "Georgia",
      "Idaho", "Illinois", "Indiana", "Iowa", "Kansas", "Kentucky",
      "Louisiana", "Maine", "Maryland", "Massachusetts", "Michigan",
      "Minnesota", "Mississippi", "Missouri", "Montana", "Nebraska",
      "Nevada", "New Hampshire", "New Jersey", "New Mexico", "New York",
      "North Carolina", "North Dakota", "Ohio", "Oklahoma", "Oregon",
      "Pennsylvania", "Rhode Island", "South Carolina", "South Dakota",
      "Tennessee", "Texas", "Utah", "Vermont", "Virginia", "Washington",
      "West Virginia", "Wisconsin", "Wyoming")
    for (j in 2:ncol(tbl)) {
      if (j == name_col) next
      vals <- trimws(as.character(tbl[[j]]))
      vals <- vals[nchar(vals) > 0]
      if (length(vals) == 0) next
      match_rate <- mean(vals %in% us_states_short, na.rm = TRUE)
      if (match_rate > 0.3) { state_col <- j; break }
    }
  }

  # Final fallback
  if (is.na(state_col) && ncol(tbl) >= 2) state_col <- 2

  # Find ownership column
  own_col <- grep("own|percent|%|interest", cnames)[1]

  result <- data.table(
    subsidiary_name = as.character(tbl[[name_col]])
  )

  if (!is.na(state_col)) {
    result$state_inc <- as.character(tbl[[state_col]])
  } else {
    result$state_inc <- NA_character_
  }

  if (!is.na(own_col)) {
    result$ownership_pct <- as.character(tbl[[own_col]])
  } else {
    result$ownership_pct <- NA_character_
  }

  # Clean up: remove empty rows and header-like rows
  result <- result[subsidiary_name != "" & !is.na(subsidiary_name)]
  result <- result[!grepl("^\\s*$", subsidiary_name)]
  result <- result[!grepl("^name of|^subsidiary|^entity", subsidiary_name,
                          ignore.case = TRUE)]

  if (nrow(result) == 0) return(NULL)
  result
}

parse_paragraph_based <- function(filepath) {
  doc <- tryCatch(read_html(filepath), error = function(e) NULL)
  if (is.null(doc)) return(NULL)

  p_elements <- html_elements(doc, "p")
  if (length(p_elements) < 3) return(NULL)

  p_texts <- trimws(html_text(p_elements))
  p_styles <- html_attr(p_elements, "style")
  p_styles <- ifelse(is.na(p_styles), "", p_styles)
  p_aligns <- ifelse(grepl("text-align:\\s*center", p_styles, ignore.case = TRUE),
                     "center", "left")

  # Strategy A: "Incorporated/Incorporation State:" pattern (UHS-style)
  state_lines <- grep("Incorporat(ed|ion)\\s+State[;:]", p_texts)
  if (length(state_lines) >= 5) {
    rows <- list()
    current_name <- NA_character_
    for (i in seq_along(p_texts)) {
      txt <- p_texts[i]
      if (grepl("Incorporat(ed|ion)\\s+State[;:]", txt)) {
        state_val <- gsub(".*Incorporat(ed|ion)\\s+State[;:]\\s*", "", txt)
        state_val <- trimws(state_val)
        if (!is.na(current_name) && nchar(current_name) > 0) {
          rows[[length(rows) + 1]] <- data.table(
            subsidiary_name = current_name,
            state_inc = state_val,
            ownership_pct = NA_character_
          )
        }
        current_name <- NA_character_
      } else if (grepl("^Business Name:", txt)) {
        next
      } else if (grepl("^Exhibit\\s+\\d|^Subsidiar|^EX-21", txt, ignore.case = TRUE)) {
        next
      } else if (nchar(txt) > 1 && !grepl("^\\s*$", txt)) {
        current_name <- txt
      }
    }
    if (length(rows) >= 3) return(rbindlist(rows))
  }

  # Strategy B: State section headers (HCA-style)
  # Centered, uppercase lines are state headers; left-aligned lines are names
  us_states <- c("ALABAMA", "ALASKA", "ARIZONA", "ARKANSAS", "CALIFORNIA",
    "COLORADO", "CONNECTICUT", "DELAWARE", "FLORIDA", "GEORGIA", "HAWAII",
    "IDAHO", "ILLINOIS", "INDIANA", "IOWA", "KANSAS", "KENTUCKY", "LOUISIANA",
    "MAINE", "MARYLAND", "MASSACHUSETTS", "MICHIGAN", "MINNESOTA",
    "MISSISSIPPI", "MISSOURI", "MONTANA", "NEBRASKA", "NEVADA",
    "NEW HAMPSHIRE", "NEW JERSEY", "NEW MEXICO", "NEW YORK",
    "NORTH CAROLINA", "NORTH DAKOTA", "OHIO", "OKLAHOMA", "OREGON",
    "PENNSYLVANIA", "RHODE ISLAND", "SOUTH CAROLINA", "SOUTH DAKOTA",
    "TENNESSEE", "TEXAS", "UTAH", "VERMONT", "VIRGINIA", "WASHINGTON",
    "WEST VIRGINIA", "WISCONSIN", "WYOMING", "DISTRICT OF COLUMBIA",
    "PUERTO RICO", "UNITED KINGDOM", "CANADA", "ENGLAND")

  current_state <- NA_character_
  rows <- list()
  # Check if any centered lines match US state names
  centered_states <- sum(
    p_aligns == "center" & toupper(trimws(p_texts)) %in% us_states
  )

  if (centered_states >= 2) {
    for (i in seq_along(p_texts)) {
      txt <- trimws(p_texts[i])
      if (nchar(txt) == 0 || grepl("^\\s+$", txt)) next
      upper_txt <- toupper(txt)

      if (p_aligns[i] == "center" && upper_txt %in% us_states) {
        # Title case the state
        current_state <- str_to_title(txt)
      } else if (!is.na(current_state) && p_aligns[i] == "left" &&
                 nchar(txt) > 1 &&
                 !grepl("^Exhibit\\s+\\d|^Subsidiar|^EX-21|^All subsidiaries",
                        txt, ignore.case = TRUE)) {
        rows[[length(rows) + 1]] <- data.table(
          subsidiary_name = txt,
          state_inc = current_state,
          ownership_pct = NA_character_
        )
      }
    }
    if (length(rows) >= 3) return(rbindlist(rows))
  }

  NULL
}

parse_text_fallback <- function(filepath) {
  lines <- readLines(filepath, warn = FALSE)
  # Strip HTML tags
  lines <- gsub("<[^>]+>", " ", lines)
  lines <- gsub("&nbsp;", " ", lines, fixed = TRUE)
  lines <- gsub("&amp;", "&", lines, fixed = TRUE)
  lines <- trimws(lines)
  lines <- lines[nchar(lines) > 5]

  if (length(lines) < 3) return(NULL)

  # Try splitting on tabs or 3+ spaces
  parsed <- lapply(lines, function(l) {
    parts <- strsplit(l, "\t|\\s{3,}")[[1]]
    parts <- trimws(parts)
    parts <- parts[nchar(parts) > 0]
    parts
  })

  # Keep lines with 2-4 columns
  good <- parsed[sapply(parsed, length) %in% 2:4]
  if (length(good) < 3) return(NULL)

  ncols <- median(sapply(good, length))
  good <- good[sapply(good, length) == ncols]

  mat <- do.call(rbind, good)
  tbl <- as.data.table(mat)

  # First column is likely name, second is state
  result <- data.table(
    subsidiary_name = as.character(tbl[[1]]),
    state_inc = if (ncol(tbl) >= 2) as.character(tbl[[2]]) else NA_character_,
    ownership_pct = if (ncol(tbl) >= 3) as.character(tbl[[3]]) else NA_character_
  )

  result <- result[subsidiary_name != "" & !is.na(subsidiary_name)]
  result <- result[!grepl("^\\s*$", subsidiary_name)]

  if (nrow(result) == 0) return(NULL)
  result
}

parse_exhibit21 <- function(filepath) {
  err_msgs <- character(0)

  # Try HTML table first
  result <- tryCatch({
    tbl <- parse_html_table(filepath)
    standardize_columns(tbl)
  }, error = function(e) { err_msgs <<- c(err_msgs, paste0("html_table: ", conditionMessage(e))); NULL })

  if (!is.null(result)) return(list(data = result, method = "html_table"))

  # Try paragraph-based parsing (UHS-style or HCA-style)
  result <- tryCatch(
    parse_paragraph_based(filepath),
    error = function(e) { err_msgs <<- c(err_msgs, paste0("paragraph: ", conditionMessage(e))); NULL }
  )
  if (!is.null(result)) return(list(data = result, method = "paragraph"))

  # Text fallback
  result <- tryCatch(
    parse_text_fallback(filepath),
    error = function(e) { err_msgs <<- c(err_msgs, paste0("text_fallback: ", conditionMessage(e))); NULL }
  )
  if (!is.null(result)) return(list(data = result, method = "text_fallback"))

  list(data = NULL, errors = err_msgs)
}

# Parse all downloaded exhibits
exhibit_files <- list.files(exhibit_dir, pattern = "^\\d+\\.htm$", full.names = TRUE)
message(sprintf("Parsing %d downloaded Exhibit 21 files...", length(exhibit_files)))

all_subs <- list()
log_rows <- list()

for (i in seq_len(nrow(filers))) {
  cik <- filers$cik[i]
  nm  <- filers$name[i]
  acc <- filers$latest_10k_acc[i]
  ein <- filers$ein[i]
  dt  <- filers$latest_10k_date[i]

  filepath <- file.path(exhibit_dir, paste0(cik, ".htm"))

  # Check download status
  dl_info <- download_log[[as.character(cik)]]
  dl_url <- if (!is.null(dl_info)) dl_info$url else NA_character_

  if (!file.exists(filepath)) {
    dl_status <- if (!is.null(dl_info)) dl_info$status else "no_exhibit"
    log_rows[[i]] <- data.table(
      cik = cik, name = nm, accession = acc, exhibit_url = dl_url,
      n_subsidiaries = 0L, parse_status = dl_status, error_msg = NA_character_
    )
    next
  }

  parsed <- tryCatch(
    parse_exhibit21(filepath),
    error = function(e) {
      list(data = NULL, method = NA_character_, error = conditionMessage(e))
    }
  )

  if (is.null(parsed) || is.null(parsed$data)) {
    err_msg <- if (!is.null(parsed$errors) && length(parsed$errors) > 0) {
      paste(parsed$errors, collapse = "; ")
    } else if (!is.null(parsed$error)) {
      parsed$error
    } else {
      NA_character_
    }
    log_rows[[i]] <- data.table(
      cik = cik, name = nm, accession = acc, exhibit_url = dl_url,
      n_subsidiaries = 0L, parse_status = "no_table_found", error_msg = err_msg
    )
    next
  }

  subs <- parsed$data
  subs$parent_cik  <- cik
  subs$parent_name <- nm
  subs$parent_ein  <- ein
  subs$source_acc  <- acc
  subs$source_date <- dt

  all_subs[[i]] <- subs

  log_rows[[i]] <- data.table(
    cik = cik, name = nm, accession = acc, exhibit_url = dl_url,
    n_subsidiaries = nrow(subs), parse_status = "success", error_msg = NA_character_
  )
}


# Phase 3: Assemble and save output ---------------------------------------

subs_dt <- rbindlist(all_subs, fill = TRUE)

# Reorder columns
if (nrow(subs_dt) > 0) {
  setcolorder(subs_dt, c("parent_cik", "parent_name", "parent_ein",
                          "subsidiary_name", "state_inc", "ownership_pct",
                          "source_acc", "source_date"))
}

log_dt <- rbindlist(log_rows, fill = TRUE)

fwrite(subs_dt, output_subs)
fwrite(log_dt, output_log)

message(sprintf("Parsed %d subsidiaries from %d filers.",
                nrow(subs_dt), sum(log_dt$parse_status == "success")))
message(sprintf("Log: %d success, %d no_exhibit, %d no_table_found, %d errors.",
                sum(log_dt$parse_status == "success"),
                sum(log_dt$parse_status == "no_exhibit"),
                sum(log_dt$parse_status == "no_table_found"),
                sum(log_dt$parse_status %in% c("parse_error", "download_error"))))
message(sprintf("Output saved to %s and %s", output_subs, output_log))
