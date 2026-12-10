# ──────────────────────────────────────────────────────────
# 08_patch_sbu_dates.R — Patch SBU dates into coded data
#
# After running sbu_date_fetch_console.js in the browser,
# place sbu_dates.json in data/ and run this script to
# update the coded CSVs with the extracted dates.
#
# Usage:
#   source("R/08_patch_sbu_dates.R")
#   patch_sbu_dates()
# ──────────────────────────────────────────────────────────

library(jsonlite)
library(dplyr)

if (!exists("doc_id")) {
  doc_id <- function(url) {
    if (!requireNamespace("digest", quietly = TRUE)) install.packages("digest")
    substr(digest::digest(url, algo = "md5"), 1, 12)
  }
}

# ── Juncture assignment (from 01_config.R) ───────────────
assign_juncture <- function(date_str) {
  if (is.na(date_str) || date_str == "" || date_str == "unknown") return(NA_character_)
  d <- as.Date(date_str, format = "%Y-%m-%d")
  if (is.na(d)) return(NA_character_)
  if (d >= "2018-01-01" & d <= "2019-05-19") return("J1_autocephaly_2018-19")
  if (d >= "2019-05-20" & d <= "2022-02-23") return("interstitial_2019-2022")
  if (d >= "2022-02-24" & d <= "2023-12-31") return("J2_invasion_2022")
  if (d >= "2024-01-01" & d <= "2024-12-31") return("J3_law_2024")
  if (d >= "2025-01-01" & d <= "2025-12-31") return("J4_enforcement_2025")
  return(NA_character_)
}

patch_sbu_dates <- function(
    dates_json  = file.path("data", "sbu_dates.json"),
    coded_csv   = file.path("output", "llm_coded_full.csv"),
    sec_csv     = file.path("output", "llm_coded_securitising.csv"),
    backup      = TRUE
) {
  stopifnot(file.exists(dates_json))
  stopifnot(file.exists(coded_csv))

  # Load date mappings
  data <- fromJSON(dates_json)
  dates_df <- data$dates
  cat(sprintf("Loaded %d date entries from %s\n", nrow(dates_df), dates_json))

  # Build URL -> date + doc_id lookup
  dates_df$doc_id <- sapply(dates_df$url, doc_id)
  has_date <- dates_df[dates_df$date != "" & !is.na(dates_df$date), ]
  cat(sprintf("  With dates: %d\n", nrow(has_date)))
  cat(sprintf("  Without dates: %d\n", nrow(dates_df) - nrow(has_date)))

  if (nrow(has_date) == 0) {
    cat("\nNo dates found — nothing to patch.\n")
    cat("Check the console output from sbu_date_fetch_console.js\n")
    return(invisible(NULL))
  }

  # Show method breakdown
  cat("\nExtraction methods:\n")
  print(table(has_date$method))

  # Year distribution
  has_date$year <- substr(has_date$date, 1, 4)
  cat("\nYear distribution:\n")
  print(table(has_date$year))

  # Build lookup
  date_lookup <- setNames(has_date$date, has_date$doc_id)

  # ── Patch llm_coded_full.csv ──
  cat(sprintf("\nPatching %s...\n", coded_csv))

  if (backup) {
    backup_path <- sub("\\.csv$", "_pre_sbu_dates.csv", coded_csv)
    file.copy(coded_csv, backup_path)
    cat(sprintf("  Backup saved to %s\n", backup_path))
  }

  coded <- read.csv(coded_csv, stringsAsFactors = FALSE)
  sbu_rows <- coded$doc_content_type == "sbu_press_release"
  n_sbu <- sum(sbu_rows)
  cat(sprintf("  SBU rows: %d\n", n_sbu))

  # Count before
  had_date_before <- sum(sbu_rows & !is.na(coded$doc_date) & coded$doc_date != "NA" & coded$doc_date != "")

  # Apply dates
  patched <- 0
  for (i in which(sbu_rows)) {
    did <- coded$doc_id[i]
    if (did %in% names(date_lookup)) {
      new_date <- date_lookup[[did]]
      coded$doc_date[i] <- new_date
      coded$juncture[i] <- assign_juncture(new_date)
      coded$year[i] <- as.integer(substr(new_date, 1, 4))
      patched <- patched + 1
    }
  }

  cat(sprintf("  Had dates before: %d\n", had_date_before))
  cat(sprintf("  Patched with new dates: %d\n", patched))
  cat(sprintf("  Still missing: %d\n", n_sbu - patched - had_date_before))

  write.csv(coded, coded_csv, row.names = FALSE)
  cat(sprintf("  Written: %s\n", coded_csv))

  # ── Patch llm_coded_securitising.csv ──
  if (file.exists(sec_csv)) {
    cat(sprintf("\nPatching %s...\n", sec_csv))

    if (backup) {
      backup_path2 <- sub("\\.csv$", "_pre_sbu_dates.csv", sec_csv)
      file.copy(sec_csv, backup_path2)
    }

    sec <- read.csv(sec_csv, stringsAsFactors = FALSE)
    sbu_sec <- sec$doc_content_type == "sbu_press_release"
    patched_sec <- 0

    for (i in which(sbu_sec)) {
      did <- sec$doc_id[i]
      if (did %in% names(date_lookup)) {
        sec$doc_date[i] <- date_lookup[[did]]
        sec$juncture[i] <- assign_juncture(date_lookup[[did]])
        sec$year[i] <- as.integer(substr(date_lookup[[did]], 1, 4))
        patched_sec <- patched_sec + 1
      }
    }

    write.csv(sec, sec_csv, row.names = FALSE)
    cat(sprintf("  Patched %d securitising SBU rows\n", patched_sec))
  }

  # ── Drop out-of-scope articles (outside 2018-2025) ──
  out_of_scope <- !is.na(coded$year) & coded$year != "" &
                  (as.integer(coded$year) < 2018 | as.integer(coded$year) > 2025)
  n_dropped <- sum(out_of_scope, na.rm = TRUE)
  if (n_dropped > 0) {
    dropped_years <- table(coded$year[out_of_scope])
    cat(sprintf("\n  Dropping %d rows outside analysis window (2018-2025):\n", n_dropped))
    print(dropped_years)
    coded <- coded[!out_of_scope, ]
    write.csv(coded, coded_csv, row.names = FALSE)
    cat(sprintf("  Rewritten: %s\n", coded_csv))
  }

  if (file.exists(sec_csv)) {
    sec <- read.csv(sec_csv, stringsAsFactors = FALSE)
    out_sec <- !is.na(sec$year) & sec$year != "" &
               (as.integer(sec$year) < 2018 | as.integer(sec$year) > 2025)
    n_dropped_sec <- sum(out_sec, na.rm = TRUE)
    if (n_dropped_sec > 0) {
      cat(sprintf("  Dropping %d out-of-scope rows from securitising CSV\n", n_dropped_sec))
      sec <- sec[!out_sec, ]
      write.csv(sec, sec_csv, row.names = FALSE)
    }
  }

  # ── Summary ──
  cat(sprintf("\n%s\nSBU DATE PATCHING COMPLETE\n%s\n", strrep("=", 50), strrep("=", 50)))

  sbu_patched <- coded[coded$doc_content_type == "sbu_press_release", ]
  cat(sprintf("SBU articles retained: %d (of %d original)\n", nrow(sbu_patched), n_sbu))
  if (n_dropped > 0) cat(sprintf("Dropped (outside 2018-2025): %d\n", n_dropped))

  cat("\nSBU juncture distribution after patching:\n")
  print(table(sbu_patched$juncture, useNA = "always"))

  cat("\nSBU year distribution after patching:\n")
  print(table(sbu_patched$year, useNA = "always"))

  invisible(list(
    n_patched = patched,
    n_total = n_sbu,
    n_dropped = n_dropped,
    date_lookup = date_lookup
  ))
}
