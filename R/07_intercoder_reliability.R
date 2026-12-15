# ──────────────────────────────────────────────────────────
# 07_intercoder_reliability.R — Cohen's Kappa validation
#
# Draws a stratified sample from the LLM-coded data,
# exports a blind coding sheet for manual coding, then
# computes Cohen's Kappa for agreement between the LLM
# and the human coder.
#
# Usage:
#   source("R/07_intercoder_reliability.R")
#
#   # Step 1: Generate the blind coding sheet
#   draw_validation_sample()
#
#   # Step 2: Open output/validation_sample.csv, fill in
#   #         the manual_* columns, save as
#   #         output/validation_coded.csv
#
#   # Step 3: Compute agreement
#   compute_kappa()
# ──────────────────────────────────────────────────────────

library(dplyr)
library(tidyr)

if (!requireNamespace("irr", quietly = TRUE)) install.packages("irr")
library(irr)

# Write CSV with a UTF-8 BOM so Excel opens Cyrillic correctly
write_csv_bom <- function(df, path) {
  con <- file(path, open = "wb")
  writeBin(charToRaw("\xef\xbb\xbf"), con)
  write.csv(df, con, row.names = FALSE, fileEncoding = "UTF-8")
  close(con)
}

# ── Step 1: Draw stratified validation sample ────────────

draw_validation_sample <- function(
    coded_path = file.path("output", "llm_coded_full.csv"),
    output_path = file.path("output", "validation_sample.csv"),
    n_per_stratum = 6,
    seed = 42
) {
  coded <- read.csv(coded_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  cat(sprintf("Loaded %d coded passages\n", nrow(coded)))

  # Assign source labels for stratification
  coded$source_label <- case_when(
    coded$doc_content_type == "speech"              ~ "Zelensky",
    coded$doc_content_type == "poroshenko_speech"    ~ "Poroshenko",
    coded$doc_content_type == "rada_stenogram"       ~ "Rada",
    coded$doc_content_type == "sbu_press_release"    ~ "SBU",
    coded$doc_content_type == "dess_statement"       ~ "DESS",
    TRUE                                            ~ "Other"
  )

  coded$sec_label <- ifelse(
    tolower(coded$is_securitising) == "true", "securitising", "not_securitising"
  )

  # Show strata sizes
  strata <- coded %>%
    count(source_label, sec_label) %>%
    arrange(source_label, sec_label)

  cat("\nStrata sizes:\n")
  print(as.data.frame(strata), row.names = FALSE)

  # Draw stratified sample — shuffle within groups then take up to n_per_stratum
  set.seed(seed)
  sample_df <- coded %>%
    group_by(source_label, sec_label) %>%
    slice(sample(dplyr::row_number())) %>%
    slice_head(n = n_per_stratum) %>%
    ungroup()

  cat(sprintf("\nSampled %d passages (%d per stratum where available)\n",
              nrow(sample_df), n_per_stratum))

  # Shuffle so the coder doesn't see them grouped by source/classification
  sample_df <- sample_df[sample(nrow(sample_df)), ]
  sample_df$sample_id <- seq_len(nrow(sample_df))

  # Build the coding sheet:
  # - Visible: sample_id, source, date, title, passage (+ context)
  # - Hidden (for later comparison): LLM codes stored separately
  # - Blank manual columns for the human coder to fill in
  coding_sheet <- sample_df %>%
    select(
      sample_id,
      doc_id,
      source_label,
      doc_date,
      doc_title,
      doc_url,
      passage,
      # Blank columns for manual coding
    ) %>%
    mutate(
      manual_is_securitising     = NA_character_,
      manual_securitisation_type = NA_character_,
      manual_referent_object     = NA_character_,
      manual_threat_actor        = NA_character_,
      manual_extraordinary_measure = NA_character_,
      manual_confidence          = NA_integer_,
      manual_notes               = NA_character_
    )

  write_csv_bom(coding_sheet, output_path)
  cat(sprintf("Blind coding sheet saved to: %s\n", output_path))

  # Save the LLM codes separately (don't look at this until after coding!)
  llm_key <- sample_df %>%
    select(
      sample_id,
      doc_id,
      llm_is_securitising     = is_securitising,
      llm_securitisation_type = securitisation_type,
      llm_referent_object     = referent_object,
      llm_threat_actor        = threat_actor,
      llm_extraordinary_measure = extraordinary_measure,
      llm_confidence          = confidence,
      llm_coder_notes         = coder_notes
    )

  key_path <- file.path("output", "validation_llm_key.csv")
  write_csv_bom(llm_key, key_path)
  cat(sprintf("LLM answer key saved to: %s (do not open until manual coding is complete)\n", key_path))

  cat(sprintf("\n%s\nNEXT STEPS\n%s\n", strrep("=", 50), strrep("=", 50)))
  cat("1. Open output/validation_sample.csv\n")
  cat("2. For each row, read the passage and code:\n")
  cat("   - manual_is_securitising: TRUE or FALSE\n")
  cat("   - manual_securitisation_type: material / ontological / both / neither\n")
  cat("   - manual_referent_object: state / nation / identity / faith / other\n")
  cat("   - manual_threat_actor: UOC-MP / Russia / internal / other / none\n")
  cat("   - manual_extraordinary_measure: criminal_enforcement / citizenship_revocation /\n")
  cat("     legislative_action / autocephaly_initiative / ban / sanction / dissolution / none\n")
  cat("   - manual_confidence: 1 (uncertain), 2 (fairly confident), 3 (clear)\n")
  cat("   - manual_notes: any observations\n")
  cat("3. Save the completed sheet as output/validation_coded.csv\n")
  cat("4. Run: compute_kappa()\n")
  cat(strrep("=", 50), "\n")

  invisible(sample_df)
}


# ── Step 1b: Supplement validation sample with new source ──

supplement_validation_sample <- function(
    source_type = "dess_statement",
    coded_path = file.path("output", "llm_coded_full.csv"),
    sample_path = file.path("output", "validation_sample.csv"),
    key_path = file.path("output", "validation_llm_key.csv"),
    n_per_stratum = 6,
    seed = 99
) {
  coded <- read.csv(coded_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  existing_sample <- read.csv(sample_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  existing_key <- read.csv(key_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")

  max_id <- max(existing_sample$sample_id, existing_key$sample_id, na.rm = TRUE)
  cat(sprintf("Existing sample has %d passages (max sample_id = %d)\n",
              nrow(existing_sample), max_id))

  # Filter to the new source only
  new_source <- coded %>% filter(doc_content_type == source_type)
  cat(sprintf("Found %d passages from %s\n", nrow(new_source), source_type))

  new_source$source_label <- case_when(
    new_source$doc_content_type == "speech"              ~ "Zelensky",
    new_source$doc_content_type == "poroshenko_speech"    ~ "Poroshenko",
    new_source$doc_content_type == "rada_stenogram"       ~ "Rada",
    new_source$doc_content_type == "sbu_press_release"    ~ "SBU",
    new_source$doc_content_type == "dess_statement"       ~ "DESS",
    TRUE                                                 ~ "Other"
  )

  new_source$sec_label <- ifelse(
    tolower(new_source$is_securitising) == "true", "securitising", "not_securitising"
  )

  strata <- new_source %>% count(source_label, sec_label)
  cat("\nNew source strata:\n")
  print(as.data.frame(strata), row.names = FALSE)

  set.seed(seed)
  supplement <- new_source %>%
    group_by(source_label, sec_label) %>%
    slice(sample(dplyr::row_number())) %>%
    slice_head(n = n_per_stratum) %>%
    ungroup()

  supplement <- supplement[sample(nrow(supplement)), ]
  supplement$sample_id <- seq(max_id + 1, max_id + nrow(supplement))

  cat(sprintf("\nSupplementary sample: %d passages\n", nrow(supplement)))

  # Build coding sheet (same format as original)
  new_coding <- supplement %>%
    select(sample_id, doc_id, source_label, doc_date, doc_title, doc_url, passage) %>%
    mutate(
      manual_is_securitising     = NA_character_,
      manual_securitisation_type = NA_character_,
      manual_referent_object     = NA_character_,
      manual_threat_actor        = NA_character_,
      manual_extraordinary_measure = NA_character_,
      manual_confidence          = NA_integer_,
      manual_notes               = NA_character_
    )

  new_key <- supplement %>%
    select(
      sample_id, doc_id,
      llm_is_securitising     = is_securitising,
      llm_securitisation_type = securitisation_type,
      llm_referent_object     = referent_object,
      llm_threat_actor        = threat_actor,
      llm_extraordinary_measure = extraordinary_measure,
      llm_confidence          = confidence,
      llm_coder_notes         = coder_notes
    )

  # Append to existing files
  combined_sample <- bind_rows(existing_sample, new_coding)
  combined_key <- bind_rows(existing_key, new_key)

  write_csv_bom(combined_sample, sample_path)
  write_csv_bom(combined_key, key_path)

  cat(sprintf("Updated %s: now %d passages total\n", sample_path, nrow(combined_sample)))
  cat(sprintf("Updated %s: now %d passages total\n", key_path, nrow(combined_key)))
  cat("\nCode the new passages in validation_sample.csv, then re-run compute_kappa()\n")

  invisible(supplement)
}


# ── Step 2: Compute Cohen's Kappa ────────────────────────

compute_kappa <- function(
    coded_path = file.path("output", "validation_coded.csv"),
    key_path   = file.path("output", "validation_llm_key.csv"),
    report_path = file.path("output", "kappa_report.txt")
) {
  manual <- read.csv(coded_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  llm    <- read.csv(key_path,   stringsAsFactors = FALSE, fileEncoding = "UTF-8")

  # Merge on sample_id
  merged <- inner_join(manual, llm, by = "sample_id", suffix = c("", ".llm"))

  cat(sprintf("Matched %d passages for comparison\n", nrow(merged)))

  # Exclude passages where manual coding is NA (source text unavailable)
  manual_na <- is.na(merged$manual_is_securitising) |
               trimws(merged$manual_is_securitising) == "" |
               tolower(trimws(merged$manual_is_securitising)) == "na"
  n_excluded <- sum(manual_na)
  n_total_sample <- nrow(merged)

  if (n_excluded > 0) {
    cat(sprintf("Excluded %d passages (source text unavailable for manual validation)\n",
                n_excluded))
    merged <- merged[!manual_na, ]
    cat(sprintf("Remaining for analysis: %d passages\n", nrow(merged)))
  }

  # Normalise boolean columns — accept TRUE/true/yes/1
  parse_bool <- function(x) tolower(trimws(x)) %in% c("true", "yes", "1", "y")
  merged$manual_sec <- parse_bool(merged$manual_is_securitising)
  merged$llm_sec    <- parse_bool(merged$llm_is_securitising)

  # ── Open report file ──
  sink(report_path, split = TRUE)

  cat(strrep("=", 60), "\n")
  cat("INTER-CODER RELIABILITY REPORT\n")
  cat(sprintf("Date: %s\n", Sys.Date()))
  cat(sprintf("Sample drawn: %d passages\n", n_total_sample))
  if (n_excluded > 0) {
    cat(sprintf("Excluded (source unavailable): %d passages\n", n_excluded))
  }
  cat(sprintf("Analysed: %d passages\n", nrow(merged)))
  cat(strrep("=", 60), "\n\n")

  # ── 1. Binary: is_securitising ──
  cat(strrep("-", 60), "\n")
  cat("1. IS_SECURITISING (binary: TRUE / FALSE)\n")
  cat(strrep("-", 60), "\n\n")

  conf_matrix <- table(
    Human = merged$manual_sec,
    LLM   = merged$llm_sec
  )
  cat("Confusion matrix:\n")
  print(conf_matrix)
  cat("\n")

  k1 <- kappa2(data.frame(merged$manual_sec, merged$llm_sec))
  cat(sprintf("Cohen's Kappa:  %.3f\n", k1$value))
  cat(sprintf("z-statistic:    %.3f\n", k1$statistic))
  cat(sprintf("p-value:        %.4f\n", k1$p.value))

  # Raw agreement
  agree <- sum(merged$manual_sec == merged$llm_sec, na.rm = TRUE) / nrow(merged)
  cat(sprintf("Raw agreement:  %.1f%%\n", agree * 100))

  # Interpretation
  kval <- k1$value
  interp <- case_when(
    kval >= 0.81 ~ "almost perfect",
    kval >= 0.61 ~ "substantial",
    kval >= 0.41 ~ "moderate",
    kval >= 0.21 ~ "fair",
    TRUE         ~ "poor"
  )
  cat(sprintf("Interpretation: %s (Landis & Koch 1977)\n\n", interp))

  # Disagreement analysis
  disagree <- merged %>% filter(manual_sec != llm_sec)
  if (nrow(disagree) > 0) {
    cat(sprintf("Disagreements: %d passages\n", nrow(disagree)))

    fp <- sum(!disagree$manual_sec & disagree$llm_sec)
    fn <- sum(disagree$manual_sec & !disagree$llm_sec)
    cat(sprintf("  LLM false positives (LLM=TRUE, Human=FALSE): %d\n", fp))
    cat(sprintf("  LLM false negatives (LLM=FALSE, Human=TRUE): %d\n", fn))

    cat("\nDisagreed passages:\n")
    for (i in seq_len(nrow(disagree))) {
      row <- disagree[i, ]
      cat(sprintf("  #%d [%s] LLM=%s, Human=%s\n    %s\n\n",
                  row$sample_id, row$source_label,
                  row$llm_sec, row$manual_sec,
                  substr(row$passage, 1, 120)))
    }
  }

  # ── 2. Securitisation type (among agreed securitising) ──
  both_sec <- merged %>% filter(manual_sec & llm_sec)

  if (nrow(both_sec) >= 5) {
    cat(strrep("-", 60), "\n")
    cat("2. SECURITISATION_TYPE (among agreed securitising passages)\n")
    cat(strrep("-", 60), "\n\n")

    both_sec$manual_type <- tolower(trimws(both_sec$manual_securitisation_type))
    both_sec$llm_type    <- tolower(trimws(both_sec$llm_securitisation_type))

    cat("Cross-tabulation:\n")
    print(table(Human = both_sec$manual_type, LLM = both_sec$llm_type))
    cat("\n")

    # Only compute Kappa if there's variation
    if (length(unique(c(both_sec$manual_type, both_sec$llm_type))) > 1) {
      k2 <- kappa2(data.frame(both_sec$manual_type, both_sec$llm_type))
      cat(sprintf("Cohen's Kappa:  %.3f\n", k2$value))
      cat(sprintf("p-value:        %.4f\n", k2$p.value))
      agree2 <- sum(both_sec$manual_type == both_sec$llm_type, na.rm = TRUE) / nrow(both_sec)
      cat(sprintf("Raw agreement:  %.1f%%\n\n", agree2 * 100))
    } else {
      cat("Only one category present — Kappa undefined (perfect agreement trivially).\n\n")
    }
  } else {
    cat("\nToo few agreed-securitising passages for type Kappa (need >= 5).\n\n")
  }

  # ── 3. Referent object ──
  if (nrow(both_sec) >= 5) {
    cat(strrep("-", 60), "\n")
    cat("3. REFERENT_OBJECT (among agreed securitising passages)\n")
    cat(strrep("-", 60), "\n\n")

    both_sec$manual_ro <- tolower(trimws(both_sec$manual_referent_object))
    both_sec$llm_ro    <- tolower(trimws(both_sec$llm_referent_object))

    print(table(Human = both_sec$manual_ro, LLM = both_sec$llm_ro))
    cat("\n")

    if (length(unique(c(both_sec$manual_ro, both_sec$llm_ro))) > 1) {
      k3 <- kappa2(data.frame(both_sec$manual_ro, both_sec$llm_ro))
      cat(sprintf("Cohen's Kappa:  %.3f\n", k3$value))
      agree3 <- sum(both_sec$manual_ro == both_sec$llm_ro, na.rm = TRUE) / nrow(both_sec)
      cat(sprintf("Raw agreement:  %.1f%%\n\n", agree3 * 100))
    }
  }

  # ── 4. Threat actor ──
  if (nrow(both_sec) >= 5) {
    cat(strrep("-", 60), "\n")
    cat("4. THREAT_ACTOR (among agreed securitising passages)\n")
    cat(strrep("-", 60), "\n\n")

    both_sec$manual_ta <- tolower(trimws(both_sec$manual_threat_actor))
    both_sec$llm_ta    <- tolower(trimws(both_sec$llm_threat_actor))

    print(table(Human = both_sec$manual_ta, LLM = both_sec$llm_ta))
    cat("\n")

    if (length(unique(c(both_sec$manual_ta, both_sec$llm_ta))) > 1) {
      k4 <- kappa2(data.frame(both_sec$manual_ta, both_sec$llm_ta))
      cat(sprintf("Cohen's Kappa:  %.3f\n", k4$value))
      agree4 <- sum(both_sec$manual_ta == both_sec$llm_ta, na.rm = TRUE) / nrow(both_sec)
      cat(sprintf("Raw agreement:  %.1f%%\n\n", agree4 * 100))
    }
  }

  # ── 5. Extraordinary measure ──
  if (nrow(both_sec) >= 5) {
    cat(strrep("-", 60), "\n")
    cat("5. EXTRAORDINARY_MEASURE (among agreed securitising passages)\n")
    cat(strrep("-", 60), "\n\n")

    both_sec$manual_em <- tolower(trimws(both_sec$manual_extraordinary_measure))
    both_sec$llm_em    <- tolower(trimws(both_sec$llm_extraordinary_measure))

    print(table(Human = both_sec$manual_em, LLM = both_sec$llm_em))
    cat("\n")

    if (length(unique(c(both_sec$manual_em, both_sec$llm_em))) > 1) {
      k5 <- kappa2(data.frame(both_sec$manual_em, both_sec$llm_em))
      cat(sprintf("Cohen's Kappa:  %.3f\n", k5$value))
      agree5 <- sum(both_sec$manual_em == both_sec$llm_em, na.rm = TRUE) / nrow(both_sec)
      cat(sprintf("Raw agreement:  %.1f%%\n\n", agree5 * 100))
    }
  }

  # ── Summary table ──
  cat(strrep("=", 60), "\n")
  cat("SUMMARY\n")
  cat(strrep("=", 60), "\n\n")
  cat(sprintf("%-30s  %-10s  %-10s  %s\n", "Variable", "Kappa", "Agreement", "Interpretation"))
  cat(strrep("-", 70), "\n")
  cat(sprintf("%-30s  %-10.3f  %-10.1f  %s\n",
              "is_securitising", k1$value, agree * 100, interp))

  if (nrow(both_sec) >= 5) {
    if (exists("k2") && !is.null(k2)) {
      interp2 <- case_when(k2$value >= 0.81 ~ "almost perfect", k2$value >= 0.61 ~ "substantial",
                           k2$value >= 0.41 ~ "moderate", k2$value >= 0.21 ~ "fair", TRUE ~ "poor")
      cat(sprintf("%-30s  %-10.3f  %-10.1f  %s\n",
                  "securitisation_type", k2$value, agree2 * 100, interp2))
    }
    if (exists("k3") && !is.null(k3)) {
      interp3 <- case_when(k3$value >= 0.81 ~ "almost perfect", k3$value >= 0.61 ~ "substantial",
                           k3$value >= 0.41 ~ "moderate", k3$value >= 0.21 ~ "fair", TRUE ~ "poor")
      cat(sprintf("%-30s  %-10.3f  %-10.1f  %s\n",
                  "referent_object", k3$value, agree3 * 100, interp3))
    }
    if (exists("k4") && !is.null(k4)) {
      interp4 <- case_when(k4$value >= 0.81 ~ "almost perfect", k4$value >= 0.61 ~ "substantial",
                           k4$value >= 0.41 ~ "moderate", k4$value >= 0.21 ~ "fair", TRUE ~ "poor")
      cat(sprintf("%-30s  %-10.3f  %-10.1f  %s\n",
                  "threat_actor", k4$value, agree4 * 100, interp4))
    }
    if (exists("k5") && !is.null(k5)) {
      interp5 <- case_when(k5$value >= 0.81 ~ "almost perfect", k5$value >= 0.61 ~ "substantial",
                           k5$value >= 0.41 ~ "moderate", k5$value >= 0.21 ~ "fair", TRUE ~ "poor")
      cat(sprintf("%-30s  %-10.3f  %-10.1f  %s\n",
                  "extraordinary_measure", k5$value, agree5 * 100, interp5))
    }
  }

  cat("\n")
  cat("Benchmarks (Landis & Koch 1977):\n")
  cat("  < 0.20 poor | 0.21-0.40 fair | 0.41-0.60 moderate\n")
  cat("  0.61-0.80 substantial | 0.81+ almost perfect\n")

  # ── 6. Confidence-stratified analysis ──
  cat("\n")
  cat(strrep("=", 60), "\n")
  cat("CONFIDENCE-STRATIFIED ANALYSIS\n")
  cat(strrep("=", 60), "\n\n")

  # Retrieve LLM confidence from the full coded CSV (the key file may be empty)
  full_coded <- tryCatch(
    read.csv("output/llm_coded_full.csv", stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (!is.null(full_coded) && "confidence" %in% names(full_coded)) {
    conf_lookup <- full_coded %>%
      filter(!is.na(confidence) & confidence != "" & confidence != "NA") %>%
      distinct(doc_id, .keep_all = TRUE) %>%
      select(doc_id, llm_conf = confidence)
    conf_lookup$llm_conf <- as.integer(conf_lookup$llm_conf)

    merged <- merged %>%
      left_join(conf_lookup, by = "doc_id")

    n_with_conf <- sum(!is.na(merged$llm_conf))
    cat(sprintf("LLM confidence available for %d/%d validation passages\n\n", n_with_conf, nrow(merged)))

    if (n_with_conf >= 10) {
      # Manual confidence distribution
      merged$manual_conf <- suppressWarnings(as.integer(merged$manual_confidence))

      cat("LLM confidence distribution in validation sample:\n")
      conf_dist <- table(merged$llm_conf, useNA = "always")
      print(conf_dist)
      cat("\n")

      cat("Manual confidence distribution:\n")
      manual_dist <- table(merged$manual_conf, useNA = "always")
      print(manual_dist)
      cat("\n")

      # Stratified kappa: high confidence (3) vs lower (1-2)
      high_conf <- merged %>% filter(llm_conf == 3)
      low_conf  <- merged %>% filter(llm_conf %in% c(1, 2))

      cat(strrep("-", 60), "\n")
      cat("STRATIFIED BY LLM CONFIDENCE\n")
      cat(strrep("-", 60), "\n\n")

      if (nrow(high_conf) >= 5 && length(unique(high_conf$manual_sec)) > 1 &&
          length(unique(high_conf$llm_sec)) > 1) {
        k_high <- tryCatch(kappa2(data.frame(high_conf$manual_sec, high_conf$llm_sec)),
                           error = function(e) NULL)
        agree_high <- sum(high_conf$manual_sec == high_conf$llm_sec) / nrow(high_conf)
        if (!is.null(k_high)) {
          cat(sprintf("High confidence (3):  n=%d  κ=%.3f  agreement=%.1f%%\n",
                      nrow(high_conf), k_high$value, agree_high * 100))
        } else {
          cat(sprintf("High confidence (3):  n=%d  κ=N/A (insufficient variation)  agreement=%.1f%%\n",
                      nrow(high_conf), agree_high * 100))
        }
      } else {
        agree_high <- if (nrow(high_conf) > 0) sum(high_conf$manual_sec == high_conf$llm_sec) / nrow(high_conf) else NA
        cat(sprintf("High confidence (3):  n=%d  agreement=%.1f%% (too few for Kappa)\n",
                    nrow(high_conf), if (!is.na(agree_high)) agree_high * 100 else 0))
      }

      if (nrow(low_conf) >= 5 && length(unique(low_conf$manual_sec)) > 1 &&
          length(unique(low_conf$llm_sec)) > 1) {
        k_low <- tryCatch(kappa2(data.frame(low_conf$manual_sec, low_conf$llm_sec)),
                          error = function(e) NULL)
        agree_low <- sum(low_conf$manual_sec == low_conf$llm_sec) / nrow(low_conf)
        if (!is.null(k_low)) {
          cat(sprintf("Lower confidence (1-2): n=%d  κ=%.3f  agreement=%.1f%%\n",
                      nrow(low_conf), k_low$value, agree_low * 100))
        } else {
          cat(sprintf("Lower confidence (1-2): n=%d  κ=N/A (insufficient variation)  agreement=%.1f%%\n",
                      nrow(low_conf), agree_low * 100))
        }
      } else {
        agree_low <- if (nrow(low_conf) > 0) sum(low_conf$manual_sec == low_conf$llm_sec) / nrow(low_conf) else NA
        cat(sprintf("Lower confidence (1-2): n=%d  agreement=%.1f%% (too few for Kappa)\n",
                    nrow(low_conf), if (!is.na(agree_low)) agree_low * 100 else 0))
      }

      # Per-level breakdown
      cat("\nAgreement by individual LLM confidence level:\n")
      for (lev in sort(unique(merged$llm_conf[!is.na(merged$llm_conf)]))) {
        sub <- merged %>% filter(llm_conf == lev)
        ag <- sum(sub$manual_sec == sub$llm_sec) / nrow(sub)
        cat(sprintf("  Level %d: n=%d  agreement=%.1f%%\n", lev, nrow(sub), ag * 100))
      }
      cat("\n")
    }
  } else {
    cat("LLM confidence data not available (output/llm_coded_full.csv not found or missing confidence column).\n\n")
  }

  sink()
  cat(sprintf("\nFull report saved to: %s\n", report_path))

  invisible(list(
    binary_kappa = k1,
    n_sample = nrow(merged),
    agreement = agree,
    n_disagreements = nrow(disagree)
  ))
}


# ── Step 3: Visualise agreement ─────────────────────────

visualise_agreement <- function(
    coded_path = file.path("output", "validation_coded.csv"),
    key_path   = file.path("output", "validation_llm_key.csv"),
    output_dir = file.path("output", "figures")
) {
  library(ggplot2)

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  manual <- read.csv(coded_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  llm    <- read.csv(key_path,   stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  merged <- inner_join(manual, llm, by = "sample_id", suffix = c("", ".llm"))

  # Exclude passages where manual coding is NA (source text unavailable)
  manual_na <- is.na(merged$manual_is_securitising) |
               trimws(merged$manual_is_securitising) == "" |
               tolower(trimws(merged$manual_is_securitising)) == "na"
  if (sum(manual_na) > 0) {
    cat(sprintf("Excluded %d passages (source unavailable)\n", sum(manual_na)))
    merged <- merged[!manual_na, ]
  }

  merged$manual_sec <- tolower(trimws(merged$manual_is_securitising)) == "true"
  merged$llm_sec    <- tolower(trimws(merged$llm_is_securitising)) == "true"

  theme_thesis <- function() {
    theme_minimal(base_size = 12, base_family = "sans") +
      theme(
        plot.title = element_text(face = "bold", size = 13, margin = margin(b = 8)),
        plot.subtitle = element_text(color = "grey40", size = 10, margin = margin(b = 12)),
        panel.grid.minor = element_blank(),
        axis.title = element_text(size = 10),
        legend.position = "bottom",
        legend.title = element_blank(),
        plot.margin = margin(15, 15, 15, 15)
      )
  }

  interpret_kappa <- function(k) {
    case_when(
      k >= 0.81 ~ "almost perfect",
      k >= 0.61 ~ "substantial",
      k >= 0.41 ~ "moderate",
      k >= 0.21 ~ "fair",
      TRUE       ~ "poor"
    )
  }

  # ── Fig K1: Kappa summary bar chart ───────────────────

  both_sec <- merged %>% filter(manual_sec & llm_sec)

  kappa_results <- data.frame(
    variable = character(), kappa = numeric(), agreement = numeric(),
    stringsAsFactors = FALSE
  )

  # Binary
  k1 <- kappa2(data.frame(merged$manual_sec, merged$llm_sec))
  a1 <- sum(merged$manual_sec == merged$llm_sec) / nrow(merged)
  kappa_results <- rbind(kappa_results, data.frame(
    variable = "is_securitising", kappa = k1$value, agreement = a1))

  if (nrow(both_sec) >= 5) {
    both_sec$m_type <- tolower(trimws(both_sec$manual_securitisation_type))
    both_sec$l_type <- tolower(trimws(both_sec$llm_securitisation_type))
    both_sec$m_ro   <- tolower(trimws(both_sec$manual_referent_object))
    both_sec$l_ro   <- tolower(trimws(both_sec$llm_referent_object))
    both_sec$m_ta   <- tolower(trimws(both_sec$manual_threat_actor))
    both_sec$l_ta   <- tolower(trimws(both_sec$llm_threat_actor))
    both_sec$m_em   <- tolower(trimws(both_sec$manual_extraordinary_measure))
    both_sec$l_em   <- tolower(trimws(both_sec$llm_extraordinary_measure))

    vars <- list(
      list("securitisation_type", "m_type", "l_type"),
      list("referent_object",     "m_ro",   "l_ro"),
      list("threat_actor",        "m_ta",   "l_ta"),
      list("extraordinary_measure","m_em",  "l_em")
    )

    for (v in vars) {
      m_col <- both_sec[[v[[2]]]]
      l_col <- both_sec[[v[[3]]]]
      valid <- !is.na(m_col) & !is.na(l_col) & m_col != "" & l_col != ""
      m_v <- m_col[valid]; l_v <- l_col[valid]
      if (length(m_v) >= 5 && length(unique(c(m_v, l_v))) > 1) {
        kv <- kappa2(data.frame(m_v, l_v))
        av <- sum(m_v == l_v) / length(m_v)
        kappa_results <- rbind(kappa_results, data.frame(
          variable = v[[1]], kappa = kv$value, agreement = av))
      }
    }
  }

  kappa_results$variable <- factor(kappa_results$variable,
    levels = rev(kappa_results$variable))
  kappa_results$interp <- interpret_kappa(kappa_results$kappa)

  # Colour by interpretation
  interp_colors <- c(
    "almost perfect" = "#2d7d3a",
    "substantial"    = "#4A9E6D",
    "moderate"       = "#D4803A",
    "fair"           = "#D4553A",
    "poor"           = "#8B2252"
  )

  pK1 <- ggplot(kappa_results, aes(x = variable, y = kappa, fill = interp)) +
    geom_col(width = 0.6) +
    geom_text(aes(label = sprintf("κ = %.2f\n(%s)", kappa, interp)),
              hjust = -0.05, size = 3.2) +
    geom_hline(yintercept = c(0.61, 0.81), linetype = "dashed",
               color = c("grey60", "grey40"), linewidth = 0.4) +
    annotate("text", x = 0.5, y = 0.62, label = "substantial", size = 2.5,
             color = "grey50", hjust = 0, vjust = -0.5) +
    annotate("text", x = 0.5, y = 0.82, label = "almost perfect", size = 2.5,
             color = "grey40", hjust = 0, vjust = -0.5) +
    scale_fill_manual(values = interp_colors, guide = "none") +
    scale_y_continuous(limits = c(0, 1.1), expand = expansion(mult = c(0, 0.05))) +
    coord_flip() +
    labs(
      title = "Inter-Coder Reliability: Cohen's Kappa",
      subtitle = sprintf("LLM vs human coder (n = %d passages, %d agreed securitising)",
                         nrow(merged), nrow(both_sec)),
      x = NULL, y = "Cohen's κ"
    ) +
    theme_thesis() +
    theme(panel.grid.major.y = element_blank())

  ggsave(file.path(output_dir, "figK1_kappa_summary.png"), pK1,
         width = 9, height = 5, dpi = 300, bg = "white")
  cat("Saved figK1_kappa_summary.png\n")

  # ── Fig K2: Confusion matrix heatmap for is_securitising ──

  conf_data <- as.data.frame(table(
    Human = ifelse(merged$manual_sec, "Securitising", "Not securitising"),
    LLM   = ifelse(merged$llm_sec,   "Securitising", "Not securitising")
  ))
  conf_data$is_agree <- conf_data$Human == conf_data$LLM

  pK2 <- ggplot(conf_data, aes(x = LLM, y = Human, fill = Freq)) +
    geom_tile(color = "white", linewidth = 2) +
    geom_text(aes(label = Freq), size = 7, fontface = "bold", color = "white") +
    scale_fill_gradient(low = "#c4d8e2", high = "#2d5a7b", guide = "none") +
    labs(
      title = "Confusion Matrix: Is Securitising?",
      subtitle = sprintf("Raw agreement: %.0f%%", a1 * 100),
      x = "LLM Coding", y = "Human Coding"
    ) +
    theme_thesis() +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(size = 11)
    )

  ggsave(file.path(output_dir, "figK2_confusion_matrix.png"), pK2,
         width = 6, height = 5, dpi = 300, bg = "white")
  cat("Saved figK2_confusion_matrix.png\n")

  # ── Fig K3: Per-variable agreement dot chart ──────────────

  if (nrow(kappa_results) > 1) {
    agree_long <- kappa_results %>%
      mutate(variable = factor(variable, levels = rev(levels(variable)))) %>%
      tidyr::pivot_longer(cols = c(kappa, agreement),
                          names_to = "metric", values_to = "value") %>%
      mutate(metric = factor(metric,
        levels = c("agreement", "kappa"),
        labels = c("Raw Agreement", "Cohen's κ")))

    pK3 <- ggplot(agree_long, aes(x = value, y = variable, color = metric, shape = metric)) +
      geom_point(size = 4) +
      geom_line(aes(group = variable), color = "grey70", linewidth = 0.3) +
      scale_color_manual(values = c("Raw Agreement" = "#D4803A", "Cohen's κ" = "#2d5a7b")) +
      scale_shape_manual(values = c("Raw Agreement" = 17, "Cohen's κ" = 16)) +
      scale_x_continuous(limits = c(0, 1), labels = scales::percent) +
      labs(
        title = "Agreement vs Chance-Corrected Agreement",
        subtitle = "Raw agreement is always higher; Kappa adjusts for chance",
        x = NULL, y = NULL
      ) +
      theme_thesis() +
      theme(panel.grid.major.y = element_blank())

    ggsave(file.path(output_dir, "figK3_agreement_comparison.png"), pK3,
           width = 9, height = 5, dpi = 300, bg = "white")
    cat("Saved figK3_agreement_comparison.png\n")
  }

  # ── Fig K4: Disagreement breakdown by source ──────────────

  merged$agree_sec <- merged$manual_sec == merged$llm_sec
  source_agree <- merged %>%
    filter(!is.na(agree_sec)) %>%
    group_by(source_label) %>%
    summarise(
      n = n(),
      agree = sum(agree_sec, na.rm = TRUE),
      disagree = n - agree,
      pct_agree = agree / n,
      .groups = "drop"
    ) %>%
    filter(n > 0) %>%
    arrange(desc(pct_agree))

  source_agree$source_label <- factor(source_agree$source_label,
    levels = rev(source_agree$source_label))

  pK4 <- ggplot(source_agree, aes(x = source_label, y = pct_agree)) +
    geom_col(fill = "#4A9E6D", width = 0.6, alpha = 0.8) +
    geom_text(aes(label = sprintf("%d/%d", agree, n)),
              hjust = 1.15, size = 3.5, color = "white", fontface = "bold") +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1),
                       expand = expansion(mult = c(0, 0))) +
    coord_flip() +
    labs(
      title = "Agreement Rate by Source",
      subtitle = "Is-securitising agreement between LLM and human coder",
      x = NULL, y = "Agreement rate"
    ) +
    theme_thesis() +
    theme(panel.grid.major.y = element_blank())

  ggsave(file.path(output_dir, "figK4_agreement_by_source.png"), pK4,
         width = 8, height = 4.5, dpi = 300, bg = "white")
  cat("Saved figK4_agreement_by_source.png\n")

  # ── Fig K4b: Agreement by source, all variables (faceted) ──

  both_sec_src <- merged %>% filter(manual_sec & llm_sec)
  both_sec_src$m_type <- tolower(trimws(both_sec_src$manual_securitisation_type))
  both_sec_src$l_type <- tolower(trimws(both_sec_src$llm_securitisation_type))
  both_sec_src$m_ro   <- tolower(trimws(both_sec_src$manual_referent_object))
  both_sec_src$l_ro   <- tolower(trimws(both_sec_src$llm_referent_object))
  both_sec_src$m_ta   <- tolower(trimws(both_sec_src$manual_threat_actor))
  both_sec_src$l_ta   <- tolower(trimws(both_sec_src$llm_threat_actor))
  both_sec_src$m_em   <- tolower(trimws(both_sec_src$manual_extraordinary_measure))
  both_sec_src$l_em   <- tolower(trimws(both_sec_src$llm_extraordinary_measure))

  var_labels <- c(
    "is_securitising"      = "Is securitising",
    "securitisation_type"  = "Securitisation type",
    "referent_object"      = "Referent object",
    "threat_actor"         = "Threat actor",
    "extraordinary_measure" = "Extraordinary measure"
  )

  # Helper: per-source agreement for one variable pair
  source_var_agreement <- function(df, m_col, l_col, var_name) {
    df$m <- df[[m_col]]; df$l <- df[[l_col]]
    df %>%
      filter(!is.na(m) & !is.na(l) & m != "" & l != "") %>%
      group_by(source_label) %>%
      summarise(variable = var_name, n = n(),
                agree = sum(m == l), .groups = "drop")
  }

  src_var_agree <- bind_rows(
    merged %>%
      mutate(m = manual_sec, l = llm_sec) %>%
      group_by(source_label) %>%
      summarise(variable = "is_securitising", n = n(),
                agree = sum(m == l, na.rm = TRUE), .groups = "drop"),
    source_var_agreement(both_sec_src, "m_type", "l_type", "securitisation_type"),
    source_var_agreement(both_sec_src, "m_ro",   "l_ro",   "referent_object"),
    source_var_agreement(both_sec_src, "m_ta",   "l_ta",   "threat_actor"),
    source_var_agreement(both_sec_src, "m_em",   "l_em",   "extraordinary_measure")
  ) %>%
    filter(n > 0) %>%
    mutate(pct_agree = agree / n)

  src_var_agree$variable <- factor(src_var_agree$variable,
    levels = names(var_labels), labels = var_labels)

  # Order sources by overall (is_securitising) agreement
  src_order <- src_var_agree %>%
    filter(variable == "Is securitising") %>%
    arrange(pct_agree) %>%
    pull(source_label)
  src_var_agree$source_label <- factor(src_var_agree$source_label, levels = src_order)

  pK4b <- ggplot(src_var_agree, aes(x = source_label, y = pct_agree)) +
    geom_col(fill = "#4A9E6D", width = 0.6, alpha = 0.8) +
    geom_text(aes(label = sprintf("%d/%d", agree, n)),
              hjust = 1.15, size = 2.8, color = "white", fontface = "bold") +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1),
                       expand = expansion(mult = c(0, 0))) +
    coord_flip() +
    facet_wrap(~ variable, nrow = 1) +
    labs(
      title = "Agreement Rate by Source and Coding Variable",
      subtitle = "Is-securitising on all passages; other variables on agreed-securitising only",
      x = NULL, y = "Agreement rate"
    ) +
    theme_thesis() +
    theme(
      panel.grid.major.y = element_blank(),
      strip.text = element_text(face = "bold", size = 9),
      axis.text.y = element_text(size = 9)
    )

  ggsave(file.path(output_dir, "figK4b_agreement_by_source_variable.png"), pK4b,
         width = 15, height = 5, dpi = 300, bg = "white")
  cat("Saved figK4b_agreement_by_source_variable.png\n")

  # ── Fig K5: Annotated Kappa walkthrough ───────────────────
  #
  # Shows the confusion matrix with marginal proportions,
  # p_e computation, and the final Kappa arithmetic — all on
  # one figure. Designed for a non-technical academic audience.

  n_total <- nrow(merged)
  tp <- sum(merged$manual_sec & merged$llm_sec)
  tn <- sum(!merged$manual_sec & !merged$llm_sec)
  fp <- sum(!merged$manual_sec & merged$llm_sec)
  fn <- sum(merged$manual_sec & !merged$llm_sec)

  p_o <- (tp + tn) / n_total
  p1_yes <- (tp + fp) / n_total   # LLM rate of "securitising"
  p2_yes <- (tp + fn) / n_total   # Human rate of "securitising"
  p1_no  <- (tn + fn) / n_total
  p2_no  <- (tn + fp) / n_total
  p_e    <- (p1_yes * p2_yes) + (p1_no * p2_no)
  kappa_val <- (p_o - p_e) / (1 - p_e)

  # Build the annotated figure with grid graphics
  if (!requireNamespace("grid", quietly = TRUE)) library(grid)
  library(grid)

  draw_kappa_walkthrough <- function() {
    grid.newpage()

    # Colour palette
    col_agree  <- "#2d5a7b"
    col_disagree <- "#c4d8e2"
    col_accent <- "#D4803A"
    col_bg     <- "#f8f8f8"
    col_text   <- "#1a1a1a"
    col_muted  <- "#666666"
    col_highlight <- "#2d7d3a"

    # Title
    grid.text("Cohen's Kappa: Step-by-Step Calculation",
              x = 0.5, y = 0.96, gp = gpar(fontsize = 15, fontface = "bold", col = col_text))
    grid.text(sprintf("Inter-coder reliability for is_securitising (n = %d)", n_total),
              x = 0.5, y = 0.925, gp = gpar(fontsize = 10, col = col_muted))

    # ── Confusion matrix (left side) ──

    # Header labels
    grid.text("LLM Coding", x = 0.26, y = 0.86,
              gp = gpar(fontsize = 10, fontface = "bold", col = col_text))
    grid.text("Securitising", x = 0.19, y = 0.82,
              gp = gpar(fontsize = 9, col = col_muted))
    grid.text("Not sec.", x = 0.33, y = 0.82,
              gp = gpar(fontsize = 9, col = col_muted))
    grid.text("Human\ntotals", x = 0.44, y = 0.82,
              gp = gpar(fontsize = 8, col = col_accent, fontface = "bold"))

    # Row labels
    grid.text("Human\nCoding", x = 0.05, y = 0.70,
              gp = gpar(fontsize = 10, fontface = "bold", col = col_text), rot = 0)
    grid.text("Securitising", x = 0.095, y = 0.74,
              gp = gpar(fontsize = 9, col = col_muted))
    grid.text("Not sec.", x = 0.095, y = 0.62,
              gp = gpar(fontsize = 9, col = col_muted))

    # Matrix cells
    cx <- c(0.19, 0.33); cy <- c(0.74, 0.62)
    cw <- 0.11; ch <- 0.09
    vals <- matrix(c(tp, fn, fp, tn), nrow = 2, byrow = TRUE)
    for (i in 1:2) for (j in 1:2) {
      is_diag <- i == j
      grid.rect(x = cx[j], y = cy[i], width = cw, height = ch,
                gp = gpar(fill = if (is_diag) col_agree else col_disagree,
                          col = "white", lwd = 2))
      grid.text(vals[i, j], x = cx[j], y = cy[i],
                gp = gpar(fontsize = 14, fontface = "bold",
                          col = if (is_diag) "white" else col_text))
    }

    # Marginal totals — Human (row sums)
    grid.text(sprintf("%d", tp + fn), x = 0.44, y = 0.74,
              gp = gpar(fontsize = 11, fontface = "bold", col = col_accent))
    grid.text(sprintf("%d", fp + tn), x = 0.44, y = 0.62,
              gp = gpar(fontsize = 11, fontface = "bold", col = col_accent))

    # Marginal totals — LLM (column sums)
    grid.text("LLM totals", x = 0.095, y = 0.52,
              gp = gpar(fontsize = 8, col = col_accent, fontface = "bold"))
    grid.text(sprintf("%d", tp + fp), x = 0.19, y = 0.52,
              gp = gpar(fontsize = 11, fontface = "bold", col = col_accent))
    grid.text(sprintf("%d", fn + tn), x = 0.33, y = 0.52,
              gp = gpar(fontsize = 11, fontface = "bold", col = col_accent))
    grid.text(sprintf("%d", n_total), x = 0.44, y = 0.52,
              gp = gpar(fontsize = 11, fontface = "bold", col = col_text))

    # ── Step-by-step arithmetic (right side) ──

    sx <- 0.62
    grid.text("Step-by-step:", x = sx, y = 0.86,
              gp = gpar(fontsize = 11, fontface = "bold", col = col_text), just = "left")

    # Step 1: observed agreement
    grid.text(expression(bold("Step 1: Observed agreement")),
              x = sx, y = 0.80, gp = gpar(fontsize = 10, col = col_text), just = "left")
    grid.text(sprintf("Agreed on %d + %d = %d out of %d", tp, tn, tp + tn, n_total),
              x = sx + 0.01, y = 0.765, gp = gpar(fontsize = 9, col = col_muted), just = "left")
    grid.text(bquote(p[o] == .(sprintf("%.3f", p_o))),
              x = sx + 0.01, y = 0.735, gp = gpar(fontsize = 10, col = col_agree), just = "left")

    # Step 2: marginal proportions
    grid.text(expression(bold("Step 2: Marginal proportions")),
              x = sx, y = 0.68, gp = gpar(fontsize = 10, col = col_text), just = "left")
    grid.text(sprintf("LLM 'yes' rate:    %d/%d = %.3f", tp + fp, n_total, p1_yes),
              x = sx + 0.01, y = 0.65, gp = gpar(fontsize = 9, fontfamily = "mono", col = col_muted), just = "left")
    grid.text(sprintf("Human 'yes' rate:  %d/%d = %.3f", tp + fn, n_total, p2_yes),
              x = sx + 0.01, y = 0.625, gp = gpar(fontsize = 9, fontfamily = "mono", col = col_muted), just = "left")
    grid.text(sprintf("LLM 'no' rate:     %d/%d = %.3f", fn + tn, n_total, p1_no),
              x = sx + 0.01, y = 0.60, gp = gpar(fontsize = 9, fontfamily = "mono", col = col_muted), just = "left")
    grid.text(sprintf("Human 'no' rate:   %d/%d = %.3f", fp + tn, n_total, p2_no),
              x = sx + 0.01, y = 0.575, gp = gpar(fontsize = 9, fontfamily = "mono", col = col_muted), just = "left")

    # Step 3: expected agreement
    grid.text(expression(bold("Step 3: Expected agreement (by chance)")),
              x = sx, y = 0.52, gp = gpar(fontsize = 10, col = col_text), just = "left")
    grid.text(sprintf("(%.3f x %.3f) + (%.3f x %.3f)", p1_yes, p2_yes, p1_no, p2_no),
              x = sx + 0.01, y = 0.495, gp = gpar(fontsize = 9, fontfamily = "mono", col = col_muted), just = "left")
    grid.text(bquote(p[e] == .(sprintf("%.3f", p_e))),
              x = sx + 0.01, y = 0.465, gp = gpar(fontsize = 10, col = col_accent), just = "left")

    # Step 4: Kappa
    grid.text(expression(bold("Step 4: Cohen's Kappa")),
              x = sx, y = 0.41, gp = gpar(fontsize = 10, col = col_text), just = "left")
    grid.text(bquote(kappa == frac(p[o] - p[e], 1 - p[e])),
              x = sx + 0.01, y = 0.365, gp = gpar(fontsize = 11, col = col_text), just = "left")
    grid.text(sprintf("= (%.3f - %.3f) / (1 - %.3f) = %.3f",
                      p_o, p_e, p_e, kappa_val),
              x = sx + 0.01, y = 0.33, gp = gpar(fontsize = 10, fontfamily = "mono", col = col_text), just = "left")

    # Interpretation box
    interp_text <- case_when(
      kappa_val >= 0.81 ~ "Almost perfect agreement",
      kappa_val >= 0.61 ~ "Substantial agreement",
      kappa_val >= 0.41 ~ "Moderate agreement",
      kappa_val >= 0.21 ~ "Fair agreement",
      TRUE ~ "Poor agreement"
    )

    box_col <- case_when(
      kappa_val >= 0.81 ~ "#2d7d3a",
      kappa_val >= 0.61 ~ "#4A9E6D",
      kappa_val >= 0.41 ~ "#D4803A",
      kappa_val >= 0.21 ~ "#D4553A",
      TRUE ~ "#8B2252"
    )

    grid.roundrect(x = 0.5, y = 0.16, width = 0.75, height = 0.14, r = unit(5, "pt"),
                   gp = gpar(fill = box_col, col = NA, alpha = 0.12))
    grid.text(sprintf("κ = %.3f — %s (Landis & Koch, 1977)", kappa_val, interp_text),
              x = 0.5, y = 0.175, gp = gpar(fontsize = 12, fontface = "bold", col = box_col))
    grid.text(sprintf("Without chance correction, raw agreement = %.1f%%; chance baseline = %.1f%%",
                      p_o * 100, p_e * 100),
              x = 0.5, y = 0.14, gp = gpar(fontsize = 9, col = col_muted))

    # Legend at bottom
    grid.rect(x = 0.19, y = 0.05, width = 0.03, height = 0.02,
              gp = gpar(fill = col_agree, col = NA))
    grid.text("Agreement cells", x = 0.22, y = 0.05,
              gp = gpar(fontsize = 8, col = col_muted), just = "left")
    grid.rect(x = 0.37, y = 0.05, width = 0.03, height = 0.02,
              gp = gpar(fill = col_disagree, col = NA))
    grid.text("Disagreement cells", x = 0.40, y = 0.05,
              gp = gpar(fontsize = 8, col = col_muted), just = "left")
    grid.text(expression("Orange values" %->% "marginal proportions used for" ~ p[e]),
              x = 0.57, y = 0.05, gp = gpar(fontsize = 8, col = col_accent), just = "left")
  }

  png(file.path(output_dir, "figK5_kappa_walkthrough.png"),
      width = 10, height = 7.5, units = "in", res = 300, bg = "white")
  draw_kappa_walkthrough()
  dev.off()
  cat("Saved figK5_kappa_walkthrough.png\n")

  # ── Fig K6: Agreement by LLM confidence level ──────────────

  # Retrieve LLM confidence from the full coded CSV
  full_coded <- tryCatch(
    read.csv("output/llm_coded_full.csv", stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  if (!is.null(full_coded) && "confidence" %in% names(full_coded)) {
    conf_lookup <- full_coded %>%
      filter(!is.na(confidence) & confidence != "" & confidence != "NA") %>%
      distinct(doc_id, .keep_all = TRUE) %>%
      select(doc_id, llm_conf = confidence)
    conf_lookup$llm_conf <- as.integer(conf_lookup$llm_conf)

    merged <- merged %>%
      left_join(conf_lookup, by = "doc_id")

    conf_agree <- merged %>%
      filter(!is.na(llm_conf)) %>%
      mutate(conf_label = factor(
        case_when(llm_conf == 1 ~ "1 — Low",
                  llm_conf == 2 ~ "2 — Medium",
                  llm_conf == 3 ~ "3 — High"),
        levels = c("1 — Low", "2 — Medium", "3 — High")
      )) %>%
      group_by(conf_label) %>%
      summarise(
        n = n(),
        agree = sum(manual_sec == llm_sec),
        pct = agree / n,
        .groups = "drop"
      )

    if (nrow(conf_agree) > 0 && sum(conf_agree$n) >= 10) {
      pK6 <- ggplot(conf_agree, aes(x = conf_label, y = pct)) +
        geom_col(fill = "#2d5a7b", width = 0.5, alpha = 0.85) +
        geom_text(aes(label = sprintf("%d/%d\n(%.0f%%)", agree, n, pct * 100)),
                  vjust = -0.3, size = 3.5, fontface = "bold", color = "#2d5a7b") +
        scale_y_continuous(labels = scales::percent, limits = c(0, 1.15),
                           expand = expansion(mult = c(0, 0))) +
        labs(
          title = "Agreement Rate by LLM Confidence Level",
          subtitle = "Binary is-securitising agreement, stratified by LLM self-reported confidence",
          x = "LLM confidence", y = "Agreement rate"
        ) +
        theme_thesis() +
        theme(panel.grid.major.x = element_blank())

      ggsave(file.path(output_dir, "figK6_agreement_by_confidence.png"), pK6,
             width = 7, height = 5, dpi = 300, bg = "white")
      cat("Saved figK6_agreement_by_confidence.png\n")
    }

    # ── Fig K7: LLM confidence distribution (full corpus) ──────

    sec_coded <- tryCatch(
      read.csv("output/llm_coded_securitising.csv", stringsAsFactors = FALSE),
      error = function(e) NULL
    )

    if (!is.null(sec_coded) && "confidence" %in% names(sec_coded)) {
      corpus_conf <- sec_coded %>%
        filter(!is.na(confidence) & confidence != "" & confidence != "NA") %>%
        mutate(conf_int = as.integer(confidence)) %>%
        filter(!is.na(conf_int)) %>%
        mutate(conf_label = factor(
          case_when(conf_int == 1 ~ "1 — Low",
                    conf_int == 2 ~ "2 — Medium",
                    conf_int == 3 ~ "3 — High"),
          levels = c("1 — Low", "2 — Medium", "3 — High")
        )) %>%
        count(conf_label) %>%
        mutate(pct = n / sum(n))

      pK7 <- ggplot(corpus_conf, aes(x = conf_label, y = n)) +
        geom_col(fill = "#4A9E6D", width = 0.5, alpha = 0.85) +
        geom_text(aes(label = sprintf("%d\n(%.0f%%)", n, pct * 100)),
                  vjust = -0.3, size = 3.5, fontface = "bold", color = "#4A9E6D") +
        scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
        labs(
          title = "LLM Confidence Distribution Across Corpus",
          subtitle = sprintf("Self-reported confidence for %d securitising passages",
                             sum(corpus_conf$n)),
          x = "LLM confidence level", y = "Number of passages"
        ) +
        theme_thesis() +
        theme(panel.grid.major.x = element_blank())

      ggsave(file.path(output_dir, "figK7_confidence_distribution.png"), pK7,
             width = 7, height = 5, dpi = 300, bg = "white")
      cat("Saved figK7_confidence_distribution.png\n")
    }
  } else {
    cat("Skipping confidence figures (LLM confidence data not available)\n")
  }

  cat(sprintf("\nAll ICR figures saved to %s/\n", output_dir))

  invisible(kappa_results)
}
