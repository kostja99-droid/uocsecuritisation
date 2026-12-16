# ──────────────────────────────────────────────────────────
# 11_sensitivity_checks.R — Robustness checks for threat-actor shift
#
# Two checks addressing potential criticisms:
#   Check 1: Is the Russia→UOC-MP shift driven by SBU composition?
#   Check 2: Does the LLM's UOC-MP/Russia misattribution bias
#            change the direction of the shift?
#
# Usage:
#   source("R/11_sensitivity_checks.R")
#   run_sensitivity_checks()
# ──────────────────────────────────────────────────────────

library(dplyr)
library(tidyr)

run_sensitivity_checks <- function(output_dir = file.path("output", "figures")) {

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  sec <- read.csv("output/llm_coded_securitising.csv", stringsAsFactors = FALSE)

  assign_source <- function(doc_content_type) {
    dplyr::case_when(
      doc_content_type == "speech"             ~ "Zelensky",
      doc_content_type == "poroshenko_speech"  ~ "Poroshenko",
      doc_content_type == "rada_stenogram"     ~ "Rada",
      doc_content_type == "sbu_press_release"  ~ "SBU",
      doc_content_type == "dess_statement"     ~ "DESS",
      TRUE                                     ~ "Other"
    )
  }

  sec$source_label <- assign_source(sec$doc_content_type)

  juncture_order <- c("pre_J1", "J1_autocephaly", "inter_J1_J2",
                       "J2_invasion", "J3_law", "J4_enforcement")
  juncture_labels <- c("Pre-J1", "J1: Autocephaly", "Interlude",
                        "J2: Invasion", "J3: Law", "J4: Enforcement")

  sec <- sec %>%
    filter(juncture %in% juncture_order) %>%
    mutate(juncture = factor(juncture, levels = juncture_order,
                             labels = juncture_labels))

  sink_file <- file.path(output_dir, "sensitivity_report.txt")
  sink(sink_file)

  cat(strrep("=", 60), "\n")
  cat("SENSITIVITY CHECKS — THREAT-ACTOR SHIFT\n")
  cat(strrep("=", 60), "\n")
  cat(sprintf("Date: %s\n", Sys.Date()))
  cat(sprintf("Total securitising passages (with juncture): %d\n\n", nrow(sec)))

  # ══════════════════════════════════════════════════════════
  # CHECK 1: Composition effect — discourse sources only
  # ══════════════════════════════════════════════════════════

  cat(strrep("=", 60), "\n")
  cat("CHECK 1: COMPOSITION EFFECT (DISCOURSE SOURCES ONLY)\n")
  cat(strrep("=", 60), "\n\n")
  cat("Question: Is the Russia -> UOC-MP shift driven by SBU\n")
  cat("press releases entering the corpus after 2022?\n\n")
  cat("Method: Recompute threat-actor shares using only the\n")
  cat("three discourse sources (Zelensky, Poroshenko, Rada),\n")
  cat("excluding SBU and DESS.\n\n")

  discourse_sources <- c("Zelensky", "Poroshenko", "Rada")
  disc <- sec %>% filter(source_label %in% discourse_sources)

  cat(sprintf("Discourse-only passages: %d / %d (%.0f%%)\n\n",
              nrow(disc), nrow(sec), 100 * nrow(disc) / nrow(sec)))

  cat("── All sources (baseline) ──\n\n")
  all_ta <- sec %>%
    filter(threat_actor %in% c("UOC-MP", "Russia")) %>%
    count(juncture, threat_actor) %>%
    group_by(juncture) %>%
    mutate(total = sum(n), share = n / total) %>%
    ungroup()

  for (j in levels(sec$juncture)) {
    rows <- all_ta %>% filter(juncture == j)
    if (nrow(rows) == 0) next
    total <- rows$total[1]
    uoc <- rows %>% filter(threat_actor == "UOC-MP")
    rus <- rows %>% filter(threat_actor == "Russia")
    cat(sprintf("  %-18s (n=%3d):  UOC-MP %3d (%4.0f%%)   Russia %3d (%4.0f%%)\n",
                j, total,
                ifelse(nrow(uoc) > 0, uoc$n, 0),
                ifelse(nrow(uoc) > 0, 100 * uoc$share, 0),
                ifelse(nrow(rus) > 0, rus$n, 0),
                ifelse(nrow(rus) > 0, 100 * rus$share, 0)))
  }

  cat("\n── Discourse sources only (Zelensky, Poroshenko, Rada) ──\n\n")
  disc_ta <- disc %>%
    filter(threat_actor %in% c("UOC-MP", "Russia")) %>%
    count(juncture, threat_actor) %>%
    group_by(juncture) %>%
    mutate(total = sum(n), share = n / total) %>%
    ungroup()

  for (j in levels(sec$juncture)) {
    rows <- disc_ta %>% filter(juncture == j)
    if (nrow(rows) == 0) next
    total <- rows$total[1]
    uoc <- rows %>% filter(threat_actor == "UOC-MP")
    rus <- rows %>% filter(threat_actor == "Russia")
    cat(sprintf("  %-18s (n=%3d):  UOC-MP %3d (%4.0f%%)   Russia %3d (%4.0f%%)\n",
                j, total,
                ifelse(nrow(uoc) > 0, uoc$n, 0),
                ifelse(nrow(uoc) > 0, 100 * uoc$share, 0),
                ifelse(nrow(rus) > 0, rus$n, 0),
                ifelse(nrow(rus) > 0, 100 * rus$share, 0)))
  }

  cat("\n── Interpretation ──\n\n")
  # Check whether UOC-MP still leads in J2+ even without SBU
  j2_disc <- disc_ta %>% filter(juncture == "J2: Invasion")
  if (nrow(j2_disc) > 0) {
    j2_uoc <- j2_disc %>% filter(threat_actor == "UOC-MP")
    j2_rus <- j2_disc %>% filter(threat_actor == "Russia")
    j2_total <- j2_disc$total[1]
    uoc_leads <- nrow(j2_uoc) > 0 && nrow(j2_rus) > 0 && j2_uoc$n > j2_rus$n
    if (uoc_leads) {
      cat(sprintf("UOC-MP still leads Russia in J2 among discourse sources\n"))
      cat(sprintf("(%d vs %d out of %d), confirming the shift is not purely\n",
                  j2_uoc$n, j2_rus$n, j2_total))
      cat("a composition effect of the SBU entering the corpus.\n")
    } else {
      cat("UOC-MP does NOT lead Russia in J2 among discourse sources.\n")
      cat("The shift may be partly driven by SBU composition.\n")
    }
    cat(sprintf("\nNote: Discourse sources contribute only %d claims in J2,\n",
                j2_total))
    cat("so percentages rest on small numbers. The low count itself\n")
    cat("reflects the shift from rhetorical to executive securitisation.\n")
  }

  # ══════════════════════════════════════════════════════════
  # CHECK 2: Model bias adjustment
  # ══════════════════════════════════════════════════════════

  cat("\n\n")
  cat(strrep("=", 60), "\n")
  cat("CHECK 2: MODEL BIAS ADJUSTMENT (UOC-MP/RUSSIA MISATTRIBUTION)\n")
  cat(strrep("=", 60), "\n\n")
  cat("Question: Does the LLM systematically code 'UOC-MP' where\n")
  cat("the human coder would say 'Russia', inflating UOC-MP's share?\n\n")
  cat("Method: Measure the flip rate from the validation sample,\n")
  cat("then apply it as a correction to the corpus shares.\n\n")

  # Step 1: Compute the flip rate from validation data
  val <- tryCatch(
    read.csv("output/validation_coded.csv", stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  llm_key <- tryCatch(
    read.csv("output/validation_llm_key.csv", stringsAsFactors = FALSE,
             fileEncoding = "UTF-8-BOM"),
    error = function(e) NULL
  )

  if (is.null(val) || is.null(llm_key)) {
    cat("ERROR: Could not read validation files. Skipping Check 2.\n")
    sink()
    return(invisible(NULL))
  }

  merged_val <- val %>%
    inner_join(llm_key, by = c("sample_id", "doc_id"))

  # Agreed-securitising passages only
  both_sec <- merged_val %>%
    filter(manual_is_securitising == "TRUE",
           llm_is_securitising == "TRUE")

  n_both_sec <- nrow(both_sec)
  n_llm_uoc <- sum(both_sec$llm_threat_actor == "UOC-MP", na.rm = TRUE)
  n_flip <- sum(both_sec$llm_threat_actor == "UOC-MP" &
                both_sec$manual_threat_actor == "Russia", na.rm = TRUE)
  n_reverse <- sum(both_sec$llm_threat_actor == "Russia" &
                   both_sec$manual_threat_actor == "UOC-MP", na.rm = TRUE)

  flip_rate <- ifelse(n_llm_uoc > 0, n_flip / n_llm_uoc, 0)

  cat("── Step 1: Validation error rate ──\n\n")
  cat(sprintf("Agreed-securitising passages: %d\n", n_both_sec))
  cat(sprintf("LLM coded UOC-MP: %d\n", n_llm_uoc))
  cat(sprintf("  of which human coded Russia: %d\n", n_flip))
  cat(sprintf("LLM coded Russia, human coded UOC-MP: %d\n", n_reverse))
  cat(sprintf("\nFlip rate (UOC-MP -> Russia): %.1f%% (%d/%d)\n",
              100 * flip_rate, n_flip, n_llm_uoc))
  cat(sprintf("Reverse rate (Russia -> UOC-MP): %.1f%%\n\n",
              ifelse(sum(both_sec$llm_threat_actor == "Russia", na.rm = TRUE) > 0,
                     100 * n_reverse / sum(both_sec$llm_threat_actor == "Russia", na.rm = TRUE),
                     0)))

  # Step 2: Apply correction to corpus shares
  cat("── Step 2: Adjusted corpus shares ──\n\n")

  corpus_ta <- sec %>%
    filter(threat_actor %in% c("UOC-MP", "Russia")) %>%
    count(juncture, threat_actor) %>%
    pivot_wider(names_from = threat_actor, values_from = n, values_fill = 0) %>%
    rename(uoc_mp = `UOC-MP`, russia = Russia) %>%
    mutate(total = uoc_mp + russia)

  adjust <- function(df, rate, label) {
    cat(sprintf("  Adjustment: %.1f%% of UOC-MP claims moved to Russia (%s)\n\n", 100 * rate, label))
    result <- df %>%
      mutate(
        moved      = round(uoc_mp * rate),
        uoc_adj    = uoc_mp - moved,
        russia_adj = russia + moved,
        uoc_pct    = 100 * uoc_adj / total,
        russia_pct = 100 * russia_adj / total
      )
    for (i in seq_len(nrow(result))) {
      r <- result[i, ]
      cat(sprintf("  %-18s (n=%3d):  UOC-MP %3d->%3d (%4.0f%%)   Russia %3d->%3d (%4.0f%%)\n",
                  as.character(r$juncture), r$total,
                  r$uoc_mp, r$uoc_adj, r$uoc_pct,
                  r$russia, r$russia_adj, r$russia_pct))
    }
    cat("\n")
    invisible(result)
  }

  cat("── Best estimate ──\n")
  best <- adjust(corpus_ta, flip_rate, "best estimate from validation")

  cat("── Pessimistic bound (2x rate) ──\n")
  pessimistic <- adjust(corpus_ta, 2 * flip_rate, "double the validation rate")

  # Summary
  cat("── Interpretation ──\n\n")
  j2_best <- best %>% filter(juncture == "J2: Invasion")
  j2_pess <- pessimistic %>% filter(juncture == "J2: Invasion")

  if (nrow(j2_best) > 0) {
    cat(sprintf("In J2 (invasion), the original UOC-MP share is %.0f%%.\n",
                100 * j2_best$uoc_mp / j2_best$total))
    cat(sprintf("At the best-estimate correction (%.1f%%): UOC-MP %.0f%% vs Russia %.0f%%.\n",
                100 * flip_rate, j2_best$uoc_pct, j2_best$russia_pct))
    cat(sprintf("At the pessimistic bound (%.1f%%): UOC-MP %.0f%% vs Russia %.0f%%.\n",
                200 * flip_rate, j2_pess$uoc_pct, j2_pess$russia_pct))
    cat("\n")

    if (j2_pess$uoc_adj > j2_pess$russia_adj) {
      cat("RESULT: Even at double the estimated error rate, UOC-MP\n")
      cat("remains the dominant threat actor in J2. The bias affects\n")
      cat("the magnitude of the shift, not its direction.\n")
    } else {
      cat("RESULT: At double the error rate, Russia overtakes UOC-MP\n")
      cat("in J2. The direction of the shift is sensitive to bias.\n")
    }
  }

  cat("\n")
  cat("── Limitation ──\n\n")
  cat("The adjustment only corrects in one direction (UOC-MP -> Russia).\n")
  cat(sprintf("The reverse (LLM codes Russia, human says UOC-MP) was %d/%d\n",
              n_reverse, sum(both_sec$llm_threat_actor == "Russia", na.rm = TRUE)))
  cat("in the validation sample. The correction is therefore conservative.\n")

  cat("\n")
  cat(strrep("=", 60), "\n")
  cat("END OF SENSITIVITY CHECKS\n")
  cat(strrep("=", 60), "\n")

  sink()
  cat(sprintf("Report saved to %s\n", sink_file))

  # Also print to console
  report <- readLines(sink_file)
  cat(paste(report, collapse = "\n"))
  cat("\n")

  invisible(list(
    check1_discourse = disc_ta,
    check2_best = best,
    check2_pessimistic = pessimistic,
    flip_rate = flip_rate
  ))
}
