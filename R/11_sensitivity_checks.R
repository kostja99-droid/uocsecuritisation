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
library(ggplot2)
library(gridExtra)
library(grid)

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

  juncture_order <- c("J1_autocephaly", "inter_J1_J2",
                       "J2_invasion", "J3_law", "J4_enforcement")
  juncture_labels <- c("J1: Autocephaly", "Interlude",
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

  # ══════════════════════════════════════════════════════════
  # CHECK 2: Model bias adjustment
  # ══════════════════════════════════════════════════════════

  cat("\n\n")
  cat(strrep("=", 60), "\n")
  cat("CHECK 2: MODEL BIAS ADJUSTMENT (UOC-MP/RUSSIA MISATTRIBUTION)\n")
  cat(strrep("=", 60), "\n\n")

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

  cat(strrep("=", 60), "\n")
  cat("END OF SENSITIVITY CHECKS\n")
  cat(strrep("=", 60), "\n")

  sink()
  cat(sprintf("Report saved to %s\n", sink_file))

  # Also print to console
  report <- readLines(sink_file)
  cat(paste(report, collapse = "\n"))
  cat("\n")

  # ── Summary table as PNG ─────────────────────────────────

  # Build a combined table: all sources | discourse only | bias-adjusted | pessimistic
  jlevels <- levels(sec$juncture)

  build_row <- function(j, all_df, disc_df, best_df, pess_df) {
    get_pct <- function(df, actor) {
      r <- df %>% filter(juncture == j, threat_actor == actor)
      if (nrow(r) == 0) return(NA)
      r$share[1]
    }
    get_n <- function(df) {
      r <- df %>% filter(juncture == j)
      if (nrow(r) == 0) return(0)
      r$total[1]
    }
    get_adj <- function(df, col) {
      r <- df %>% filter(juncture == j)
      if (nrow(r) == 0) return(NA)
      r[[col]][1] / r$total[1]
    }

    fmt <- function(val) ifelse(is.na(val), "—", sprintf("%.0f%%", 100 * val))

    data.frame(
      Juncture  = as.character(j),
      n_all     = get_n(all_df),
      UOC_all   = fmt(get_pct(all_df, "UOC-MP")),
      Rus_all   = fmt(get_pct(all_df, "Russia")),
      n_disc    = get_n(disc_df),
      UOC_disc  = fmt(get_pct(disc_df, "UOC-MP")),
      Rus_disc  = fmt(get_pct(disc_df, "Russia")),
      UOC_adj   = fmt(get_adj(best_df, "uoc_adj")),
      Rus_adj   = fmt(get_adj(best_df, "russia_adj")),
      UOC_pess  = fmt(get_adj(pess_df, "uoc_adj")),
      Rus_pess  = fmt(get_adj(pess_df, "russia_adj")),
      stringsAsFactors = FALSE
    )
  }

  tbl_rows <- do.call(rbind, lapply(jlevels, build_row,
                                     all_df = all_ta, disc_df = disc_ta,
                                     best_df = best, pess_df = pessimistic))

  names(tbl_rows) <- c("Juncture",
                        "n", "UOC-MP", "Russia",
                        "n", "UOC-MP", "Russia",
                        "UOC-MP", "Russia",
                        "UOC-MP", "Russia")

  theme_tbl <- ttheme_minimal(
    base_size = 10,
    core = list(
      fg_params = list(fontface = "plain", hjust = 0.5, x = 0.5),
      bg_params = list(fill = c("grey95", "white"), col = "grey80")
    ),
    colhead = list(
      fg_params = list(fontface = "bold", fontsize = 9, hjust = 0.5, x = 0.5),
      bg_params = list(fill = "grey85", col = "grey80")
    ),
    rowhead = list(
      fg_params = list(fontface = "plain", hjust = 0, x = 0.05)
    )
  )

  g_tbl <- tableGrob(tbl_rows, rows = NULL, theme = theme_tbl)

  # Add spanning group headers above the column headers
  # Column indices: 1=Juncture, 2-4=All sources, 5-7=Discourse only,
  #                 8-9=Adjusted, 10-11=Pessimistic
  g_tbl <- gtable::gtable_add_rows(g_tbl, heights = unit(0.7, "cm"), pos = 0)

  span_gp <- gpar(fontface = "bold", fontsize = 10)
  span_bg <- gpar(fill = "grey78", col = "grey80")

  g_tbl <- gtable::gtable_add_grob(g_tbl,
    list(
      rectGrob(gp = span_bg),
      textGrob("All sources", gp = span_gp)
    ), t = 1, l = 2, r = 4, z = c(1, 2))

  g_tbl <- gtable::gtable_add_grob(g_tbl,
    list(
      rectGrob(gp = span_bg),
      textGrob("Discourse only", gp = span_gp)
    ), t = 1, l = 5, r = 7, z = c(1, 2))

  g_tbl <- gtable::gtable_add_grob(g_tbl,
    list(
      rectGrob(gp = span_bg),
      textGrob(sprintf("Adjusted (%.0f%%)", 100 * flip_rate), gp = span_gp)
    ), t = 1, l = 8, r = 9, z = c(1, 2))

  g_tbl <- gtable::gtable_add_grob(g_tbl,
    list(
      rectGrob(gp = span_bg),
      textGrob(sprintf("Pessimistic (%.0f%%)", 200 * flip_rate), gp = span_gp)
    ), t = 1, l = 10, r = 11, z = c(1, 2))

  title_grob <- textGrob(
    "Sensitivity Analysis: Threat-Actor Shares by Juncture",
    gp = gpar(fontface = "bold", fontsize = 13),
    vjust = 0.5
  )
  subtitle_grob <- textGrob(
    sprintf("Misattribution rate: %d/%d (%.1f%%) from validation sample (n = %d agreed-securitising)",
            n_flip, n_llm_uoc, 100 * flip_rate, n_both_sec),
    gp = gpar(fontsize = 9, col = "grey40"),
    vjust = 0.5
  )

  full <- arrangeGrob(
    title_grob, subtitle_grob,
    g_tbl,
    ncol = 1,
    heights = unit(c(1.2, 0.8, nrow(tbl_rows) * 0.6 + 2.2), "cm"),
    padding = unit(0.5, "cm")
  )

  png(file.path(output_dir, "figS1_sensitivity_table.png"),
      width = 11, height = 5, units = "in", res = 300, bg = "white")
  grid.draw(full)
  dev.off()
  cat("Saved figS1_sensitivity_table.png\n")

  invisible(list(
    check1_discourse = disc_ta,
    check2_best = best,
    check2_pessimistic = pessimistic,
    flip_rate = flip_rate
  ))
}
