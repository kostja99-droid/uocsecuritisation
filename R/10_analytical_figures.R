# ──────────────────────────────────────────────────────────
# 10_analytical_figures.R — Deeper analytical visualisations
#
# Builds on the coded data to illustrate:
#   Fig A1: Alluvial — referent → threat actor → measure
#   Fig A1b: Top securitisation pathways by juncture
#   Fig A2: Securitisation type composition by juncture
#   Fig A3: Measure escalation across junctures
#   Fig A4: Threat actor shift (bump/slope chart)
#   Fig A5: Counter-discourse timeline
#
# Dependencies: ggplot2, dplyr, tidyr, ggalluvial, scales
#   install.packages("ggalluvial")  # if not already installed
#
# Usage:
#   source("R/10_analytical_figures.R")
#   generate_analytical_figures()
# ──────────────────────────────────────────────────────────

library(dplyr)
library(ggplot2)
library(tidyr)
library(scales)

# ── Shared theme (matches 06_figures.R) ───────────────────

theme_thesis <- function() {
  theme_minimal(base_size = 12, base_family = "sans") +
    theme(
      plot.title = element_text(face = "bold", size = 13, margin = margin(b = 8)),
      plot.subtitle = element_text(color = "grey40", size = 10, margin = margin(b = 12)),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.title = element_text(size = 10),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.margin = margin(15, 15, 15, 15)
    )
}

# ── Juncture assignment ──────────────────────────────────

assign_juncture <- function(year, doc_content_type) {
  case_when(
    year %in% c(2018, 2019)  ~ "J1: Autocephaly\n(2018–19)",
    year %in% c(2020, 2021)  ~ "Interlude\n(2020–21)",
    year %in% c(2022, 2023)  ~ "J2: Invasion\n(2022–23)",
    year == 2024             ~ "J3: Ban Law\n(2024)",
    year == 2025             ~ "J4: Enforcement\n(2025)",
    TRUE                     ~ NA_character_
  )
}

JUNCTURE_ORDER <- c(
  "J1: Autocephaly\n(2018–19)",
  "Interlude\n(2020–21)",
  "J2: Invasion\n(2022–23)",
  "J3: Ban Law\n(2024)",
  "J4: Enforcement\n(2025)"
)

# ── Colour palettes ──────────────────────────────────────

MEASURE_COLORS <- c(
  "criminal_enforcement"  = "#8B2252",
  "ban"                   = "#D4553A",
  "sanction"              = "#D4803A",
  "legislative_action"    = "#C4A83A",
  "autocephaly_initiative"= "#4A9E6D",
  "citizenship_revocation"= "#6B3A8A",
  "dissolution"           = "#3A6B8A",
  "none"                  = "#AAAAAA"
)

SECTYPE_COLORS <- c(
  "material"    = "#2d5a7b",
  "ontological" = "#d4803a",
  "both"        = "#C0392B"
)

THREAT_COLORS <- c(
  "UOC-MP"   = "#8B2252",
  "Russia"   = "#2d5a7b",
  "other"    = "#AAAAAA",
  "internal" = "#D4803A",
  "none"     = "#CCCCCC"
)

REFOBJ_COLORS <- c(
  "state"    = "#2d5a7b",
  "nation"   = "#4A9E6D",
  "identity" = "#d4803a",
  "other"    = "#AAAAAA",
  "faith"    = "#6b3a8a"
)

# ── Main function ─────────────────────────────────────────

generate_analytical_figures <- function(
    output_dir = file.path("output", "figures"),
    year_min = 2018
) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  sec_raw <- read.csv("output/llm_coded_securitising.csv", stringsAsFactors = FALSE)

  # Parse year from doc_date where year field is NA
  sec_raw <- sec_raw %>%
    mutate(
      year_parsed = case_when(
        !is.na(year) & year != "NA" & year != "" ~ as.integer(year),
        !is.na(doc_date) & doc_date != "NA" & nchar(doc_date) >= 4
          ~ as.integer(substr(doc_date, 1, 4)),
        TRUE ~ NA_integer_
      )
    )

  # Filter to thesis scope
  sec <- sec_raw %>%
    filter(is.na(year_parsed) | year_parsed >= year_min)

  # Assign junctures
  sec <- sec %>%
    mutate(juncture = assign_juncture(year_parsed, doc_content_type))

  # Drop rows that don't fall into any juncture
  sec <- sec %>% filter(!is.na(juncture))

  sec$juncture <- factor(sec$juncture, levels = JUNCTURE_ORDER)

  cat(sprintf("Loaded %d securitising rows (%d with juncture assignment)\n",
              nrow(sec_raw), nrow(sec)))

  # ── Fig A1: Alluvial diagrams ──

  cat("\nGenerating Fig A1: Alluvial diagrams...\n")

  if (!requireNamespace("ggalluvial", quietly = TRUE)) {
    cat("  Installing ggalluvial...\n")
    install.packages("ggalluvial", repos = "https://cloud.r-project.org")
  }
  library(ggalluvial)

  ALLUVIAL_TA_COLORS <- c(
    "UOC-MP" = "#8B2252", "Russia" = "#2d5a7b", "Other" = "#AAAAAA"
  )

  # Human-readable labels
  label_referent <- c(
    "state" = "State", "nation" = "Nation",
    "identity" = "Identity", "other" = "Other", "faith" = "Faith"
  )
  label_measure <- c(
    "criminal_enforcement" = "Criminal\nenforcement",
    "ban" = "Ban",
    "sanction" = "Sanction",
    "legislative_action" = "Legislative\naction",
    "autocephaly_initiative" = "Autocephaly\ninitiative",
    "none" = "None",
    "citizenship_revocation" = "Citizenship\nrevocation",
    "dissolution" = "Dissolution"
  )

  MEAS_LEVELS <- c("Criminal\nenforcement", "Ban", "Sanction",
                    "Legislative\naction", "Autocephaly\ninitiative",
                    "None", "Citizenship\nrevocation",
                    "Dissolution")
  REF_LEVELS <- c("State", "Nation", "Identity", "Other", "Faith")

  # ── Alluvial data prep ──
  # Left axis: 4 referent categories (faith merged into Other)
  # Middle axis: 3 threat actor categories
  # Right axis: 4 measure categories (smaller measures grouped)
  sec_alluvial <- sec %>%
    mutate(
      ta_label = case_when(
        threat_actor %in% c("UOC-MP", "Russia") ~ threat_actor,
        TRUE ~ "Other"
      ),
      ref_label = case_when(
        referent_object == "state"    ~ "State",
        referent_object == "nation"   ~ "Nation",
        referent_object == "identity" ~ "Identity",
        TRUE                          ~ "Other"
      ),
      meas_label = case_when(
        extraordinary_measure == "criminal_enforcement" ~ "Criminal\nenforcement",
        extraordinary_measure == "none"                 ~ "None",
        extraordinary_measure == "autocephaly_initiative" ~ "Autocephaly\ninitiative",
        TRUE ~ "Other\nmeasures"
      )
    )

  alluvial_data <- sec_alluvial %>%
    count(ref_label, ta_label, meas_label, name = "freq")

  # Factor order: bottom-to-top in ggalluvial. Align dominant flows so they
  # run straight across — State→UOC-MP→Criminal enforcement at the bottom,
  # Russia-linked measures in the middle, tiny categories at the top.
  alluvial_data <- alluvial_data %>%
    mutate(
      ref_label  = factor(ref_label,
        levels = c("State", "Other", "Nation", "Identity")),
      ta_label   = factor(ta_label,
        levels = c("UOC-MP", "Russia", "Other")),
      meas_label = factor(meas_label,
        levels = c("Criminal\nenforcement", "None",
                   "Autocephaly\ninitiative", "Other\nmeasures"))
    )

  pA1 <- ggplot(alluvial_data,
    aes(axis1 = ref_label, axis2 = ta_label,
        axis3 = meas_label, y = freq)) +
    geom_alluvium(aes(fill = ta_label), width = 1/4, alpha = 0.55,
                  color = NA, curve_type = "sigmoid") +
    geom_stratum(width = 1/4, fill = "grey97", color = "grey40",
                 linewidth = 0.4) +
    geom_text(stat = "stratum", aes(label = after_stat(stratum)),
              size = 3.2, lineheight = 0.85, fontface = "bold") +
    scale_x_discrete(
      limits = c("Referent Object", "Threat Actor", "Measure"),
      expand = c(0.18, 0.05)) +
    scale_fill_manual(values = ALLUVIAL_TA_COLORS, name = "Threat Actor") +
    labs(
      title = "Securitisation Pathways",
      subtitle = paste0(
        "Referent object → threat actor → extraordinary measure",
        "  (n = ", sum(alluvial_data$freq), ";\n",
        "'Other measures' = ban, sanction, legislative action, ",
        "citizenship revocation, dissolution)"),
      y = NULL
    ) +
    theme_thesis() +
    theme(
      axis.text.y     = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.title.y    = element_blank(),
      panel.border    = element_blank(),
      legend.title    = element_text(face = "bold", size = 10),
      plot.subtitle   = element_text(size = 9, color = "grey40")
    )

  ggsave(file.path(output_dir, "figA1_alluvial.png"), pA1,
         width = 11, height = 6.5, dpi = 300, bg = "white")
  cat("  Saved figA1_alluvial.png\n")

  # ── Fig A1b: Top securitisation pathways by juncture ──

  cat("Generating Fig A1b: Pathways by juncture...\n")

  pathway_data <- sec %>%
    filter(!is.na(year_parsed)) %>%
    mutate(
      ta_clean = case_when(
        threat_actor %in% c("UOC-MP", "Russia") ~ threat_actor,
        TRUE ~ "Other"
      ),
      pathway = paste0(
        recode(referent_object, !!!label_referent), " → ",
        ta_clean, " → ",
        gsub("\n", " ", recode(extraordinary_measure, !!!label_measure))
      )
    )

  top_paths <- pathway_data %>%
    count(pathway, sort = TRUE) %>%
    slice_head(n = 6) %>%
    pull(pathway)

  pathway_juncture <- pathway_data %>%
    mutate(pathway = ifelse(pathway %in% top_paths, pathway, "Other pathways")) %>%
    count(juncture, pathway) %>%
    group_by(juncture) %>%
    mutate(pct = n / sum(n), total = sum(n), reliable = sum(n) >= 15) %>%
    ungroup()

  path_order <- c(top_paths, "Other pathways")
  pathway_juncture$pathway <- factor(pathway_juncture$pathway,
    levels = rev(path_order))

  # Distinct colours spread across the spectrum
  PATHWAY_COLORS <- c(
    "Other pathways" = "#CCCCCC",
    setNames(
      c("#8B2252", "#E67E22", "#2ECC71", "#2d5a7b", "#9B59B6", "#E74C3C"),
      top_paths
    )
  )

  pA1b <- ggplot(pathway_juncture,
    aes(x = juncture, y = pct, fill = pathway)) +
    geom_col(aes(alpha = reliable), width = 0.65, position = "stack") +
    scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.35), guide = "none") +
    geom_text(aes(label = ifelse(pct >= 0.08, paste0(round(100 * pct), "%"), "")),
              position = position_stack(vjust = 0.5),
              size = 2.8, color = "white", fontface = "bold") +
    geom_text(data = pathway_juncture %>% distinct(juncture, total, reliable),
              aes(x = juncture, y = 1.03, label = paste0("n=", total),
                  fill = NULL, color = reliable),
              size = 3, fontface = "plain", show.legend = FALSE) +
    scale_color_manual(values = c("TRUE" = "grey40", "FALSE" = "grey70")) +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.08))) +
    scale_fill_manual(values = PATHWAY_COLORS,
                      guide = guide_legend(ncol = 1, reverse = TRUE)) +
    labs(
      title = "Dominant Securitisation Pathways Across Junctures",
      subtitle = "Top 6 referent → threat actor → measure combinations (faded: n < 15)",
      x = NULL, y = "Share of securitising claims",
      fill = "Pathway"
    ) +
    theme_thesis() +
    theme(
      legend.position = "right",
      legend.text = element_text(size = 8),
      legend.title = element_text(face = "bold", size = 10)
    )

  ggsave(file.path(output_dir, "figA1b_pathways_juncture.png"), pA1b,
         width = 12, height = 6.5, dpi = 300, bg = "white")
  cat("  Saved figA1b_pathways_juncture.png\n")

  # ── Fig A2: Securitisation type by juncture ────────────────

  cat("Generating Fig A2: Securitisation type by juncture...\n")

  sec_dated <- sec

  sectype_data <- sec_dated %>%
    count(juncture, securitisation_type) %>%
    group_by(juncture) %>%
    mutate(
      total = sum(n),
      pct = n / total,
      label = paste0(round(100 * pct), "%"),
      reliable = total >= 15
    ) %>%
    ungroup() %>%
    mutate(securitisation_type = factor(securitisation_type,
      levels = c("material", "both", "ontological")))

  pA2 <- ggplot(sectype_data, aes(x = juncture, y = pct, fill = securitisation_type)) +
    geom_col(aes(alpha = reliable), width = 0.65, position = "stack") +
    scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.35), guide = "none") +
    geom_text(aes(label = ifelse(pct >= 0.08, label, "")),
              position = position_stack(vjust = 0.5), size = 3.2, color = "white",
              fontface = "bold") +
    geom_text(data = sectype_data %>% distinct(juncture, total, reliable),
              aes(x = juncture, y = 1.03, label = paste0("n=", total),
                  fill = NULL, color = reliable),
              size = 3, fontface = "plain", show.legend = FALSE) +
    scale_color_manual(values = c("TRUE" = "grey40", "FALSE" = "grey70")) +
    scale_fill_manual(
      values = SECTYPE_COLORS,
      labels = c("Material", "Both", "Ontological")
    ) +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.08))) +
    labs(
      title = "Securitisation Type Across Junctures",
      subtitle = "Ontological framing fuses with material framing over time (faded: n < 15)",
      x = NULL, y = "Share of securitising claims"
    ) +
    theme_thesis()

  ggsave(file.path(output_dir, "figA2_sectype_juncture.png"), pA2,
         width = 9, height = 5.5, dpi = 300, bg = "white")
  cat("  Saved figA2_sectype_juncture.png\n")

  # ── Fig A3: Measure escalation across junctures ────────────

  cat("Generating Fig A3: Measure escalation...\n")

  measure_data <- sec %>%
    count(juncture, extraordinary_measure) %>%
    group_by(juncture) %>%
    mutate(pct = n / sum(n), total = sum(n)) %>%
    ungroup() %>%
    mutate(
      extraordinary_measure = factor(extraordinary_measure,
        levels = rev(c("none", "autocephaly_initiative", "legislative_action",
                       "sanction", "ban", "criminal_enforcement",
                       "citizenship_revocation", "dissolution"))),
      reliable = total >= 15
    )

  pA3 <- ggplot(measure_data, aes(x = juncture, y = pct, fill = extraordinary_measure)) +
    geom_col(aes(alpha = reliable), width = 0.65, position = "stack") +
    scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.35), guide = "none") +
    geom_text(aes(label = ifelse(pct >= 0.08, paste0(round(100 * pct), "%"), "")),
              position = position_stack(vjust = 0.5), size = 3, color = "white",
              fontface = "bold") +
    geom_text(data = measure_data %>% distinct(juncture, total, reliable),
              aes(x = juncture, y = 1.03, label = paste0("n=", total), fill = NULL,
                  color = reliable),
              size = 3, fontface = "plain", show.legend = FALSE) +
    scale_color_manual(values = c("TRUE" = "grey40", "FALSE" = "grey70")) +
    scale_fill_manual(values = MEASURE_COLORS) +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.08))) +
    labs(
      title = "Extraordinary Measures Across Junctures",
      subtitle = "From discourse (none) and autocephaly to enforcement and bans (faded: n < 15)",
      x = NULL, y = "Share of securitising claims"
    ) +
    theme_thesis() +
    guides(fill = guide_legend(nrow = 2))

  ggsave(file.path(output_dir, "figA3_measure_escalation.png"), pA3,
         width = 10, height = 6, dpi = 300, bg = "white")
  cat("  Saved figA3_measure_escalation.png\n")

  # ── Fig A4: Threat actor shift across junctures ────────────

  cat("Generating Fig A4: Threat actor shift...\n")

  ta_data <- sec_dated %>%
    count(juncture, threat_actor) %>%
    group_by(juncture) %>%
    mutate(pct = n / sum(n), total = sum(n), reliable = total >= 15) %>%
    ungroup() %>%
    mutate(threat_actor = factor(threat_actor,
      levels = c("UOC-MP", "Russia", "other", "internal", "none")))

  # Slope/line chart for the two main actors
  ta_main <- ta_data %>%
    filter(threat_actor %in% c("UOC-MP", "Russia"))

  ta_n_labels <- ta_data %>% distinct(juncture, total, reliable)

  pA4 <- ggplot(ta_main, aes(x = juncture, y = pct, color = threat_actor,
                              group = threat_actor)) +
    geom_line(aes(alpha = reliable), linewidth = 1.5) +
    geom_point(aes(alpha = reliable), size = 4) +
    scale_alpha_manual(values = c("TRUE" = 0.8, "FALSE" = 0.3), guide = "none") +
    geom_text(aes(label = paste0(round(100 * pct), "%")),
              vjust = -1.2, size = 3.5, fontface = "bold", show.legend = FALSE) +
    geom_text(data = ta_n_labels,
              aes(x = juncture, y = -0.04, label = paste0("n=", total)),
              color = ifelse(ta_n_labels$reliable, "grey40", "grey70"),
              size = 3, inherit.aes = FALSE, show.legend = FALSE) +
    scale_color_manual(values = THREAT_COLORS) +
    scale_y_continuous(labels = percent, limits = c(-0.08, 1),
                       expand = expansion(mult = c(0.02, 0.1))) +
    labs(
      title = "Threat Actor Shift Across Junctures",
      subtitle = "Russia dominates pre-invasion discourse; UOC-MP overtakes post-2022 (faded: n < 15)",
      x = NULL, y = "Share of securitising claims"
    ) +
    theme_thesis()

  ggsave(file.path(output_dir, "figA4_threat_shift.png"), pA4,
         width = 9, height = 5.5, dpi = 300, bg = "white")
  cat("  Saved figA4_threat_shift.png\n")

  # ── Fig A5: Counter-discourse timeline ─────────────────────

  cat("Generating Fig A5: Counter-discourse timeline...\n")

  # Yearly breakdown: total claims vs reverse-direction claims
  yearly <- sec_dated %>%
    mutate(is_counter = threat_actor %in% c("other", "internal")) %>%
    group_by(year_parsed) %>%
    summarise(
      total = dplyr::n(),
      counter = sum(is_counter),
      .groups = "drop"
    ) %>%
    filter(!is.na(year_parsed)) %>%
    mutate(
      pct_counter = counter / total,
      reliable = total >= 15,
      label = paste0(counter, "/", total)
    )

  y_max <- max(yearly$pct_counter, na.rm = TRUE)
  label_y <- y_max * 0.92

  pA5 <- ggplot(yearly, aes(x = year_parsed)) +
    annotate("rect", xmin = 2017.5, xmax = 2021.5,
             ymin = -Inf, ymax = Inf,
             alpha = 0.06, fill = "#D4803A") +
    annotate("text", x = 2019.5, y = label_y,
             label = "Counter-discourse\npresent",
             size = 3, color = "#D4803A", fontface = "italic") +
    annotate("rect", xmin = 2021.5, xmax = 2025.5,
             ymin = -Inf, ymax = Inf,
             alpha = 0.06, fill = "#2d5a7b") +
    annotate("text", x = 2023.5, y = label_y,
             label = "Counter-discourse\nabsent",
             size = 3, color = "#2d5a7b", fontface = "italic") +
    geom_col(aes(y = pct_counter, alpha = reliable),
             fill = "#D4803A", width = 0.6) +
    scale_alpha_manual(values = c("TRUE" = 0.8, "FALSE" = 0.3), guide = "none") +
    geom_text(aes(y = pct_counter, label = label,
                  fontface = ifelse(reliable, "plain", "italic")),
              vjust = -0.5, size = 3.2,
              color = ifelse(yearly$reliable, "black", "grey50")) +
    scale_x_continuous(breaks = 2018:2025) +
    scale_y_continuous(labels = percent,
                       expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = "Reverse-Direction Securitisation Over Time",
      subtitle = "Share of claims where the Ukrainian state is framed as the threat (faded bars: n < 15)",
      x = NULL, y = "Share of claims"
    ) +
    theme_thesis()

  ggsave(file.path(output_dir, "figA5_counter_discourse.png"), pA5,
         width = 9, height = 5, dpi = 300, bg = "white")
  cat("  Saved figA5_counter_discourse.png\n")

  # ── Summary ─────────────────────────────────────────────

  cat(sprintf("\nAll analytical figures saved to %s/\n", output_dir))
  cat("Figures: figA1_alluvial, figA1b_pathways_juncture, figA2_sectype_juncture,\n")
  cat("         figA3_measure_escalation, figA4_threat_shift, figA5_counter_discourse\n")

  invisible(NULL)
}
