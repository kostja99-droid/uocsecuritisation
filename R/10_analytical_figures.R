# ──────────────────────────────────────────────────────────
# 10_analytical_figures.R — Deeper analytical visualisations
#
# Builds on the coded data to illustrate:
#   Fig A1: Alluvial — referent object → threat actor → measure
#   Fig A1b: Alluvial split by period (pre/post invasion)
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
  "both"        = "#6b3a8a"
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

  # ── Fig A1: Alluvial — referent → threat actor → measure ──

  cat("\nGenerating Fig A1: Alluvial diagram...\n")

  if (!requireNamespace("ggalluvial", quietly = TRUE)) {
    cat("  Installing ggalluvial...\n")
    install.packages("ggalluvial", repos = "https://cloud.r-project.org")
  }
  library(ggalluvial)

  # Collapse rare categories for legibility
  sec_alluvial <- sec %>%
    mutate(
      ref_clean = case_when(
        referent_object %in% c("state", "nation", "identity") ~ referent_object,
        TRUE ~ "other"
      ),
      ta_clean = case_when(
        threat_actor %in% c("UOC-MP", "Russia") ~ threat_actor,
        TRUE ~ "other"
      ),
      meas_clean = case_when(
        extraordinary_measure %in% c("criminal_enforcement", "ban", "sanction",
                                      "legislative_action", "autocephaly_initiative",
                                      "none") ~ extraordinary_measure,
        TRUE ~ "other"
      )
    )

  alluvial_data <- sec_alluvial %>%
    count(ref_clean, ta_clean, meas_clean) %>%
    rename(freq = n) %>%
    mutate(
      ref_clean = factor(ref_clean,
        levels = c("state", "nation", "identity", "other")),
      ta_clean = factor(ta_clean,
        levels = c("UOC-MP", "Russia", "other")),
      meas_clean = factor(meas_clean,
        levels = c("criminal_enforcement", "ban", "sanction",
                   "legislative_action", "autocephaly_initiative",
                   "none", "other"))
    )

  ALLUVIAL_TA_COLORS <- c(
    "UOC-MP" = "#8B2252", "Russia" = "#2d5a7b", "other" = "#AAAAAA"
  )

  pA1 <- ggplot(alluvial_data,
    aes(axis1 = ref_clean, axis2 = ta_clean,
        axis3 = meas_clean, y = freq)) +
    geom_alluvium(aes(fill = ta_clean), width = 1/5, alpha = 0.65,
                  curve_type = "sigmoid") +
    geom_stratum(width = 1/5, fill = "grey95", color = "grey50", linewidth = 0.3) +
    geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3.2) +
    scale_x_discrete(limits = c("Referent Object", "Threat Actor", "Measure"),
                     expand = c(0.15, 0.05)) +
    scale_fill_manual(values = ALLUVIAL_TA_COLORS) +
    labs(
      title = "Securitisation Pathways",
      subtitle = paste0("Referent object → threat actor → extraordinary measure",
                        " (n = ", sum(alluvial_data$freq), ")"),
      y = "Claims"
    ) +
    theme_thesis() +
    theme(
      axis.text.y = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.title.y = element_blank()
    )

  ggsave(file.path(output_dir, "figA1_alluvial.png"), pA1,
         width = 10, height = 7, dpi = 300, bg = "white")
  cat("  Saved figA1_alluvial.png\n")

  # ── Fig A1b: Alluvial split by period (pre/post invasion) ──

  cat("Generating Fig A1b: Alluvial by period...\n")

  sec_alluvial <- sec_alluvial %>%
    mutate(
      period = case_when(
        year_parsed <= 2021 ~ "Pre-invasion (2018–21)",
        year_parsed >= 2022 ~ "Post-invasion (2022–25)",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(!is.na(period))

  alluvial_period <- sec_alluvial %>%
    count(period, ref_clean, ta_clean, meas_clean) %>%
    rename(freq = n) %>%
    mutate(
      period = factor(period, levels = c(
        "Pre-invasion (2018–21)", "Post-invasion (2022–25)")),
      ref_clean = factor(ref_clean,
        levels = c("state", "nation", "identity", "other")),
      ta_clean = factor(ta_clean,
        levels = c("UOC-MP", "Russia", "other")),
      meas_clean = factor(meas_clean,
        levels = c("criminal_enforcement", "ban", "sanction",
                   "legislative_action", "autocephaly_initiative",
                   "none", "other"))
    )

  pA1b <- ggplot(alluvial_period,
    aes(axis1 = ref_clean, axis2 = ta_clean,
        axis3 = meas_clean, y = freq)) +
    geom_alluvium(aes(fill = ta_clean), width = 1/5, alpha = 0.65,
                  curve_type = "sigmoid") +
    geom_stratum(width = 1/5, fill = "grey95", color = "grey50", linewidth = 0.3) +
    geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 2.8) +
    scale_x_discrete(limits = c("Referent Object", "Threat Actor", "Measure"),
                     expand = c(0.15, 0.05)) +
    scale_fill_manual(values = ALLUVIAL_TA_COLORS) +
    facet_wrap(~ period, scales = "free_y") +
    labs(
      title = "Securitisation Pathways by Period",
      subtitle = "Referent object → threat actor → extraordinary measure",
      y = "Claims"
    ) +
    theme_thesis() +
    theme(
      axis.text.y = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.title.y = element_blank(),
      strip.text = element_text(face = "bold", size = 11)
    )

  ggsave(file.path(output_dir, "figA1b_alluvial_period.png"), pA1b,
         width = 14, height = 7, dpi = 300, bg = "white")
  cat("  Saved figA1b_alluvial_period.png\n")

  # ── Fig A2: Securitisation type by juncture ────────────────

  cat("Generating Fig A2: Securitisation type by juncture...\n")

  sec_dated <- sec

  sectype_data <- sec_dated %>%
    count(juncture, securitisation_type) %>%
    group_by(juncture) %>%
    mutate(
      total = sum(n),
      pct = n / total,
      label = paste0(round(100 * pct), "%")
    ) %>%
    ungroup() %>%
    mutate(securitisation_type = factor(securitisation_type,
      levels = c("material", "both", "ontological")))

  pA2 <- ggplot(sectype_data, aes(x = juncture, y = pct, fill = securitisation_type)) +
    geom_col(width = 0.65, position = "stack") +
    geom_text(aes(label = ifelse(pct >= 0.08, label, "")),
              position = position_stack(vjust = 0.5), size = 3.2, color = "white",
              fontface = "bold") +
    # Add n labels at top
    geom_text(data = sectype_data %>% distinct(juncture, total),
              aes(x = juncture, y = 1.03, label = paste0("n=", total),
                  fill = NULL),
              size = 3, color = "grey40") +
    scale_fill_manual(
      values = SECTYPE_COLORS,
      labels = c("Material", "Both", "Ontological")
    ) +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.08))) +
    labs(
      title = "Securitisation Type Across Junctures",
      subtitle = "Ontological framing fuses with material framing over time",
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
    mutate(extraordinary_measure = factor(extraordinary_measure,
      levels = rev(c("none", "autocephaly_initiative", "legislative_action",
                     "sanction", "ban", "criminal_enforcement",
                     "citizenship_revocation", "dissolution"))))

  pA3 <- ggplot(measure_data, aes(x = juncture, y = pct, fill = extraordinary_measure)) +
    geom_col(width = 0.65, position = "stack") +
    geom_text(aes(label = ifelse(pct >= 0.08, paste0(round(100 * pct), "%"), "")),
              position = position_stack(vjust = 0.5), size = 3, color = "white",
              fontface = "bold") +
    geom_text(data = measure_data %>% distinct(juncture, total),
              aes(x = juncture, y = 1.03, label = paste0("n=", total), fill = NULL),
              size = 3, color = "grey40") +
    scale_fill_manual(values = MEASURE_COLORS) +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.08))) +
    labs(
      title = "Extraordinary Measures Across Junctures",
      subtitle = "From discourse (none) and autocephaly to enforcement and bans",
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
    mutate(pct = n / sum(n)) %>%
    ungroup() %>%
    mutate(threat_actor = factor(threat_actor,
      levels = c("UOC-MP", "Russia", "other", "internal", "none")))

  # Slope/line chart for the two main actors
  ta_main <- ta_data %>%
    filter(threat_actor %in% c("UOC-MP", "Russia"))

  pA4 <- ggplot(ta_main, aes(x = juncture, y = pct, color = threat_actor,
                              group = threat_actor)) +
    geom_line(linewidth = 1.5, alpha = 0.8) +
    geom_point(size = 4) +
    geom_text(aes(label = paste0(round(100 * pct), "%")),
              vjust = -1.2, size = 3.5, fontface = "bold", show.legend = FALSE) +
    scale_color_manual(values = THREAT_COLORS) +
    scale_y_continuous(labels = percent, limits = c(0, 1),
                       expand = expansion(mult = c(0.02, 0.1))) +
    labs(
      title = "Threat Actor Shift Across Junctures",
      subtitle = "Russia dominates pre-invasion discourse; UOC-MP overtakes post-2022",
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
      total = n(),
      counter = sum(is_counter),
      .groups = "drop"
    ) %>%
    filter(!is.na(year_parsed)) %>%
    mutate(
      pct_counter = counter / total,
      label = ifelse(counter > 0, paste0(counter, "/", total), "")
    )

  pA5 <- ggplot(yearly, aes(x = year_parsed)) +
    # Shaded band for counter-discourse presence
    annotate("rect", xmin = 2017.5, xmax = 2021.5,
             ymin = -Inf, ymax = Inf,
             alpha = 0.06, fill = "#D4803A") +
    annotate("text", x = 2019.5, y = max(yearly$pct_counter, na.rm = TRUE) * 0.95,
             label = "Counter-discourse\npresent",
             size = 3, color = "#D4803A", fontface = "italic") +
    annotate("rect", xmin = 2021.5, xmax = 2025.5,
             ymin = -Inf, ymax = Inf,
             alpha = 0.06, fill = "#2d5a7b") +
    annotate("text", x = 2023.5, y = max(yearly$pct_counter, na.rm = TRUE) * 0.95,
             label = "Counter-discourse\nabsent",
             size = 3, color = "#2d5a7b", fontface = "italic") +
    geom_col(aes(y = pct_counter), fill = "#D4803A", width = 0.6, alpha = 0.8) +
    geom_text(aes(y = pct_counter, label = label),
              vjust = -0.5, size = 3.2) +
    scale_x_continuous(breaks = 2018:2025) +
    scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = "Reverse-Direction Securitisation Over Time",
      subtitle = "Share of claims where the Ukrainian state is framed as the threat",
      x = NULL, y = "Share of claims"
    ) +
    theme_thesis()

  ggsave(file.path(output_dir, "figA5_counter_discourse.png"), pA5,
         width = 9, height = 5, dpi = 300, bg = "white")
  cat("  Saved figA5_counter_discourse.png\n")

  # ── Summary ─────────────────────────────────────────────

  cat(sprintf("\nAll analytical figures saved to %s/\n", output_dir))
  cat("Figures: figA1_alluvial, figA1b_alluvial_period, figA2_sectype_juncture,\n")
  cat("         figA3_measure_escalation, figA4_threat_shift, figA5_counter_discourse\n")

  invisible(NULL)
}
