# ──────────────────────────────────────────────────────────
# 09_reclassify_measures.R — Reclassify extraordinary_measure
#
# Inductively derived taxonomy from coder_notes + passage text:
#
#   criminal_enforcement — prosecution, sentencing, arrest,
#       raids, searches, evidence seizure
#   citizenship_revocation — stripping citizenship
#   legislative_action — bills, laws, votes, interpellations
#   autocephaly_initiative — Tomos diplomacy, Constantinople
#   ban — direct prohibition of UOC-MP
#   sanction — RNBO / international sanctions
#   dissolution — organisational dissolution
#   none — no specific action proposed
#
# Usage:
#   source("R/09_reclassify_measures.R")
#   reclassify_measures()              # apply changes
#   reclassify_measures(dry_run=TRUE)  # preview only
# ──────────────────────────────────────────────────────────

contains_any <- function(text, keywords) {
  any(sapply(keywords, function(k) grepl(k, text, fixed = TRUE)))
}

classify_measure <- function(notes, passage, source, current) {
  nl <- tolower(notes)
  pl <- tolower(passage)
  combined <- paste(nl, pl)

  # Preserve clear existing categories
  if (current == "none") return("none")
  if (current == "ban" && (grepl("ban", nl, fixed=TRUE) ||
                           grepl("заборон", pl, fixed=TRUE) ||
                           grepl("law", nl, fixed=TRUE))) return("ban")
  if (current == "dissolution" && (grepl("dissolut", nl, fixed=TRUE) ||
                                    grepl("ліквід", pl, fixed=TRUE))) return("dissolution")

  # Sanction — check early, applies across sources
  if (current == "sanction") return("sanction")
  if (contains_any(nl, c("sanction", "church sanctions"))) return("sanction")

  # SBU: narrow sanction match, citizenship revocation, then criminal_enforcement
  if (source == "sbu_press_release") {
    if (contains_any(nl, c("church sanctions", "sanctions list", "sanctions package")))
      return("sanction")
    if (grepl("санкції рнбо", combined, fixed=TRUE) ||
        grepl("санкцій рнбо", combined, fixed=TRUE))
      return("sanction")
    if (grepl("citizenship", nl, fixed=TRUE) ||
        grepl("громадянств", combined, fixed=TRUE))
      return("citizenship_revocation")
    return("criminal_enforcement")
  }

  # --- Political / parliamentary actions ---

  # Ban (direct prohibition)
  if (contains_any(nl, c("ban ", "banned", "prohibit", "outlaw", "ban bill", "liquidat")))
    return("ban")
  if (contains_any(pl, c("заборон", "ліквідац")))
    return("ban")

  # Autocephaly initiative (Tomos diplomacy, Constantinople process)
  if (contains_any(nl, c("autocephal", "tomos", "canonical",
                          "ecumenical patriarch", "synod")))
    return("autocephaly_initiative")
  if (contains_any(pl, c("автокефал", "томос", "вселенськ")))
    return("autocephaly_initiative")

  # Sanction (RNBO / international sanctions — non-SBU)
  if (grepl("sanction", nl, fixed=TRUE)) return("sanction")
  if (grepl("санкц", pl, fixed=TRUE)) return("sanction")

  # Legislative action (bills, votes, interpellations)
  if (contains_any(nl, c("legislation", "bill", "law ", "legal",
                          "rename", "resolution", "vote",
                          "parliamentary vote", "amend",
                          "interpellation", "inquiry")))
    return("legislative_action")
  if (contains_any(pl, c("закон", "законопроект", "голосуван",
                          "постанов", "перейменуван", "запит")))
    return("legislative_action")

  # Default: no specific extraordinary measure
  return("none")
}

reclassify_measures <- function(
    coded_csv = file.path("output", "llm_coded_full.csv"),
    sec_csv   = file.path("output", "llm_coded_securitising.csv"),
    dry_run   = FALSE
) {
  for (path in c(coded_csv, sec_csv)) {
    if (!file.exists(path)) {
      cat(sprintf("Skipping %s (not found)\n", path))
      next
    }

    cat(sprintf("\n%s: %s\n", ifelse(dry_run, "Previewing", "Reclassifying"), path))

    df <- read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")

    if (!"extraordinary_measure" %in% names(df)) {
      cat("  No extraordinary_measure column — skipping\n")
      next
    }

    sec_rows <- which(df$is_securitising == TRUE | df$is_securitising == "TRUE")
    cat(sprintf("  Securitising rows: %d\n", length(sec_rows)))

    # Before
    old_dist <- table(df$extraordinary_measure[sec_rows], useNA = "always")
    cat("\n  BEFORE:\n")
    print(sort(old_dist[!is.na(names(old_dist))], decreasing = TRUE))

    changes <- 0
    change_log <- list()

    for (i in sec_rows) {
      old_val <- df$extraordinary_measure[i]
      if (is.na(old_val)) old_val <- ""

      new_val <- classify_measure(
        notes   = ifelse(is.na(df$coder_notes[i]), "", df$coder_notes[i]),
        passage = ifelse(is.na(df$passage[i]), "", df$passage[i]),
        source  = ifelse(is.na(df$doc_content_type[i]), "", df$doc_content_type[i]),
        current = old_val
      )

      if (new_val != old_val) {
        changes <- changes + 1
        key <- paste(old_val, "->", new_val)
        change_log[[key]] <- (change_log[[key]] %||% 0L) + 1L
        if (!dry_run) {
          df$extraordinary_measure[i] <- new_val
        }
      }
    }

    # After
    new_dist <- table(df$extraordinary_measure[sec_rows], useNA = "always")
    cat("\n  AFTER:\n")
    print(sort(new_dist[!is.na(names(new_dist))], decreasing = TRUE))

    cat(sprintf("\n  Changes: %d\n", changes))
    if (changes > 0) {
      sorted <- sort(unlist(change_log), decreasing = TRUE)
      for (nm in names(sorted)) {
        cat(sprintf("    %s: %d\n", nm, sorted[[nm]]))
      }
    }

    if (!dry_run && changes > 0) {
      backup <- sub("\\.csv$", "_pre_reclassify.csv", path)
      file.copy(path, backup, overwrite = TRUE)
      cat(sprintf("\n  Backup: %s\n", backup))
      write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8")
      cat(sprintf("  Written: %s\n", path))
    }
  }

  if (dry_run) cat("\nRe-run with dry_run=FALSE to apply changes.\n")
  invisible(NULL)
}
