# Analyses not in the preregistration: belief about the badge, decision time
# over the session, badge-tooltip exposure, coded open answers.
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(readr))

VALUES <- new_values_file("04_exploratory")
df <- read_csv(ANALYSIS_SAMPLE, show_col_types = FALSE)
tracking <- read_csv(file.path(INPUTS_DIR, "subject_tracking.csv"), show_col_types = FALSE)
subjects <- df %>%
  group_by(participant_code) %>%
  summarise(across(c(clutter_high, cue_recognition, belief_thumb_quality, booking_familiarity,
                     noticed_decoy_checkmark, noticed_decoy_badge, choice_process_open,
                     belief_thumb_meaning_open, thumb_use_open, feedback_open), first), .groups = "drop") %>%
  mutate(across(c(cue_recognition, noticed_decoy_checkmark, noticed_decoy_badge), as.logical),
         recognition_correct = cue_recognition & !(noticed_decoy_checkmark | noticed_decoy_badge)) %>%
  left_join(tracking, by = "participant_code")

# --- Individual cue effect (share of cue-eligible choices, visible minus hidden) and the belief item ----
cue_effect <- df %>%
  group_by(participant_code, weekend_number_global) %>%
  summarise(chose_cued = any(listing_chosen & would_be_cued, na.rm = TRUE), cue_visible = first(cued_weekend), .groups = "drop") %>%
  group_by(participant_code) %>%
  summarise(cue_effect = mean(chose_cued[cue_visible]) - mean(chose_cued[!cue_visible]), .groups = "drop")
subjects <- subjects %>% left_join(cue_effect, by = "participant_code")
belief <- subjects %>% filter(!is.na(belief_thumb_quality), !is.na(cue_effect))
ct <- suppressWarnings(cor.test(belief$belief_thumb_quality, belief$cue_effect, method = "spearman"))
write_tex_value("CorrSpearmanBeliefCueEffect", unname(ct$estimate), file = VALUES)
write_tex_value("PvalSpearmanBeliefCueEffect", format_pvalue(ct$p.value), file = VALUES)

# --- Median decision time by block of four choices (the three cities in presentation order) ----
blocks <- df %>%
  distinct(participant_code, weekend_number_global, decision_time_seconds) %>%
  filter(!is.na(decision_time_seconds), decision_time_seconds > 0) %>%
  group_by(block = ceiling(weekend_number_global / 4)) %>%
  summarise(med = median(decision_time_seconds), n = n(), .groups = "drop")
for (i in seq_len(nrow(blocks))) {
  lab <- c("One", "Two", "Three")[blocks$block[i]]
  write_tex_value(paste0("MedianDecisionTimeBlock", lab), blocks$med[i], fmt = "%.0f", file = VALUES)
}

# --- Badge tooltip: subjects who opened it at least once ----------------------------------
write_tex_value("NSubjectsTooltipOpened", sum(subjects$tooltip_opened), fmt = "%d", file = VALUES)

# --- Open answers: keyword coding, shares, and trait contrasts by category -----------------
coded <- code_open_text(subjects)
write_tex_value("NOpenText", nrow(coded), fmt = "%d", file = VALUES)
flags <- c(MeaningReviews = "meaning_reviews", MeaningPlatform = "meaning_platform", MeaningPaid = "meaning_paid",
           MeaningGeneric = "meaning_generic", MeaningValue = "meaning_value", MeaningDontKnow = "meaning_dontknow",
           MeaningOther = "meaning_other", UseNotNoticed = "use_not_noticed", UseNoticedNotUsed = "use_noticed_not_used",
           UseBareNo = "use_bare_no", UseAsSignal = "use_as_signal", UseToClick = "use_to_click", UseUsed = "use_used",
           UseNotUnderstood = "use_not_understood", UseDistrust = "use_distrust", UseNotUsedAny = "use_not_used_any",
           ChoiceLocation = "choice_location", ChoicePrice = "choice_price", ChoiceRating = "choice_rating",
           ChoicePhotos = "choice_photos", ChoiceAmenities = "choice_amenities", ChoiceBadge = "choice_badge",
           FeedbackSlowOrLong = "feedback_slow_or_long", FeedbackPositive = "feedback_positive")
for (lab in names(flags)) {
  write_tex_value(paste0("NOpen", lab), sum(coded[[flags[[lab]]]]), fmt = "%d", file = VALUES)
  write_tex_value(paste0("PctOpen", lab), format_pct(mean(coded[[flags[[lab]]]]), 0), file = VALUES)
}
openers <- coded %>% filter(tooltip_opened)
write_tex_value("NTooltipOpenersCoded", nrow(openers), fmt = "%d", file = VALUES)
for (lab in c("MeaningPaid", "MeaningGeneric")) {
  write_tex_value(paste0("NTooltipOpeners", lab), sum(openers[[flags[[lab]]]]), fmt = "%d", file = VALUES)
}

# Mean or share of a trait among flagged versus other subjects; Wilcoxon or Fisher p-value.
traits <- list(Belief = list(col = "belief_thumb_quality", binary = FALSE, fmt = "%.2f"),
               CueEffect = list(col = "cue_effect", binary = FALSE, fmt = "%.3f"),
               Recognition = list(col = "cue_recognition", binary = TRUE),
               RecognitionCorrect = list(col = "recognition_correct", binary = TRUE))
contrasts <- list(c("MeaningGeneric", "CueEffect"), c("UseUsed", "Belief"), c("UseUsed", "Recognition"),
                  c("MeaningPlatform", "RecognitionCorrect"))
for (pair in contrasts) {
  lab <- pair[1]; tr <- pair[2]; tc <- traits[[tr]]; nm <- paste0("Open", lab, tr)
  v <- coded[[flags[[lab]]]]; y <- coded[[tc$col]]
  ok <- !is.na(v) & !is.na(y)
  if (tc$binary) {
    write_tex_value(paste0("Pct", nm, "Yes"), format_pct(mean(y[ok & v]), 0), file = VALUES)
    write_tex_value(paste0("Pct", nm, "No"), format_pct(mean(y[ok & !v]), 0), file = VALUES)
    p <- tryCatch(fisher.test(table(v[ok], y[ok]))$p.value, error = function(e) NA_real_)
  } else {
    # exact = FALSE: normal approximation, as R < 4.6 did by default under ties
    p <- tryCatch(suppressWarnings(wilcox.test(y[ok & v], y[ok & !v], exact = FALSE)$p.value), error = function(e) NA_real_)
    write_tex_value(paste0("Mean", nm, "Yes"), mean(y[ok & v]), fmt = tc$fmt, file = VALUES)
    write_tex_value(paste0("Mean", nm, "No"), mean(y[ok & !v]), fmt = tc$fmt, file = VALUES)
  }
  write_tex_value(paste0("Pval", nm), if (is.na(p)) "=n/a" else format_pvalue(p), file = VALUES)
  write_tex_value(paste0("Stars", nm), stars_from_pvalue(p), file = VALUES)
}
