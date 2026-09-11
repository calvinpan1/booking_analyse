# Badge-tooltip exposure from the event files, which the analysis dataset does
# not carry. Writes INPUTS_DIR/subject_tracking.csv (one row per subject with
# tooltip_opened) and INPUTS_DIR/tooltip_cells.csv (subject x weekend with the tooltip opened).
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(readr))

converted <- read_csv(file.path(INPUTS_DIR, "extension_converted.csv"), col_types = cols(.default = col_character()))

tooltip_cells <- converted %>%
  filter(type == "pouce_explanation") %>%
  distinct(participant_code, weekend_number_global = as.integer(cell_index))

tracking <- converted %>%
  distinct(participant_code) %>%
  mutate(tooltip_opened = participant_code %in% tooltip_cells$participant_code)

write_csv(tracking, file.path(INPUTS_DIR, "subject_tracking.csv"))
write_csv(tooltip_cells, file.path(INPUTS_DIR, "tooltip_cells.csv"))
