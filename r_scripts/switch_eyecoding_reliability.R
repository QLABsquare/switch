library(tidyverse)

# set directory to from NAS/switch folder and read the data (ex. switch_040 by DG and KM)

# setup
participant <- "switch_035"
base_dir    <- "/Volumes/data/projects/switch/zoom_recording/coded_results"

setwd(file.path(base_dir, participant))

primary     <- read_csv(paste0(participant, "_eyedirection.csv"), show_col_types = FALSE)  # DG
reliability  <- read_csv(paste0(participant, "_eyedirection_reliability.csv"), show_col_types = FALSE) # DB

# ---------------------------------------------------
# what codes are actually in the data?
cat("\n--- Codes present ---\n")
cat("Primary:    ", paste(sort(unique(primary$LookCode)), collapse = ", "), "\n")
cat("Reliability:", paste(sort(unique(reliability$LookCode)), collapse = ", "), "\n")

# ---------------------------------------------------
# do the two coders cover the same video files? which file are missing in each codings?
only_primary     <- setdiff(unique(primary$File), unique(reliability$File))
only_reliability <- setdiff(unique(reliability$File), unique(primary$File))

cat("\n--- File coverage ---\n")
if (length(only_primary) == 0 && length(only_reliability) == 0) {
  cat("Both coders cover the same", length(unique(primary$File)), "files.\n")
} else {
  if (length(only_primary) > 0)
    cat("In primary only:    ", paste(only_primary, collapse = ", "), "\n")
  if (length(only_reliability) > 0)
    cat("In reliability only:", paste(only_reliability, collapse = ", "), "\n")
}

# ---------------------------------------------------
# merge on File + Frame (no code filtering yet)
merged_all <- inner_join(
  primary     %>% select(File, Frame, LookCode) %>% rename(Code_Primary     = LookCode),
  reliability %>% select(File, Frame, LookCode) %>% rename(Code_Reliability = LookCode),
  by = c("File", "Frame")
)

cat("\n--- Frame matching ---\n")
cat(sprintf("Primary frames:     %d\n", nrow(primary)))
cat(sprintf("Reliability frames: %d\n", nrow(reliability)))
cat(sprintf("Matched frames:     %d (%.1f%% of primary)\n",
            nrow(merged_all), 100 * nrow(merged_all) / nrow(primary)))

# ---------------------------------------------------
# parse phase and trial type out of the filename
merged_all <- merged_all %>%
  mutate(
    Phase     = str_extract(File, "baseline|phase_one|phase_two"),
    TrialType = str_extract(File, "training|test")
  )

unparsed <- merged_all %>% filter(is.na(Phase) | is.na(TrialType)) %>% distinct(File)
if (nrow(unparsed) > 0) {
  cat("\nWARNING: could not parse phase/trial type from:\n")
  cat(paste(" ", unparsed$File, collapse = "\n"), "\n")
}

# ---------------------------------------------------
# Agreement 1: all codes
# Every matched frame counts. Disagreements about *whether* the child
# looked (e.g. Left vs Away) are scored as disagreements, not dropped.
pct_agree_all <- mean(merged_all$Code_Primary == merged_all$Code_Reliability) * 100

# ---------------------------------------------------
# Agreement 2: Left/Right
# Keep frames where EITHER coder called a direction (| not &), so
# one-sided direction calls still count against agreement.
merged_lr <- merged_all %>%
  filter(Code_Primary %in% c("Left", "Right") | Code_Reliability %in% c("Left", "Right"))

pct_agree_lr <- mean(merged_lr$Code_Primary == merged_lr$Code_Reliability) * 100

cat("\n--- Agreement ---\n")
cat(sprintf("All codes:         %.2f%%  (n = %d)\n", pct_agree_all, nrow(merged_all)))
cat(sprintf("Left/Right frames: %.2f%%  (n = %d)\n", pct_agree_lr,  nrow(merged_lr)))

# ---------------------------------------------------
# agreement by phase and trial type
by_cell <- merged_all %>%
  group_by(Phase, TrialType) %>%
  summarise(
    N              = n(),
    Pct_Agree_All  = mean(Code_Primary == Code_Reliability) * 100,
    N_LR           = sum(Code_Primary %in% c("Left", "Right") |
                           Code_Reliability %in% c("Left", "Right")),
    Pct_Agree_LR   = mean(Code_Primary[Code_Primary %in% c("Left", "Right") |
                                         Code_Reliability %in% c("Left", "Right")] ==
                            Code_Reliability[Code_Primary %in% c("Left", "Right") |
                                               Code_Reliability %in% c("Left", "Right")]) * 100,
    .groups = "drop"
  )

cat("\n--- By phase and trial type ---\n")
print(by_cell, n = Inf)

# ---------------------------------------------------
# where are the disagreements?
disagreements <- merged_all %>%
  filter(Code_Primary != Code_Reliability) %>%
  count(Code_Primary, Code_Reliability, sort = TRUE)

cat("\n--- Disagreement patterns ---\n")
print(disagreements, n = Inf)
