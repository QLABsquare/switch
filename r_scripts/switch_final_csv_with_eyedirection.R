# This document combines gorilla csv with handed coded eye movement data
# First written on May 19,2026 by Heesu Yun
# Edited on Aug 18, 2026 to change the column name from TestingTime to phase and TrialOrder to trial_number to make it identical to clicking final csvs and reordered the trial_number 

library(tidyverse)

################################################################################
#1. Set directories
audio_dir <- "/Volumes/data/projects/switch/gorilla_csv/clean_csv_with_audio"
eye_dir   <- "/Volumes/data/projects/switch/zoom_recording/coded_results"
out_dir   <- "/Volumes/data/projects/switch/gorilla_csv/final_csv_for_eyemovement_analysis"

# remove leading zeros from audio files (e.g. "037" -> "37") to match with coded results csvs 
strip_zero <- function(x) sub("^0+", "", x)

phase_levels <- c("baseline", "phase1_training", "phase1_test",             
                  "phase2_training", "phase2_test")                          


# create final csv file that combines gorilla csv and eyecoding csv for
# 9-10 yo participants, whose eyecoding is complete

ids <- c("093")
audio_files <- file.path(audio_dir, paste0("switch_", ids, "_clean_w_audio.csv"))

for (af in audio_files) {
  id <- gsub(".*switch_(.+)_clean_w_audio\\.csv", "\\1", basename(af))
  eye_file <- file.path(eye_dir, paste0("switch_", id),
                        paste0("switch_", id, "_eyedirection.csv"))
  
  if (!file.exists(eye_file)) { message("Skipping ", id); next }
  
  audio <- read_csv(af, show_col_types = FALSE) %>%
    filter(!grepl("^Filler", audio, ignore.case = TRUE)) %>%
    mutate(File = strip_zero(File))
  
  eye <- read_csv(eye_file, show_col_types = FALSE) %>%
    mutate(File = strip_zero(File),
           Time_sec = Frame / 25)
  
  merged <- left_join(eye, audio, by = "File") %>%
    filter(!is.na(audio)) %>%
    mutate(
      LookTarget = case_when(
        LookCode == "Right" & grepl("right", target_animal_loc, ignore.case = TRUE) ~ "TA",
        LookCode == "Right" & grepl("right", target_inst_loc,   ignore.case = TRUE) ~ "TI",
        LookCode == "Left"  & grepl("left",  target_animal_loc, ignore.case = TRUE) ~ "TA",
        LookCode == "Left"  & grepl("left",  target_inst_loc,   ignore.case = TRUE) ~ "TI",
        TRUE ~ LookCode
      ),
      Subject = id,
      phase = case_when(                                                    
        grepl("baseline_test",      File, ignore.case = TRUE) ~ "baseline",        
        grepl("phase_one_training", File, ignore.case = TRUE) ~ "phase1_training", 
        grepl("phase_one_test",     File, ignore.case = TRUE) ~ "phase1_test",      
        grepl("phase_two_training", File, ignore.case = TRUE) ~ "phase2_training", 
        grepl("phase_two_test",     File, ignore.case = TRUE) ~ "phase2_test",      
        TRUE ~ NA_character_
      ),
      phase = factor(phase, levels = phase_levels),                         
      raw_trial = as.integer(gsub(".*_(\\d+)$", "\\1", File)),            
      Time = Time_sec - verb_onset
    ) %>%
    arrange(phase, raw_trial, Frame) %>%                             
    group_by(phase) %>%                                                     
    mutate(trial_number = dense_rank(raw_trial)) %>%                       
    ungroup() %>%                                                        
    mutate(
      phase    = as.character(phase),                                
      Is_start = !duplicated(File)                                        
    ) %>%
    select(Subject, phase, trial_number,                                   
           everything(),
           -File, -Frame, -Coder, -raw_trial)                            
  
  write_csv(merged, file.path(out_dir, paste0("switch_", id, "_final_w_eyemovement.csv")))
  message("Done: ", id, " (", nrow(merged), " rows)")
}
