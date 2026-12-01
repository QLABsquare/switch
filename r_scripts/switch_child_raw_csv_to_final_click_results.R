# This document converts raw Gorilla csv file to clean csv file for offline behavior (clicking) analysis
# First written on January 7,2026 and edited on February 24, 2026 by Heesu Yun
# Added code to add training clicking results for both phase 1 and 2

library(dplyr)

################################################################################
#1. Set path to where all csv files are located (now it's set to Qlab NAS switch folder)
setwd("/Volumes/data/projects/switch/gorilla_csv/raw_csv")

#2. Read Gorilla csv and only keep columns needed
                   ## change participant ID ##
raw_csv <- read.csv("switch_104.csv")
raw_csv <- raw_csv %>% select(Participant.Public.ID,Trial.Number,
                              Screen,Response.Type,Response, Spreadsheet..training_audio,
                              Spreadsheet..right_image,Spreadsheet..left_image,
                              ,Spreadsheet..test_audio, Spreadsheet..top_right_image,Spreadsheet..top_left_image,
                              Spreadsheet..bottom_left_image, Spreadsheet..bottom_right_image)

#3. Only keep rows with click response for test trials (remove practices and fillers) 
raw_csv <- raw_csv %>% filter(Response.Type == "response")
raw_csv <- raw_csv %>% filter(!Screen %in% c("test_practice_choice", "phase1_practice"))
raw_csv <- raw_csv %>% filter(!grepl("^Fillers_", Spreadsheet..test_audio))

#4. Remove unnecessary columns, rename the columns
raw_csv <- raw_csv[, -4]
names(raw_csv) <- c("participant_ID", "trial_number", "phase", "click", "training_audio", "right_image", "left_image", "test_audio",
                    "top_right_image", "top_left_image","bottom_left_image", "bottom_right_image")

#5. Changed click values from position to real png files
raw_csv$click <- trimws(as.character(raw_csv$click))
raw_csv$click <- raw_csv[cbind(seq_len(nrow(raw_csv)),
                               match(raw_csv$click, names(raw_csv)))]

#6. Add test time points per each phase and test trials
phase_levels <- c("baseline", "phase1_training", "phase1_test",
                  "phase2_training", "phase2_test")

raw_csv <- raw_csv %>%
  mutate(phase = case_when(
    phase == "baseline_test_choice" ~ "baseline",
    phase == "phase1_tests_choice"  ~ "phase1_test",
    phase %in% c("phase2_test_choice", "phase2_tests_choice") ~ "phase2_test",
    TRUE ~ phase
  )) %>%
  mutate(phase = factor(phase, levels = phase_levels)) %>%
  group_by(participant_ID, phase) %>%
  arrange(trial_number, .by_group = TRUE) %>%
  mutate(trial_number = row_number()) %>%
  ungroup() %>%
  arrange(participant_ID, phase, trial_number)

################################################################################

#7. Read and merge target csv with the raw_csv
                       ## change answer spreadsheet based on the participant's spreadsheet
target_csv <- read.csv("with_pat_knock_on_w_target.csv")
target_csv <- target_csv %>%
  select(test_audio, training_audio, target_animal, target_instrument,
         distractor_animal, distractor_instrument, verb, cueType) %>%
  filter(verb != "")

raw_csv$audio    <- ifelse(raw_csv$test_audio == "" | is.na(raw_csv$test_audio),
                           raw_csv$training_audio, raw_csv$test_audio)
target_csv$audio <- ifelse(target_csv$test_audio == "" | is.na(target_csv$test_audio),
                           target_csv$training_audio, target_csv$test_audio)

target_csv <- target_csv %>% select(-test_audio, -training_audio)

raw_csv <- raw_csv %>% left_join(target_csv, by = "audio")

raw_csv$age <- 	10.255 ## change this for each participant

#8. Reorder the columns 
clean_csv <- raw_csv[, c("participant_ID","age","phase","trial_number","verb","cueType",
                         "top_right_image","top_left_image","bottom_left_image","bottom_right_image",
                         "left_image","right_image",
                         "target_animal","target_instrument",
                         "distractor_animal","distractor_instrument","click")]

clean_csv$participant_ID <- sprintf("switch_%03d", clean_csv$participant_ID)

#9. Assign click to TA (target animal) / TI (target instrument) / DA (distractor animal) / DI (distractor instrument)
clean_csv$clickToTA <- as.integer(clean_csv$click == clean_csv$target_animal)
clean_csv$clickToTI <- as.integer(clean_csv$click == clean_csv$target_instrument)
clean_csv$clickToDA <- as.integer(clean_csv$click == clean_csv$distractor_animal)
clean_csv$clickToDI <- as.integer(clean_csv$click == clean_csv$distractor_instrument)
################################################################################

#10. Save it to new path with new name
                                                                          ## rename the ID
write.csv(clean_csv, "/Volumes/data/projects/switch/gorilla_csv/final_csv_for_click_analysis/switch_104_final_w_click.csv", row.names = FALSE)

