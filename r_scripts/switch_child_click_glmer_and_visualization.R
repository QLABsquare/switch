# This document visualizes the clicking behaviors from gorilla clean csv files 
# Written on January 8, 2026 by Heesu Yun

library(tidyverse)
library(ggplot2)
library(dplyr)
library(lme4)

#1. Set path and merge all participants' clean_csv into one csv file
# Participants to include
older_ids <- c(
  "switch_017","switch_018","switch_019","switch_021","switch_024","switch_035","switch_027",
  "switch_022","switch_029","switch_031","switch_026","switch_042","switch_025","switch_028",
  "switch_030","switch_046","switch_044","switch_037","switch_040","switch_041","switch_049",
  "switch_038","switch_047","switch_050","switch_051","switch_052","switch_053","switch_054",
  "switch_048","switch_055","switch_062","switch_064","switch_066","switch_067","switch_072",
  "switch_073","switch_074","switch_075","switch_069","switch_070","switch_077","switch_078",
  "switch_081","switch_076","switch_083","switch_089","switch_085","switch_093","switch_092",
  "switch_094","switch_100","switch_102","switch_106","switch_105","switch_109","switch_107",
  "switch_111","switch_113","switch_104","switch_112"
)

# Path and file list
data_dir <- "/Volumes/data/projects/switch/gorilla_csv/final_csv_for_click_analysis"
csv_files <- list.files(data_dir, pattern = "\\.csv$", full.names = TRUE)

# Keep only the csv that match one of the IDs in the file name
older_files <- csv_files[str_detect(basename(csv_files), str_c(older_ids, collapse = "|"))]

# Read + merge only those participants
older_csv <- map_dfr(older_files, ~ read_csv(.x, show_col_types = FALSE)) %>%
  filter(participant_ID %in% older_ids) 

older_csv <- older_csv %>%
  rename(testing_time_point = phase)

#2.1 Save the csv to NAS switch folder
write_csv(older_csv, "/Volumes/data/projects/switch/r_outputs/clicking_analysis/child/older_children_clean.csv")

#2.2. Check mean and range of participants' age
mean_age <- mean(older_csv$age)
range_age <- range(older_csv$age)
sd_age <- sd(older_csv$age)

#3. Define output path and standard figure size
output_dir <- "/Volumes/data/projects/switch/r_outputs/clicking_analysis/child"

################################################################################
#3.0 Keep only test trials (remove training) and split each test phase into two halves
#    baseline            -> baseline
#    phase1_test, 1-8    -> phase1_test_1
#    phase1_test, 9-16   -> phase1_test_2
#    phase2_test, 1-8    -> phase2_test_1
#    phase2_test, 9-16   -> phase2_test_2

time_levels <- c("baseline", "phase1_test_1", "phase1_test_2",
                 "phase2_test_1", "phase2_test_2")

older_test <- older_csv %>%
  filter(testing_time_point %in% c("baseline", "phase1_test", "phase2_test")) %>%
  mutate(
    time_point = case_when(
      testing_time_point == "baseline" ~ "baseline",
      trial_number %in% 1:8  ~ paste0(testing_time_point, "_1"),
      trial_number %in% 9:16 ~ paste0(testing_time_point, "_2"),
      TRUE ~ NA_character_
    ),
    time_point = factor(time_point, levels = time_levels)
  ) %>%
  filter(!is.na(time_point))

# Check: number of trials per time point (training should not appear here)
print(count(older_test, testing_time_point, time_point))

#3.1 Create another csv with mean click to target instrument
click_TI <- older_test %>%
  group_by(time_point) %>%
  summarise(
    mean_click_TI = mean(clickToTI, na.rm = TRUE),
    .groups = "drop"
  )

#4. Visualize participant's click to instrument
click_TI_fig <- ggplot(click_TI, aes(x = time_point, y = mean_click_TI)) +
  geom_col(width = 0.6) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    x = "Testing Time Point",
    y = "Mean Proportion Click to Target Instrument",
    title = "Average Click to Target Instrument by Testing Time Point"
  ) +
  theme_classic() +
  theme(
    plot.title  = element_text(size = 18, hjust = 0.5),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    axis.title  = element_text(size = 16)
  )

print(click_TI_fig)
ggsave(file.path(output_dir, "proportion_clickToTI.png"), plot = click_TI_fig, width = 10, height = 8, dpi = 300)

################################################################################
#5. Visualize participant's click to instrument by "cueType"

click_TI_cueType <- older_test %>%
  group_by(time_point, cueType) %>%
  summarise(
    mean_click_TI = mean(clickToTI, na.rm = TRUE),
    .groups = "drop"
  )

# Visualize participant's click to instrument
click_TI_cueType_fig <- ggplot(click_TI_cueType, aes(x = time_point, y = mean_click_TI)) +
  geom_col(width = 0.6) +
  facet_wrap(~ cueType) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    x = "Testing Time Point",
    y = "Mean Proportion Click to Target Instrument",
    title = "Average Click to Instrument by Testing Time Point and Training Cue Type"
  ) +
  theme_classic() +
  theme(
    plot.title  = element_text(size = 18, hjust = 0.5),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    axis.title  = element_text(size = 16)
  )

print(click_TI_cueType_fig)
ggsave(file.path(output_dir, "proportion_clickToTI_by_cueType.png"), plot = click_TI_cueType_fig, width = 10, height = 6, dpi = 300)

################################################################################
#6. glmer analysis from baseline to instrument training (phase1_test_1, phase1_test_2)

# baseline_to_phase_1 <- older_test %>%
#   filter(time_point %in% c("baseline", "phase1_test_1", "phase1_test_2")) %>%
#   mutate(
#     time_point = factor(time_point, levels = c("baseline", "phase1_test_1", "phase1_test_2")),
#     cueType = factor(cueType)
#   )
# 
# #sum coding for cueType
# baseline_to_phase_1 <- baseline_to_phase_1 %>%
#   mutate(cueType_sum = ifelse(cueType == "event", -0.5, 0.5))
# 
# glmer_inst_training <- glmer(clickToTI ~ cueType_sum * time_point + (1 | participant_ID), family = binomial, 
#                         data = baseline_to_phase_1, control = glmerControl(optimizer = "bobyqa")) 
#             ## removed (1 | verbs) as it's variance is zero (isSingular)
# 
# summary(glmer_inst_training)
# 
# 
# ################################################################################
# #7. glmer analysis from end of inst training (phase1_test_2) to modifier training (phase2_test_1, phase2_test_2)
# 
# phase1_to_phase2 <- older_test %>%
#   filter(time_point %in% c("phase1_test_2", "phase2_test_1", "phase2_test_2")) %>%
#   mutate(
#     time_point = factor(time_point, levels = c("phase1_test_2", "phase2_test_1", "phase2_test_2"))
#     )
# 
# phase1_to_phase2 <- phase1_to_phase2 %>%
#   mutate(age_c = age - mean(age, na.rm = TRUE))
# 
# glmer_mod_training <- glmer(clickToTA ~ time_point * age_c + (1 | participant_ID) + (1 | verb),
#     family = binomial, data = phase1_to_phase2, control = glmerControl(optimizer = "bobyqa"))
# 
# summary(glmer_mod_training)

################################################################################
#8. the relationship between % click to Target Animal and change in click to Target Instrument 
#   from baseline to phase 1 test 2

# Calculate proportions for each participant at each test time point
phase_proportions <- older_test %>%
  group_by(participant_ID, time_point) %>% 
  summarize(
    prop_clickTA = mean(clickToTA, na.rm = TRUE),
    prop_clickTI = mean(clickToTI, na.rm = TRUE),
    prop_clickDA = mean(clickToDA, na.rm = TRUE),
    prop_clickDI = mean(clickToDI, na.rm = TRUE),
    .groups = 'drop'
  )

# Baseline data
baseline_data <- phase_proportions %>%
  filter(time_point == "baseline") %>%
  select(participant_ID, 
         baseline_clickTA = prop_clickTA,
         baseline_clickTI = prop_clickTI)

# Phase 1 test 2 data (end of instrument training)
p1t2_data <- phase_proportions %>%
  filter(time_point == "phase1_test_2") %>%
  select(participant_ID, 
         p1t2_clickTI = prop_clickTI,
         p1t2_clickTA = prop_clickTA)

# Merge and calculate change
graph1_data <- baseline_data %>%
  inner_join(p1t2_data %>% select(participant_ID, p1t2_clickTI), by = "participant_ID") %>%
  mutate(change_clickTI = p1t2_clickTI - baseline_clickTI)

# Statistical tests for Graph 1
cor_test1 <- cor.test(graph1_data$baseline_clickTA, graph1_data$change_clickTI,
                      method = "spearman", exact = FALSE)

# Create Graph 1
p1 <- ggplot(graph1_data, aes(x = baseline_clickTA, y = change_clickTI)) +
  geom_jitter(size = 3, alpha = 0.6, color = "steelblue", width = 0.02, height = 0.02) +
  geom_smooth(method = "lm", se = TRUE, color = "darkred", linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dotted", color = "gray50") +
  annotate("text", x = min(graph1_data$baseline_clickTA) + 0.05, 
           y = max(graph1_data$change_clickTI) - 0.05,
           label = sprintf("rho = %.3f\np = %.3f", cor_test1$estimate, cor_test1$p.value),
           hjust = 0, vjust = 1, size = 4.5, 
           fontface = "bold") +
  labs(
    title = "Effect of Instrument Training on Click to Target Instrument",
    x = "Proportion Click to Target Animal at Baseline",
    y = "Change in Click to Target Instrument\n(Phase 1 Test 2 - Baseline)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    axis.text = element_text(size = 17),
    plot.subtitle = element_text(size = 13, color = "gray40"),
    axis.title = element_text(size = 17),
    panel.grid.minor = element_blank()
  )

set.seed(42)
print(p1)
ggsave(file.path(output_dir, "baseline_to_inst_training.png"), plot = p1, width = 8, height = 6, dpi = 300)

################################################################################
#9. Draw p1 by differentiating the cuetypes (event vs. structure_event)
phase_proportions_cue <- older_test %>%
  group_by(participant_ID, time_point, cueType) %>%
  summarize(
    prop_clickTA = mean(clickToTA, na.rm = TRUE),
    prop_clickTI = mean(clickToTI, na.rm = TRUE),
    prop_clickDA = mean(clickToDA, na.rm = TRUE),
    prop_clickDI = mean(clickToDI, na.rm = TRUE),
    .groups = 'drop'
  )

# Baseline by cueType
baseline_data_cue <- phase_proportions_cue %>%
  filter(time_point == "baseline") %>%
  select(participant_ID, cueType,
         baseline_clickTA = prop_clickTA,
         baseline_clickTI = prop_clickTI)

# Phase 1 test 2 by cueType
p1t2_data_cue <- phase_proportions_cue %>%
  filter(time_point == "phase1_test_2") %>%
  select(participant_ID, cueType,
         p1t2_clickTI = prop_clickTI,
         p1t2_clickTA = prop_clickTA)

# Graph 1 split by cueType (baseline clickTA -> change in clickTI)
graph1_cue <- baseline_data_cue %>%
  inner_join(p1t2_data_cue %>% select(participant_ID, cueType, p1t2_clickTI),
             by = c("participant_ID", "cueType")) %>%
  mutate(change_clickTI = p1t2_clickTI - baseline_clickTI)

plot_p1_by_cue <- function(data, cue_label, point_color = "steelblue") {
  df <- data %>% filter(cueType == cue_label)
  cor_r <- cor.test(df$baseline_clickTA, df$change_clickTI, method = "spearman", exact = FALSE)
  
  ggplot(df, aes(x = baseline_clickTA, y = change_clickTI)) +
    geom_jitter(size = 3, alpha = 0.6, color = point_color, width = 0.02, height = 0.02) +
    geom_smooth(method = "lm", se = TRUE, color = "darkred", linetype = "dashed") +
    geom_hline(yintercept = 0, linetype = "dotted", color = "gray50") +
    annotate("text",
             x = min(df$baseline_clickTA) + 0.05,
             y = max(df$change_clickTI) - 0.05,
             label = sprintf("rho = %.3f\np = %.3f", cor_r$estimate, cor_r$p.value),
             hjust = 0, vjust = 1, size = 7, fontface = "bold") +
    labs(
      title = sprintf("Effect of Instrument Training on Click to Target Instrument \n[cueType: %s]", cue_label),
      x = "Proportion Click to Target Animal at Baseline",
      y = "Change in Click to Target Instrument\n(Phase 1 Test 2 - Baseline)"
    ) +
    coord_cartesian(ylim = c(-1, 1)) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 17),
      axis.text = element_text(size = 17),
      plot.subtitle = element_text(size = 13, color = "gray40"),
      axis.title = element_text(size = 17),
      panel.grid.minor = element_blank()
    )
}

set.seed(42)
p1_event <- plot_p1_by_cue(graph1_cue, "event", point_color = "steelblue")
p1_structure_event <- plot_p1_by_cue(graph1_cue, "structure_event", point_color = "darkorange")

print(p1_event)
print(p1_structure_event)

ggsave(file.path(output_dir, "baseline_to_inst_training_event_cue.png"), plot = p1_event, width = 8, height = 6, dpi = 300)
ggsave(file.path(output_dir, "baseline_to_inst_training_structure_event_cue.png"), plot = p1_structure_event, width = 8, height = 6, dpi = 300)

################################################################################
#10. the relationship between % of click to TI at phase 1 test 2 and change in click to TA 
#   from phase 1 test 2 to phase 2 test 2

# Phase 2 test 2 data (end of modifier training)
p2t2_data <- phase_proportions %>%
  filter(time_point == "phase2_test_2") %>%
  select(participant_ID, 
         p2t2_clickTA = prop_clickTA)

# Merge and calculate change
graph2_data <- p1t2_data %>% 
  inner_join(p2t2_data, by = "participant_ID") %>%
  mutate(change_clickTA = p2t2_clickTA - p1t2_clickTA)

# Statistical test
cor_test2 <- cor.test(graph2_data$p1t2_clickTI, graph2_data$change_clickTA,
                      method = "spearman", exact = FALSE)

# Create Graph 2
p2 <- ggplot(graph2_data, aes(x = p1t2_clickTI, y = change_clickTA)) +
  geom_jitter(size = 3, alpha = 0.6, color = "darkgreen", width = 0.02, height = 0.02) +
  geom_smooth(method = "lm", se = TRUE, color = "purple", linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dotted", color = "gray50") +
  annotate("text", x = min(graph2_data$p1t2_clickTI) + 0.05, 
           y = max(graph2_data$change_clickTA) - 0.05,
           label = sprintf("rho = %.3f\np = %.3f", cor_test2$estimate, cor_test2$p.value),
           hjust = 0, vjust = 1, size = 7, 
           fontface = "bold") +
  labs(
    title = "Effect of Modifier Training on Click to Target Animal",
    x = "Proportion Click to Target Instrument \n(Phase 1 Test 2)",
    y = "Change in Click to Target Animal\n(Phase 2 Test 2 - Phase 1 Test 2)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    axis.text = element_text(size = 17),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    axis.title = element_text(size = 17),
    panel.grid.minor = element_blank()
  )

set.seed(42)
print(p2)
ggsave(file.path(output_dir, "inst_to_mod_training.png"), plot = p2, width = 7, height = 6, dpi = 300)
