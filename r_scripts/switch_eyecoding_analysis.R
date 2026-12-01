# =============================================================================
# Proportion of looks to the target instrument (TI): Baseline, Phase 1 test, Phase 2 test
# All windows start after verb onset + saccade_delay (time for saccade planning)
# Window for Plots A/B/E/E2/F and Section 11 numbers:
#   verb onset + saccade_delay to each trial's Noun 2 onset + saccade_delay
#   (looks driven by speech heard before the instrument noun)
# Window for Plots C/D: verb onset + saccade_delay to average Noun 2 onset + 1 s
#   (same end point for all trials)
# Outputs:
#   A. Per-child panels (trial-level + child mean)
#   B. Per-child change scores (Phase 1 test - Baseline, Phase 2 test - Phase 1 test)
#   C. Group time course (mean +/- 1 SE across children), 0 = verb onset,
#      ending 1 s after the average Noun 2 onset, with individual lines
#   D. Per-child time course panels
#   E. Gaze change vs. click change (one dot per child; Phase 1 test - Baseline)
#   E2. Same as E for Phase 2 test - Phase 1 test
#   F. Change from baseline by test block (Phase 1 and 2, tests 1-8 and 9-16)
# =============================================================================

library(tidyverse)

# ---- Settings ---------------------------------------------------------------
data_dir <- "/Volumes/data/projects/switch/gorilla_csv/final_csv_for_eyemovement_analysis"
out_dir  <- "/Volumes/data/projects/switch/r_outputs/eye_movement_analysis"   # all plots are saved here
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

ids <- c("switch_041", "switch_042", "switch_044", "switch_046", "switch_047",
         "switch_048", "switch_049", "switch_050", "switch_051", "switch_052",
         "switch_054", "switch_055", "switch_062", "switch_064", "switch_066",
         "switch_067", "switch_068", "switch_070", "switch_073", "switch_074",
         "switch_075", "switch_076", "switch_077", "switch_078", "switch_081",
         "switch_083", "switch_085", "switch_089", "switch_024", "switch_025")

min_frames    <- 10    # minimum TA/TI frames per trial (10 frames = 400 ms)
bin_size      <- 0.1   # time-course bin size in seconds (frames are 40 ms)
saccade_delay <- 0.3   # saccade-planning delay in seconds (0.3 = 300 ms)

# Labels built from saccade_delay (used in all captions and axis titles)
delay_ms  <- saccade_delay * 1000
win_label <- paste0("Window: verb onset + ", delay_ms, " ms to Noun 2 onset + ",
                    delay_ms, " ms.")
tc_xlab   <- paste0("Time from verb onset (ms), gaze shifted by ", delay_ms, " ms")

qlab_blue  <- "#287bbf"
qlab_green <- "#056839"
phase2_col <- "#e08a1e"   # Phase 2 colour (change if you prefer another)

# Phase names in the data and their labels in the plots
phase_levels <- c("baseline", "phase1_test", "phase2_test")
phase_labels <- c("Baseline", "Phase 1 test", "Phase 2 test")
cols <- setNames(c(qlab_green, qlab_blue, phase2_col), phase_labels)

block_size <- 8   # Plot F: number of test trials per block (tests 1-8, 9-16)

# ---- 1. Read data -----------------------------------------------------------
files <- file.path(data_dir, paste0(ids, "_final_w_eyemovement.csv"))

missing <- files[!file.exists(files)]
if (length(missing) > 0) stop("Missing files:\n", paste(missing, collapse = "\n"))

dat <- map_dfr(files, read_csv, show_col_types = FALSE) %>%
  mutate(Subject = sprintf("S%03d",
                           as.integer(readr::parse_number(as.character(Subject)))))

stopifnot(!any(is.na(dat$Subject)))
stopifnot(n_distinct(dat$Subject) == length(ids))

# Check: all three phases exist in the data
missing_phase <- setdiff(phase_levels, unique(dat$phase))
if (length(missing_phase) > 0) stop("Phase(s) not found in data: ", paste(missing_phase, collapse = ", "),
                                    "\nPhases in data: ", paste(unique(dat$phase), collapse = ", "))

# ---- 2. Select phases and time windows -------------------------------------
# End of time-course window (Plots C/D): average Noun 2 onset + 1 s
t_end <- dat %>%
  filter(phase %in% phase_levels) %>%
  distinct(Subject, phase, trial_number, noun2_onset) %>%
  summarise(t = mean(noun2_onset) + 1) %>%
  pull(t)
cat("Analysis window (A/B/E/F):", win_label, "\n")
cat("Time-course window:", delay_ms, "to", round(t_end * 1000), "ms after verb onset\n")

# All Baseline / Phase 1 test / Phase 2 test frames with looks to the two targets
looks <- dat %>%
  filter(phase %in% phase_levels,
         Time >= saccade_delay,              # verb onset (= 0) + saccade delay
         LookTarget %in% c("TA", "TI")) %>%  # looks to the two targets only
  mutate(phase = factor(phase, levels = phase_levels, labels = phase_labels))

win    <- looks %>% filter(Time < noun2_onset + saccade_delay)  # before Noun 2 onset + saccade delay
win_tc <- looks %>% filter(Time <= t_end)                       # Plots C/D: to avg Noun 2 onset + 1 s

# ---- 3. Trial-level proportion TI / (TA + TI) -------------------------------
trial_all <- win %>%
  group_by(Subject, phase, trial_number, cueType) %>%
  summarise(n_frames = n(),
            prop_TI  = mean(LookTarget == "TI"),
            .groups  = "drop")

trial <- trial_all %>% filter(n_frames >= min_frames)

# How many trials per child and phase were kept?
# (Counted from dat, so trials with no TA/TI looks are included as 0 frames.)
trial_counts <- dat %>%
  filter(phase %in% phase_levels) %>%
  distinct(Subject, phase, trial_number) %>%
  mutate(phase = factor(phase, levels = phase_levels, labels = phase_labels)) %>%
  left_join(trial_all %>% select(Subject, phase, trial_number, n_frames),
            by = c("Subject", "phase", "trial_number")) %>%
  mutate(n_frames = replace_na(n_frames, 0)) %>%
  group_by(Subject, phase) %>%
  summarise(n_trials_total = n(),
            n_trials_kept  = sum(n_frames >= min_frames),
            .groups = "drop")
print(trial_counts, n = Inf)

# Exclusion summary (for the methods sentence)
excl_summary <- trial_counts %>%
  group_by(phase) %>%
  summarise(trials_total    = sum(n_trials_total),
            trials_excluded = sum(n_trials_total - n_trials_kept),
            pct_excluded    = 100 * trials_excluded / trials_total,
            .groups = "drop")
print(excl_summary)

# ---- 4. Child-level means ---------------------------------------------------
subj <- trial %>%
  group_by(Subject, phase) %>%
  summarise(prop_TI = mean(prop_TI), n_trials = n(), .groups = "drop")

# ---- 5. Plot A: one panel per child ----------------------------------------
pA <- ggplot(trial, aes(phase, prop_TI, colour = phase)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "grey60") +
  geom_jitter(width = 0.08, height = 0, alpha = 0.35, size = 1) +
  geom_line(data = subj, aes(group = 1), colour = "grey30") +
  geom_point(data = subj, size = 2.5) +
  scale_colour_manual(values = cols, guide = "none") +
  facet_wrap(~ Subject, ncol = 6) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = NULL, y = "Proportion of looks to target instrument",
       caption = paste("Small dots = trials; large dots = child mean.", win_label)) +
  theme_bw(base_size = 11)

print(pA)
ggsave(file.path(out_dir, "A_indiv_panels.png"), pA, width = 12, height = 10, dpi = 300)

# ---- 6. Plot B: change scores per child, sorted by Phase 1 change ---------
# change   = Phase 1 test - Baseline (used again in Sections 11-13)
# change2  = Phase 2 test - Baseline (Section 11)
# change21 = Phase 2 test - Phase 1 test (Plot B)
change <- subj %>%
  select(Subject, phase, prop_TI) %>%
  pivot_wider(names_from = phase, values_from = prop_TI) %>%
  mutate(change   = `Phase 1 test` - Baseline,
         change2  = `Phase 2 test` - Baseline,
         change21 = `Phase 2 test` - `Phase 1 test`)

cols_B <- c("Phase 1 \u2212 Baseline" = qlab_blue, "Phase 2 \u2212 Phase 1" = phase2_col)

change_long <- change %>%
  select(Subject, change, change21) %>%
  pivot_longer(c(change, change21), names_to = "comparison", values_to = "value") %>%
  mutate(comparison = factor(comparison, levels = c("change", "change21"),
                             labels = names(cols_B)),
         Subject    = factor(Subject, levels = change$Subject[order(change$change)])) %>%
  filter(!is.na(value))

pB <- ggplot(change_long, aes(x = Subject, y = value, colour = comparison)) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_line(aes(group = Subject), colour = "grey70") +   # links each child's two scores
  geom_point(size = 2.5) +
  scale_colour_manual(values = cols_B) +
  coord_flip() +
  labs(x = NULL, colour = NULL,
       y = "Change in proportion of looks to target instrument",
       caption = win_label) +
  theme_bw(base_size = 11) +
  theme(legend.position = "top")

print(pB)
ggsave(file.path(out_dir, "B_indiv_change.png"), pB, width = 5,  height = 6, dpi = 300)

# ---- 7. Time course: 0 = verb onset, end = average Noun 2 onset + 1 s ----
min_children <- ceiling(0.75 * length(ids))   # plot only bins with data from >= 75% of children

# Same minimum-frames rule, applied to the time-course window
tc_keep <- win_tc %>%
  count(Subject, phase, trial_number, name = "n_frames") %>%
  filter(n_frames >= min_frames)

tc <- win_tc %>%
  semi_join(tc_keep, by = c("Subject", "phase", "trial_number")) %>%
  # Shift gaze back by saccade_delay so that 0 = verb onset + saccade delay.
  # Word-onset lines then mark when looks driven by each word can first appear.
  mutate(bin = round((Time - saccade_delay) / bin_size) * bin_size * 1000)   # bin in ms

tc_subj <- tc %>%
  group_by(Subject, phase, bin) %>%
  summarise(prop_TI = mean(LookTarget == "TI"), .groups = "drop")

tc_grp <- tc_subj %>%
  group_by(phase, bin) %>%
  summarise(m  = mean(prop_TI),
            se = sd(prop_TI) / sqrt(n()),
            n  = n(),                                  # number of children in bin
            .groups = "drop") %>%
  filter(n >= min_children)

# Individual lines for Plot C: only in the bins where the group line is drawn
tc_subj_C <- tc_subj %>%
  semi_join(tc_grp, by = c("phase", "bin"))

# Average word onsets from verb onset, in ms (for vertical lines)
onsets <- dat %>%
  filter(phase %in% phase_levels) %>%
  distinct(Subject, phase, trial_number, noun1_onset, with_onset, noun2_onset) %>%
  summarise(verb  = 0,
            noun1 = mean(noun1_onset) * 1000,
            with  = mean(with_onset)  * 1000,
            noun2 = mean(noun2_onset) * 1000) %>%
  unlist()

# ---- 8. Plot C: group time course ------------------------------------------
pC <- ggplot(tc_grp, aes(bin, m, colour = phase, fill = phase)) +
  geom_hline(yintercept = 0.5, linetype = "dashed") +
  geom_vline(xintercept = onsets, colour = "grey50") +
  annotate("text", x = onsets + 30, y = 0.97, hjust = 0,
           label = c("Verb", "Noun 1", "with", "Noun 2"),
           fontface = "bold", size = 3.5) +
  geom_line(data = tc_subj_C,                      # individual children (light)
            aes(x = bin, y = prop_TI, group = interaction(Subject, phase),
                colour = phase),
            inherit.aes = FALSE, linewidth = 0.3, alpha = 0.1) +
  geom_ribbon(aes(ymin = m - se, ymax = m + se), alpha = 0.2, colour = NA) +
  geom_line(linewidth = 1.2) +
  scale_colour_manual(values = cols) +
  scale_fill_manual(values = cols) +
  scale_x_continuous(breaks = seq(0, 5000, 500)) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(x = tc_xlab,
       y = "Mean proportion of looks to target instrument",
       colour = NULL, fill = NULL,
       caption = paste0("Thin lines = individual children; shading = \u00b11 SE; 100 ms bins; ",
                        "bins with \u2265 ", min_children, " children; gaze shifted by ",
                        delay_ms, " ms for saccade planning")) +
  theme_bw(base_size = 12) +
  theme(legend.position = "top")

print(pC)
ggsave(file.path(out_dir, "C_timecourse_group.png"), pC, width = 7,  height = 4.5, dpi = 300)

# ---- 9. Plot D: time course per child ---------------------------------------
pD <- ggplot(tc_subj, aes(bin, prop_TI, colour = phase)) +
  geom_hline(yintercept = 0.5, linetype = "dashed", colour = "grey60") +
  geom_vline(xintercept = onsets, colour = "grey85") +
  geom_line(linewidth = 0.6) +
  scale_colour_manual(values = cols) +
  scale_y_continuous(limits = c(0, 1)) +
  facet_wrap(~ Subject, ncol = 6) +
  labs(x = tc_xlab,
       y = "Proportion of looks to target instrument", colour = NULL) +
  theme_bw(base_size = 10) +
  theme(legend.position = "top")

print(pD)
ggsave(file.path(out_dir, "D_timecourse_indiv.png"), pD, width = 12, height = 10, dpi = 300)

# ---- 10. Optional check ----------------------------------------------------
# Number of children per time bin (early bins may have fewer)
# print(tc_grp, n = Inf)

# ---- 11. Numbers for the F31 paragraph (analysis window) -------------------
# One value per child and phase = mean of trial proportions (table `change`)
gaze_summary <- change %>%
  summarise(n_children     = n(),
            baseline_pct   = 100 * mean(Baseline),
            phase1_pct     = 100 * mean(`Phase 1 test`),
            change_pct     = 100 * mean(change),
            change_sd_pct  = 100 * sd(change),
            change_min_pct = 100 * min(change),             # range of gaze change
            change_max_pct = 100 * max(change),
            SRM            = mean(change) / sd(change),     # standardized response mean
            n_increased    = sum(change > 0),
            n_decreased    = sum(change < 0))
print(gaze_summary)

# Same numbers for Phase 2 test (children with Phase 2 data only)
gaze_summary2 <- change %>%
  filter(!is.na(change2)) %>%
  summarise(n_children     = n(),
            baseline_pct   = 100 * mean(Baseline),
            phase2_pct     = 100 * mean(`Phase 2 test`),
            change_pct     = 100 * mean(change2),
            change_sd_pct  = 100 * sd(change2),
            SRM            = mean(change2) / sd(change2),
            n_increased    = sum(change2 > 0),
            n_decreased    = sum(change2 < 0))
print(gaze_summary2)

# Paired comparisons (descriptive support for the SRM)
t.test(change$`Phase 1 test`, change$Baseline, paired = TRUE)
t.test(change$`Phase 2 test`, change$Baseline, paired = TRUE)

# ---- 12. Click data: instrument selection, and gaze change vs. click change -
click_dir <- "/Volumes/data/projects/switch/gorilla_csv/final_csv_for_click_analysis"

click_files <- file.path(click_dir, paste0(ids, "_final_w_click.csv"))
missing_click <- click_files[!file.exists(click_files)]
if (length(missing_click) > 0) stop("Missing click files:\n", paste(missing_click, collapse = "\n"))

clicks <- map_dfr(click_files, read_csv, show_col_types = FALSE) %>%
  mutate(Subject = sprintf("S%03d",
                           as.integer(readr::parse_number(as.character(participant_ID))))) %>%
  filter(phase %in% phase_levels)

stopifnot(n_distinct(clicks$Subject) == length(ids))

# Check: each trial should have exactly one click (TA, TI, DA or DI)
stopifnot(all(rowSums(select(clicks, clickToTA, clickToTI, clickToDA, clickToDI)) == 1))

# Proportion of trials on which the child clicked the target instrument
click_subj <- clicks %>%
  group_by(Subject, phase) %>%
  summarise(prop_click_TI = mean(clickToTI), n_trials = n(), .groups = "drop")

click_change <- click_subj %>%
  select(Subject, phase, prop_click_TI) %>%
  pivot_wider(names_from = phase, values_from = prop_click_TI) %>%
  rename(click_baseline = baseline, click_phase1 = phase1_test, click_phase2 = phase2_test) %>%
  mutate(click_change   = click_phase1 - click_baseline,    # Phase 1 test - Baseline
         click_change21 = click_phase2 - click_phase1)      # Phase 2 test - Phase 1 test

click_summary <- click_change %>%
  summarise(n_children    = n(),
            baseline_pct  = 100 * mean(click_baseline),
            phase1_pct    = 100 * mean(click_phase1),
            change_pct    = 100 * mean(click_change),
            change_sd_pct = 100 * sd(click_change),
            SRM           = mean(click_change) / sd(click_change),
            n_increased   = sum(click_change > 0),
            n_no_change   = sum(click_change == 0),
            n_decreased   = sum(click_change < 0))
print(click_summary)

# Correlation between gaze change (Section 11) and click change
both <- change %>%
  rename(gaze_change = change) %>%
  inner_join(click_change, by = "Subject")
stopifnot(nrow(both) == length(ids))

print(cor.test(both$gaze_change, both$click_change))                       # Pearson r
print(cor.test(both$gaze_change, both$click_change, method = "spearman"))  # robustness check

# Robustness: correlation without the child with the largest gaze change
both_no_max <- both %>% filter(gaze_change != max(gaze_change))
print(cor.test(both_no_max$gaze_change, both_no_max$click_change))

# Gaze change in children whose selections did not change
no_click_change <- both %>%
  filter(click_change == 0) %>%
  summarise(n_children     = n(),
            gaze_min_pct   = 100 * min(gaze_change),
            gaze_max_pct   = 100 * max(gaze_change))
print(no_click_change)

# ---- 13. Plot E: gaze change vs. click change (one dot per child) ----------
r_p   <- cor.test(both$gaze_change, both$click_change)
r_s   <- suppressWarnings(cor.test(both$gaze_change, both$click_change, method = "spearman"))
fmt_r <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))   # .34 instead of 0.34
fmt_p <- function(p) if (p < .001) "p < .001" else paste0("p = ", sub("^0\\.", ".", sprintf("%.3f", p)))
r_label <- paste0("\u03c1 = ", fmt_r(r_s$estimate), ", ", fmt_p(r_s$p.value),
                  "\nn = ", nrow(both))
pE <- ggplot(both, aes(click_change, gaze_change)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_smooth(method = "lm", se = TRUE, colour = qlab_green, fill = qlab_green,
              alpha = 0.15, linewidth = 0.8) +
  geom_point(size = 2.5, colour = qlab_blue, alpha = 0.8,
             position = position_jitter(width = 0.01, height = 0, seed = 1)) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.08, vjust = 1.4, size = 3.8,
           label = r_label) +
  labs(x = "Change in proportion of target instrument clicks\n(Phase 1 test \u2212 Baseline)",
       y = "Change in proportion of looks to target instrument\n(Phase 1 test \u2212 Baseline)",
       caption = win_label) +
  theme_bw(base_size = 12)

print(pE)
ggsave(file.path(out_dir, "E_gaze_vs_click_change.png"), pE, width = 5, height = 4.5, dpi = 300)

# ---- 13b. Plot E2: Phase 2 test - Phase 1 test, gaze vs. click -------------
both21 <- both %>%
  select(Subject, gaze_change21 = change21, click_change21) %>%
  filter(!is.na(gaze_change21), !is.na(click_change21))   # children with Phase 2 data

r_p21 <- cor.test(both21$gaze_change21, both21$click_change21)
r_s21 <- suppressWarnings(cor.test(both21$gaze_change21, both21$click_change21, method = "spearman"))
print(r_p21)
print(r_s21)

r_label21 <- paste0("r = ", fmt_r(r_p21$estimate),
                    " [", fmt_r(r_p21$conf.int[1]), ", ", fmt_r(r_p21$conf.int[2]), "], ",
                    fmt_p(r_p21$p.value), "\n",
                    "\u03c1 = ", fmt_r(r_s21$estimate), ", ", fmt_p(r_s21$p.value),
                    "\nn = ", nrow(both21))

pE2 <- ggplot(both21, aes(click_change21, gaze_change21)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_smooth(method = "lm", se = TRUE, colour = qlab_green, fill = qlab_green,
              alpha = 0.15, linewidth = 0.8) +
  geom_point(size = 2.5, colour = phase2_col, alpha = 0.8,
             position = position_jitter(width = 0.01, height = 0, seed = 1)) +
  annotate("text", x = -Inf, y = Inf, hjust = -0.08, vjust = 1.4, size = 3.8,
           label = r_label21) +
  labs(x = "Change in proportion of target instrument clicks\n(Phase 2 test \u2212 Phase 1 test)",
       y = "Change in proportion of looks to target instrument\n(Phase 2 test \u2212 Phase 1 test)",
       caption = win_label) +
  theme_bw(base_size = 12)

print(pE2)
ggsave(file.path(out_dir, "E2_gaze_vs_click_change_phase2.png"), pE2, width = 5, height = 4.5, dpi = 300)

# ---- 14. Plot F: change from baseline by test block ------------------------
# Each test phase is split into blocks of 8 trials (tests 1-8 and 9-16).
# For each child: block mean - the child's baseline mean (same analysis window),
# so Baseline = 0. Set baseline_correct to FALSE to plot raw proportions instead.
baseline_correct <- TRUE

# Trial order within each phase (works whether trial_number restarts in each phase or not)
trial_order <- dat %>%
  filter(phase %in% phase_levels) %>%
  distinct(Subject, phase, trial_number) %>%
  mutate(phase = factor(phase, levels = phase_levels, labels = phase_labels)) %>%
  group_by(Subject, phase) %>%
  mutate(trial_in_phase = dense_rank(trial_number)) %>%
  ungroup()

# Check: number of trials per phase (blocks assume 16 test trials per phase)
print(count(trial_order, phase, Subject) %>% count(phase, n, name = "n_children"))

block_levels <- c("Baseline",
                  "Phase 1\ntest 1", "Phase 1\ntest 2",
                  "Phase 2\ntest 1", "Phase 2\ntest 2")

block_trial <- trial %>%
  left_join(trial_order, by = c("Subject", "phase", "trial_number")) %>%
  mutate(block_num = ceiling(trial_in_phase / block_size),
         block = case_when(
           phase == "Baseline"                       ~ block_levels[1],
           phase == "Phase 1 test" & block_num == 1  ~ block_levels[2],
           phase == "Phase 1 test" & block_num == 2  ~ block_levels[3],
           phase == "Phase 2 test" & block_num == 1  ~ block_levels[4],
           phase == "Phase 2 test" & block_num == 2  ~ block_levels[5],
           TRUE ~ NA_character_)) %>%
  filter(!is.na(block))

block_subj <- block_trial %>%
  group_by(Subject, phase, block) %>%
  summarise(prop_TI = mean(prop_TI), n_trials = n(), .groups = "drop") %>%
  left_join(subj %>% filter(phase == "Baseline") %>% select(Subject, base = prop_TI),
            by = "Subject") %>%
  mutate(value = if (baseline_correct) prop_TI - base else prop_TI,
         block = factor(block, levels = block_levels))

block_grp <- block_subj %>%
  group_by(phase, block) %>%
  summarise(m = mean(value), se = sd(value) / sqrt(n()), n = n(), .groups = "drop")
print(block_grp)

pF <- ggplot(block_grp, aes(block, m, colour = phase)) +
  geom_hline(yintercept = if (baseline_correct) 0 else 0.5,
             linetype = "dashed", colour = "grey60") +
  geom_line(data = block_subj, aes(block, value, group = Subject),   # individual children
            inherit.aes = FALSE, colour = "grey80", linewidth = 0.3) +
  geom_line(aes(group = 1), colour = "grey30", linewidth = 0.8) +
  geom_errorbar(aes(ymin = m - se, ymax = m + se), width = 0.15) +
  geom_point(size = 3) +
  scale_colour_manual(values = cols, guide = "none") +
  labs(x = NULL,
       y = if (baseline_correct)
         "Change in mean proportion of looks\nto target instrument (from Baseline)"
       else "Mean proportion of looks to target instrument",
       caption = paste("Grey lines = individual children; error bars = \u00b11 SE.", win_label)) +
  theme_bw(base_size = 12)

print(pF)
ggsave(file.path(out_dir, "F_block_change.png"), pF, width = 7, height = 4.5, dpi = 300)

# =============================================================================
  # 15. Window comparison for the F31 (advisor's question):
  #     Does looking change more BEFORE or AFTER Noun 2?
  # Windows (both shifted by saccade_delay for saccade planning):
  #   pre_N2  : verb onset + delay   to Noun 2 onset + delay   (same as Section 11)
  #   post_N2 : Noun 2 onset + delay to Noun 2 onset + delay + post_len
  # =============================================================================

set.seed(2026)

post_len       <- 1.0    # length of the post-Noun 2 window in seconds (change if needed)
changer_cut    <- 0.20   # click increase that defines a "behavioral changer" (Aim 3)
n_boot         <- 2000   # bootstrap resamples for the SRM CI
n_split        <- 2000   # random splits for split-half reliability

# ---- 15a. Frames in each window ---------------------------------------------
win_frames <- list(
  pre_N2  = looks %>% filter(Time <  noun2_onset + saccade_delay),
  post_N2 = looks %>% filter(Time >= noun2_onset + saccade_delay,
                             Time <  noun2_onset + saccade_delay + post_len)
)

# ---- 15b. Trial- and child-level scores for one window ----------------------
score_window <- function(frames) {
  trial_w <- frames %>%
    group_by(Subject, phase, trial_number) %>%
    summarise(n_frames = n(),
              prop_TI  = mean(LookTarget == "TI"),
              .groups  = "drop") %>%
    filter(n_frames >= min_frames,
           phase %in% phase_labels[1:2])          # Baseline and Phase 1 test only
  
  change_w <- trial_w %>%
    group_by(Subject, phase) %>%
    summarise(prop_TI = mean(prop_TI), n_trials = n(), .groups = "drop") %>%
    select(Subject, phase, prop_TI) %>%
    pivot_wider(names_from = phase, values_from = prop_TI) %>%
    filter(!is.na(Baseline), !is.na(`Phase 1 test`)) %>%
    mutate(gaze_change = `Phase 1 test` - Baseline) %>%
    inner_join(click_change %>% select(Subject, click_change), by = "Subject")
  
  list(trial = trial_w, change = change_w)
}

# ---- 15c. Helper statistics -------------------------------------------------
srm <- function(x) mean(x) / sd(x)

boot_srm_ci <- function(x, n_boot) {
  b <- replicate(n_boot, srm(sample(x, replace = TRUE)))
  quantile(b, c(.025, .975), na.rm = TRUE)
}

# AUC = probability that a random changer has a larger gaze change than a
# random non-changer (Mann-Whitney formulation; ties count as 0.5)
auc_mw <- function(score, group) {
  pos <- score[group]; neg <- score[!group]
  if (length(pos) < 2 || length(neg) < 2) return(NA_real_)
  mean(outer(pos, neg, ">") + 0.5 * outer(pos, neg, "=="))
}

# Split-half reliability of the change score:
# within each child and phase, trials are split at random into two halves;
# change is computed in each half and the two halves are correlated across children.
split_half_change <- function(trial_w, n_split) {
  r <- replicate(n_split, {
    halves <- trial_w %>%
      group_by(Subject, phase) %>%
      mutate(half = sample(rep(1:2, length.out = n()))) %>%
      group_by(Subject, phase, half) %>%
      summarise(m = mean(prop_TI), .groups = "drop") %>%
      pivot_wider(names_from = phase, values_from = m) %>%
      mutate(chg = `Phase 1 test` - Baseline) %>%
      select(Subject, half, chg) %>%
      pivot_wider(names_from = half, values_from = chg, names_prefix = "h") %>%
      filter(!is.na(h1), !is.na(h2))
    cor(halves$h1, halves$h2)
  })
  r_mean <- mean(r, na.rm = TRUE)
  c(r_split = r_mean,
    spearman_brown = 2 * r_mean / (1 + r_mean),
    sb_lo = unname(quantile(2 * r / (1 + r), .025, na.rm = TRUE)),
    sb_hi = unname(quantile(2 * r / (1 + r), .975, na.rm = TRUE)))
}

# ---- 15d. Run for both windows ----------------------------------------------
summarise_window <- function(name) {
  sc <- score_window(win_frames[[name]])
  ch <- sc$change
  ci <- boot_srm_ci(ch$gaze_change, n_boot)
  rs <- suppressWarnings(cor.test(ch$gaze_change, ch$click_change,
                                  method = "spearman", exact = FALSE))
  is_changer <- ch$click_change >= changer_cut
  sh <- split_half_change(sc$trial, n_split)
  
  # Valid trials per child (after the min_frames rule)
  n_tr <- sc$trial %>% count(Subject, phase)
  
  tibble(
    window              = name,
    n_children          = nrow(ch),
    mean_trials_base    = mean(n_tr$n[n_tr$phase == "Baseline"]),
    mean_trials_p1      = mean(n_tr$n[n_tr$phase == "Phase 1 test"]),
    baseline_pct        = 100 * mean(ch$Baseline),
    phase1_pct          = 100 * mean(ch$`Phase 1 test`),
    change_pct          = 100 * mean(ch$gaze_change),
    change_sd_pct       = 100 * sd(ch$gaze_change),
    change_min_pct      = 100 * min(ch$gaze_change),
    change_max_pct      = 100 * max(ch$gaze_change),
    SRM                 = srm(ch$gaze_change),
    SRM_lo              = ci[1],
    SRM_hi              = ci[2],
    rho_gaze_click      = unname(rs$estimate),
    p_gaze_click        = rs$p.value,
    n_changers          = sum(is_changer),
    n_nonchangers       = sum(!is_changer),
    gaze_chg_changers   = 100 * mean(ch$gaze_change[is_changer]),
    gaze_chg_nonchanger = 100 * mean(ch$gaze_change[!is_changer]),
    AUC                 = auc_mw(ch$gaze_change, is_changer),
    split_half_r        = sh["r_split"],
    split_half_SB       = sh["spearman_brown"],
    split_half_SB_lo    = sh["sb_lo"],
    split_half_SB_hi    = sh["sb_hi"]
  )
}

window_table <- map_dfr(names(win_frames), summarise_window)

print(window_table %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
        pivot_longer(-window) %>%
        pivot_wider(names_from = window, values_from = value),
      n = Inf)

write_csv(window_table, file.path(out_dir, "window_comparison_preN2_postN2.csv"))