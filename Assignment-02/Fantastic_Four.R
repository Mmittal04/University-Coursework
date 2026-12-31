# AI Declaration: Claude Code has been used for the writing and debugging of code.

library(tidyverse)
library(ggplot2)
library(stargazer)
library(AER)
library(sandwich)
library(lmtest)
library(dplyr)
library(scales)
library(readxl)
library(haven)
library(ggrepel)        
library(fixest)         

# ============================================================
# SECTION 1: DATA CLEANING
# ============================================================

# ---- 1a: CPS wages data --------------------------------------------
data_cps <- read_csv("Data File 00006.csv")

# IMPORTANT: read_excel imports all columns as character or double.
# STATEFIP must be integer to match state_lookup
data_cps <- data_cps %>%
  mutate(across(c(STATEFIP, YEAR, AGE, RACE, EDUC, INCWAGE, WKSWORK1,
                  UHRSWORKT, OCC, IND, ASECWT),
                ~ suppressWarnings(as.numeric(.x))))

data_cps$INCWAGE[data_cps$INCWAGE     %in% c(99999999, 0)] <- NA
data_cps$UHRSWORKT[data_cps$UHRSWORKT %in% c(999, 0)]      <- NA
data_cps$WKSWORK1[data_cps$WKSWORK1   == 0]                 <- NA
data_cps$OCC[data_cps$OCC == 0]                             <- NA
data_cps$IND[data_cps$IND == 0]                             <- NA

data_cps <- data_cps %>%
  mutate(WEEKLY_WAGE = INCWAGE / WKSWORK1) %>%
  drop_na(WEEKLY_WAGE) %>%
  filter(AGE >= 18 & AGE <= 64,
         YEAR >= 2004 & YEAR <= 2014)

# Winsorise at the 99th percentile — removes mechanical outliers where
# a high annual earner worked only 1-2 weeks, producing implausible weekly wages
# (e.g. GA 2009 had individuals with WEEKLY_WAGE > $400k, distorting state means).
wage_p99 <- quantile(data_cps$WEEKLY_WAGE, 0.99, na.rm = TRUE)
cat("Weekly wage 99th percentile cap:", round(wage_p99, 2), "\n")
data_cps <- data_cps %>% filter(WEEKLY_WAGE <= wage_p99)

cat("CPS loaded:", nrow(data_cps), "observations (2004-2014, age 18-64, wages ≤ 99th pctile)\n")

# ---- 1b: J2J Flow data ---------------------------------------------
# Steps: remove flag cols → pivot long → parse year → aggregate to annual.

j2j_raw <- read_excel("Data/J2J Flow 50 States 2004-2020.xlsx")

j2j_long <- j2j_raw %>%
  rename(year_quarter = `...1`) %>%
  select(-ends_with("flag")) %>%
  pivot_longer(
    cols      = -year_quarter,
    names_to  = "STATE_NAME",
    values_to = "j2j_flow"
  ) %>%
  mutate(YEAR = as.integer(substr(year_quarter, 1, 4)))

# Annual aggregation: sum of 4 quarters.
# If any quarter is missing (suppressed), annual total is set to NA
# to avoid misleading partial-year sums.
j2j_annual <- j2j_long %>%
  group_by(STATE_NAME, YEAR) %>%
  summarise(
    j2j_annual           = sum(j2j_flow, na.rm = TRUE),
    j2j_quarters_present = sum(!is.na(j2j_flow)),
    .groups = "drop"
  ) %>%
  mutate(j2j_annual = ifelse(j2j_quarters_present < 4, NA_real_, j2j_annual)) %>%
  filter(YEAR >= 2004, YEAR <= 2014)         

cat("J2J loaded:", nrow(j2j_annual), "state-year observations (2004-2014)\n")

# ---- 1c: Enforceability index --------------------------------------
# Load the Johnson et al. enforceability index
enf_index <- read.csv("NCA_enforceability_normalised_2004_2014.csv")

# Collapse to annual if data is quarterly
enf_annual <- enf_index %>%
  group_by(state, year) %>%
  summarise(enf_score = mean(norm_score, na.rm = TRUE),
            .groups = "drop")

# Restrict to sample window
enf_window <- enf_annual %>%
  filter(year >= 2004 & year <= 2014)

# Rename for state-year joining — enf_annual uses "state" (2-letter) and "year"
enf_merge <- enf_window %>%
  rename(STATE_CODE = state, YEAR = year)

# Exclude treatment states from the control pool
treatment_fips <- c(16, 22, 5, 13, 45, 30)
# Idaho = 16, Louisiana = 22, Arkansas = 5
# Georgia = 13, South Carolina = 45, Montana = 30
treatment_codes <- c("ID", "LA", "AR", "GA", "SC", "MT")

# Find all states with a perfectly flat score across 2004-2014
constant_score_states <- enf_window %>%
  filter(!state %in% treatment_codes) %>%
  group_by(state) %>%
  summarise(
    score_range = max(enf_score) - min(enf_score),
    mean_score  = mean(enf_score),
    .groups     = "drop"
  ) %>%
  filter(round(score_range, 6) == 0)  # flat score — rounded to avoid floating-point noise

# Inspect the full eligible control pool
print(constant_score_states)

control_codes <- constant_score_states$state

# ============================================================
# TREATMENT INDICATORS
# (built here so it can be merged into both datasets)
# ============================================================
# All six treatment states with their cohort treatment years
treatment_lookup <- tribble(
  ~STATEFIP, ~treat_year,
  16,        2008,   # Idaho      (↑ increase)
  22,        2008,   # Louisiana  (↑ increase)
  5,        2008,   # Arkansas   (↓ decrease)
  13,        2010,   # Georgia    (↑ increase)
  45,        2010,   # South Carolina (↓ decrease)
  30,        2010,   # Montana    (↓ decrease)
)

state_lookup <- tibble(
  STATEFIP = c( 1,  2,  4,  5,  6,  8,  9, 10, 11, 12, 13, 15, 16, 17, 18,
                19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33,
                34, 35, 36, 37, 38, 39, 40, 41, 42, 44, 45, 46, 47, 48, 49,
                50, 51, 53, 54, 55, 56),
  STATE_CODE = c("AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI",
                 "ID","IL","IN","IA","KS","KY","LA","ME","MD","MA","MI","MN",
                 "MS","MO","MT","NE","NV","NH","NJ","NM","NY","NC","ND","OH",
                 "OK","OR","PA","RI","SC","SD","TN","TX","UT","VT","VA","WA",
                 "WV","WI","WY"),
  STATE_NAME = c("Alabama","Alaska","Arizona","Arkansas","California",
                 "Colorado","Connecticut","Delaware","District of Columbia",
                 "Florida","Georgia","Hawaii","Idaho","Illinois","Indiana",
                 "Iowa","Kansas","Kentucky","Louisiana","Maine","Maryland",
                 "Massachusetts","Michigan","Minnesota","Mississippi",
                 "Missouri","Montana","Nebraska","Nevada","New Hampshire",
                 "New Jersey","New Mexico","New York","North Carolina",
                 "North Dakota","Ohio","Oklahoma","Oregon","Pennsylvania",
                 "Rhode Island","South Carolina","South Dakota","Tennessee",
                 "Texas","Utah","Vermont","Virginia","Washington",
                 "West Virginia","Wisconsin","Wyoming")
)
control_fips <- state_lookup %>%
  filter(STATE_CODE %in% control_codes) %>%
  pull(STATEFIP)

# Add treatment info to CPS (data_cps is the cleaned CPS dataset from Section 0)
data_cps <- data_cps %>%
  left_join(treatment_lookup, by = "STATEFIP") %>%
  left_join(state_lookup,     by = "STATEFIP") %>%
  mutate(
    in_sample       = STATEFIP %in% c(treatment_fips, control_fips),
    treated         = if_else(STATEFIP %in% treatment_fips, 1L, 0L),
    IS_TREAT        = treated,
    post            = if_else(!is.na(treat_year) & YEAR >= treat_year, 1L, 0L),
    TREAT_YEAR      = treat_year,
    log_weekly_wage = log(WEEKLY_WAGE)
  )

# Join continuous enforceability index at state-year level.
# enf_score (ω_st) is the main regressor in the continuous TWFE models.
# Joining before the prefilter snapshot ensures all downstream subsets inherit it.
data_cps <- data_cps %>%
  left_join(enf_merge, by = c("STATE_CODE", "YEAR"))

data_cps_prefilter <- data_cps

data_cps <- data_cps %>% filter(in_sample)

# Add treatment info to J2J
j2j_annual <- j2j_annual %>%
  left_join(state_lookup,     by = "STATE_NAME") %>%
  left_join(treatment_lookup, by = "STATEFIP") %>%
  mutate(
    in_sample  = STATEFIP %in% c(treatment_fips, control_fips),
    treated    = if_else(STATEFIP %in% treatment_fips, 1L, 0L),
    IS_TREAT   = treated,
    post       = if_else(!is.na(treat_year) & YEAR >= treat_year, 1L, 0L),
    TREAT_YEAR = treat_year
  ) %>%
  # Join enforceability index to J2J at state-year level
  left_join(enf_merge, by = c("STATE_CODE", "YEAR"))

j2j_prefilter <- j2j_annual %>% filter(!is.na(STATE_CODE))

j2j_annual <- j2j_annual %>% filter(!is.na(STATE_CODE), in_sample)

# ============================================================
# SECTION 2: VISUALISATIONS
# ---- 2a: Summary statistics ----
# ============================================================

# ----  Outcome 1 — Weekly Wage --------------------------------

# (i) Overall (all states & all years)
wage_overall <- data_cps %>%
  summarise(
    Scope  = "All states & years",
    N      = sum(!is.na(WEEKLY_WAGE)),
    Mean   = round(weighted.mean(WEEKLY_WAGE, ASECWT, na.rm = TRUE), 2),
    Median = round(median(WEEKLY_WAGE, na.rm = TRUE), 2),
    Q1     = round(quantile(WEEKLY_WAGE, 0.25, na.rm = TRUE), 2),
    Q3     = round(quantile(WEEKLY_WAGE, 0.75, na.rm = TRUE), 2),
    Max    = round(max(WEEKLY_WAGE, na.rm = TRUE), 2),
    NAs    = sum(is.na(WEEKLY_WAGE))
  )

cat("\n=== OUTCOME 1: Weekly Wage — Overall (all states & years) ===\n")
print(wage_overall)

# (ii) By state (collapsed across all years)
wage_by_state <- data_cps %>%
  group_by(STATE_CODE, STATE_NAME, treated) %>%
  summarise(
    N      = sum(!is.na(WEEKLY_WAGE)),
    Mean   = round(weighted.mean(WEEKLY_WAGE, ASECWT, na.rm = TRUE), 2),
    Median = round(median(WEEKLY_WAGE, na.rm = TRUE), 2),
    Q1     = round(quantile(WEEKLY_WAGE, 0.25, na.rm = TRUE), 2),
    Q3     = round(quantile(WEEKLY_WAGE, 0.75, na.rm = TRUE), 2),
    Max    = round(max(WEEKLY_WAGE, na.rm = TRUE), 2),
    NAs    = sum(is.na(WEEKLY_WAGE)),
    .groups = "drop"
  ) %>%
  arrange(treated, STATE_CODE)

cat("\n=== OUTCOME 1: Weekly Wage — By state ===\n")
print(wage_by_state)

# (iii) Table summary: state × year 
table_summary_wages <- data_cps %>%
  group_by(STATE_CODE, STATE_NAME, treated, TREAT_YEAR, YEAR) %>%  
  summarise(
    N                = n(),
    mean_weekly_wage = round(weighted.mean(WEEKLY_WAGE, ASECWT, na.rm = TRUE), 2),
    Median           = round(median(WEEKLY_WAGE, na.rm = TRUE), 2),
    Q1               = round(quantile(WEEKLY_WAGE, 0.25, na.rm = TRUE), 2),
    Q3               = round(quantile(WEEKLY_WAGE, 0.75, na.rm = TRUE), 2),
    Max              = round(max(WEEKLY_WAGE, na.rm = TRUE), 2),
    NAs              = sum(is.na(WEEKLY_WAGE)),
    .groups = "drop"
  )

cat("\n=== OUTCOME 1: Weekly Wage — State x Year table ===\n")
print(table_summary_wages)

write.csv(wage_overall,         "summary_wages_overall.csv",         row.names = FALSE)
write.csv(wage_by_state,        "summary_wages_by_state.csv",        row.names = FALSE)
write.csv(table_summary_wages,  "summary_wages_by_state_year.csv",   row.names = FALSE)
cat("Saved: summary_wages_overall.csv\n")
cat("Saved: summary_wages_by_state.csv\n")
cat("Saved: summary_wages_by_state_year.csv\n")

# ---- Outcome 2 — J2J Mobility --------------------------------

# (i) Overall (all states & all years)
j2j_overall <- j2j_annual %>%
  summarise(
    Scope  = "All states & years",
    N      = sum(!is.na(j2j_annual)),
    Mean   = round(mean(j2j_annual,                na.rm = TRUE), 0),
    Median = round(median(j2j_annual,              na.rm = TRUE), 0),
    Q1     = round(quantile(j2j_annual, 0.25,      na.rm = TRUE), 0),
    Q3     = round(quantile(j2j_annual, 0.75,      na.rm = TRUE), 0),
    Max    = round(max(j2j_annual,                 na.rm = TRUE), 0),
    NAs    = sum(is.na(j2j_annual))
  )

cat("\n=== OUTCOME 2: J2J Mobility — Overall (all states & years) ===\n")
print(j2j_overall)

# (ii) By state (collapsed across all years)
j2j_by_state <- j2j_annual %>%
  group_by(STATE_CODE, STATE_NAME, IS_TREAT) %>%
  summarise(
    N      = sum(!is.na(j2j_annual)),
    Mean   = round(mean(j2j_annual,           na.rm = TRUE), 0),
    Median = round(median(j2j_annual,         na.rm = TRUE), 0),
    Q1     = round(quantile(j2j_annual, 0.25, na.rm = TRUE), 0),
    Q3     = round(quantile(j2j_annual, 0.75, na.rm = TRUE), 0),
    Max    = round(max(j2j_annual,            na.rm = TRUE), 0),
    NAs    = sum(is.na(j2j_annual)),
    .groups = "drop"
  ) %>%
  arrange(IS_TREAT, STATE_CODE)

cat("\n=== OUTCOME 2: J2J Mobility — By state ===\n")
print(j2j_by_state)

# (iii) Table summary: state × year (used for graphs)
# j2j_annual is already at state × year level
table_summary_j2j <- j2j_annual %>%
  select(STATE_CODE, STATE_NAME, IS_TREAT, TREAT_YEAR, YEAR,
         j2j_annual, j2j_quarters_present)

cat("\n=== OUTCOME 2: J2J Mobility — State x Year table ===\n")
print(table_summary_j2j)

write.csv(j2j_overall,        "summary_j2j_overall.csv",        row.names = FALSE)
write.csv(j2j_by_state,       "summary_j2j_by_state.csv",       row.names = FALSE)
write.csv(table_summary_j2j,  "summary_j2j_by_state_year.csv",  row.names = FALSE)
cat("Saved: summary_j2j_overall.csv\n")
cat("Saved: summary_j2j_by_state.csv\n")
cat("Saved: summary_j2j_by_state_year.csv\n")

# ---- 2b: Trend graphs ----

# Colours for all 6 treatment states
treat_colors <- c(
  "ID" = "#1D9E75",   # 2008 cohort — teal
  "LA" = "#D35400",   # 2008 cohort — burnt orange
  "AR" = "#8E44AD",   # 2008 cohort — purple
  "GA" = "#E24B4A",   # 2010 cohort — red
  "MT" = "#7F77DD",   # 2010 cohort — blue-purple
  "SC" = "#F5A623"    # 2010 cohort — amber
)

# Fixed control states used in all parallel trends charts
ctrl_states <- c("FL", "CA", "OH", "WY", "AZ")


# ---- Graph 1: Average weekly wage — flat-score control mean vs each treatment state ---

ctrl_avg_wages <- table_summary_wages %>%
  filter(treated == 0) %>%        
  group_by(YEAR) %>%
  summarise(mean_weekly_wage = mean(mean_weekly_wage, na.rm = TRUE),
            .groups = "drop")

treat_lines_wages  <- table_summary_wages %>% filter(treated == 1)  
treat_labels_wages <- treat_lines_wages  %>% filter(YEAR == 2014)
ctrl_avg_label     <- ctrl_avg_wages     %>% filter(YEAR == 2014)

p1 <- ggplot() +
  # Control average — thick dashed dark line
  geom_line(
    data = ctrl_avg_wages,
    aes(x = YEAR, y = mean_weekly_wage),
    colour = "grey35", linewidth = 1.3, linetype = "longdash"
  ) +
  # Control avg label — geom_text so clip = "off" applies
  geom_text(
    data = ctrl_avg_label,
    aes(x = YEAR, y = mean_weekly_wage),
    label = "Control avg", colour = "grey35",
    hjust = -0.12, vjust = 0.4, size = 3.2, fontface = "bold"
  ) +
  # Treatment state lines — one per state
  geom_line(
    data = treat_lines_wages,
    aes(x = YEAR, y = mean_weekly_wage,
        colour = STATE_CODE, group = STATE_CODE),
    linewidth = 1.2
  ) +
  geom_point(
    data = treat_lines_wages,
    aes(x = YEAR, y = mean_weekly_wage, colour = STATE_CODE),
    size = 1.8
  ) +
  # Treatment state labels at 2014
  geom_text(
    data = treat_labels_wages,
    aes(x = YEAR, y = mean_weekly_wage, label = STATE_CODE, colour = STATE_CODE),
    hjust = -0.2, size = 3.4, fontface = "bold", show.legend = FALSE
  ) +
  scale_colour_manual(values = treat_colors, name = "Treatment state") +
  scale_x_continuous(breaks = 2004:2014,
                     expand = expansion(mult = c(0.02, 0.12))) +
  scale_y_continuous(labels = dollar_format()) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Average weekly wage by state and year (2004–2014)",
    subtitle = "Dashed = unweighted control state average; coloured = treatment states (see legend)",
    x = "Year", y = "Average weekly wage (USD)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position  = "bottom",
        axis.text.x      = element_text(angle = 45, hjust = 1))

ggsave("graph1_wage_trends_all_states.png", p1, width = 13, height = 7, dpi = 150)
cat("Saved: graph1_wage_trends_all_states.png\n")

# ---- Graph 1b: Average J2J mobility flow — control mean vs each treatment state ---

ctrl_avg_j2j <- table_summary_j2j %>%
  filter(IS_TREAT == 0) %>%          
  group_by(YEAR) %>%
  summarise(j2j_annual = mean(j2j_annual, na.rm = TRUE),
            .groups = "drop")

treat_lines_j2j    <- table_summary_j2j %>% filter(IS_TREAT == 1)
treat_labels_j2j   <- treat_lines_j2j   %>% filter(YEAR == 2014)
ctrl_avg_j2j_label <- ctrl_avg_j2j      %>% filter(YEAR == 2014)

p1b <- ggplot() +
  # Control average — thick dashed dark line
  geom_line(
    data = ctrl_avg_j2j,
    aes(x = YEAR, y = j2j_annual),
    colour = "grey35", linewidth = 1.3, linetype = "longdash"
  ) +
  # Control avg label
  geom_text(
    data = ctrl_avg_j2j_label,
    aes(x = YEAR, y = j2j_annual),
    label = "Control avg", colour = "grey35",
    hjust = -0.12, vjust = 0.4, size = 3.2, fontface = "bold"
  ) +
  # Treatment state lines — one per state
  geom_line(
    data = treat_lines_j2j,
    aes(x = YEAR, y = j2j_annual,
        colour = STATE_CODE, group = STATE_CODE),
    linewidth = 1.2
  ) +
  geom_point(
    data = treat_lines_j2j,
    aes(x = YEAR, y = j2j_annual, colour = STATE_CODE),
    size = 1.8
  ) +
  # Treatment state labels at 2014
  geom_text(
    data = treat_labels_j2j,
    aes(x = YEAR, y = j2j_annual, label = STATE_CODE, colour = STATE_CODE),
    hjust = -0.2, size = 3.4, fontface = "bold", show.legend = FALSE
  ) +
  scale_colour_manual(values = treat_colors, name = "Treatment state") +
  scale_x_continuous(breaks = 2004:2014,
                     expand = expansion(mult = c(0.02, 0.12))) +
  scale_y_continuous(labels = comma_format()) +
  coord_cartesian(clip = "off") +
  labs(
    title    = "Average J2J mobility flow by state and year (2004–2014)",
    subtitle = "Dashed = unweighted control state average; coloured = treatment states (see legend)",
    x = "Year", y = "Annual J2J flows (count)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position  = "bottom",
        axis.text.x      = element_text(angle = 45, hjust = 1))

ggsave("graph1b_j2j_trends_all_states.png", p1b, width = 13, height = 7, dpi = 150)
cat("Saved: graph1b_j2j_trends_all_states.png\n")


# ---- Graph 2: Density plot of weekly wages by group ---------------
p2 <- ggplot(
  data_cps %>%
    filter(WEEKLY_WAGE <= 4000) %>%
    mutate(Group = if_else(
      STATEFIP %in% treatment_fips,
      "Treatment (GA/ID/MT/SC/LA/AR)",
      if_else(
        STATEFIP %in% control_fips,          
        "Control",
        NA_character_
      )
    )) %>%
    drop_na(Group),                           # drops any state not in either group
  aes(x = WEEKLY_WAGE, fill = Group, colour = Group)
) +
  geom_density(alpha = 0.35, linewidth = 0.8, adjust = 1.2) +
  scale_fill_manual(values   = c("Treatment (GA/ID/MT/SC/LA/AR)" = "#E24B4A",
                                 "Control"                       = "#378ADD")) +
  scale_colour_manual(values = c("Treatment (GA/ID/MT/SC/LA/AR)" = "#E24B4A",
                                 "Control"                       = "#378ADD")) +
  
  scale_x_continuous(labels = dollar_format()) +
  labs(
    title    = "Density of weekly wages by group (2004–2014)",
    subtitle = "Density scaling adjusts for different group sample sizes",
    x = "Weekly wage (USD)", y = "Density", fill = "Group", colour = "Group"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

ggsave("graph2_wage_density_all_states.png", p2, width = 10, height = 6, dpi = 150)
cat("Saved: graph2_wage_density_all_states.png\n")

# ---- Graphs 3–6: Parallel trends by cohort × outcome ----------------
# Two cohorts defined by policy year:
#   2008 cohort: Idaho (ID), Louisiana (LA), Arkansas (AR)
#   2010 cohort: South Carolina (SC), Montana (MT), Georgia (GA)
# Fixed controls: Florida (FL), California (CA), Ohio (OH),
#                 Wyoming (WY), Arizona (AZ)

plot_cohort_trends <- function(data,
                               y_col,
                               y_label,
                               cohort_codes,
                               cohort_colors,
                               ctrl_codes,
                               policy_year,
                               title_text,
                               filename,
                               y_format = comma_format()) {
  
  # Treatment state data
  treat_data <- data %>%
    filter(STATE_CODE %in% cohort_codes) %>%
    rename(y_val = all_of(y_col)) %>%
    drop_na(y_val)
  
  # Individual control state lines (FL, CA, OH, WY, AZ)
  ctrl_data <- data %>%
    filter(STATE_CODE %in% ctrl_codes) %>%
    rename(y_val = all_of(y_col)) %>%
    drop_na(y_val)
  
  last_yr      <- max(treat_data$YEAR, na.rm = TRUE)
  treat_labels <- treat_data %>% filter(YEAR == last_yr)
  ctrl_labels  <- ctrl_data  %>% filter(YEAR == last_yr)
  
  p <- ggplot() +
    # Control state lines — individual thin grey lines
    geom_line(
      data = ctrl_data,
      aes(x = YEAR, y = y_val, group = STATE_CODE),
      colour = "grey60", linewidth = 0.7
    ) +
    geom_point(
      data = ctrl_data,
      aes(x = YEAR, y = y_val, group = STATE_CODE),
      colour = "grey60", size = 1.4
    ) +
    # Control state labels — simple geom_text, no repel
    geom_text(
      data    = ctrl_labels,
      aes(x = YEAR, y = y_val, label = STATE_CODE),
      colour  = "grey45",
      hjust   = -0.2,
      size    = 2.8,
      fontface = "bold"
    ) +
    # Treatment state lines
    geom_line(
      data = treat_data,
      aes(x = YEAR, y = y_val,
          colour = STATE_CODE, group = STATE_CODE),
      linewidth = 1.3
    ) +
    geom_point(
      data = treat_data,
      aes(x = YEAR, y = y_val, colour = STATE_CODE),
      size = 2.2
    ) +
    # Treatment state labels — simple geom_text, no repel
    geom_text(
      data    = treat_labels,
      aes(x = YEAR, y = y_val,
          label = STATE_CODE, colour = STATE_CODE),
      hjust    = -0.2,
      size     = 3.4,
      fontface = "bold",
      show.legend = FALSE
    ) +
    # Policy year — dotted vertical line on the exact x-axis tick
    geom_vline(xintercept = policy_year,
               linetype = "dotted", colour = "grey20", linewidth = 1.0) +
    scale_colour_manual(values = cohort_colors, name = "Treatment state") +
    scale_x_continuous(breaks = 2004:2014,
                       expand = expansion(mult = c(0.02, 0.10))) +
    scale_y_continuous(labels = y_format) +
    coord_cartesian(clip = "off") +
    labs(
      title    = title_text,
      subtitle = paste0("Grey = controls (FL, CA, OH, WY, AZ)",
                        " | Policy year: ", policy_year),
      x = "Year", y = y_label
    ) +
    theme_minimal(base_size = 12) +
    theme(legend.position = "bottom",
          axis.text.x     = element_text(angle = 45, hjust = 1),
          plot.subtitle   = element_text(size = 9.5, colour = "grey40"))
  
  ggsave(filename, p, width = 13, height = 7, dpi = 150)
  cat("Saved:", filename, "\n")
  invisible(p)
}

# Cohort definitions
cohort_2008_codes  <- c("ID", "LA", "AR")
cohort_2008_colors <- treat_colors[cohort_2008_codes]

cohort_2010_codes  <- c("SC", "MT", "GA")
cohort_2010_colors <- treat_colors[cohort_2010_codes]

# ---- Graph 3: 2008 cohort — Weekly Wage ----------------------------
plot_cohort_trends(
  data          = table_summary_wages,
  y_col         = "mean_weekly_wage",
  y_label       = "Average weekly wage (USD)",
  cohort_codes  = cohort_2008_codes,
  cohort_colors = cohort_2008_colors,
  ctrl_codes    = ctrl_states,
  policy_year   = 2008,
  title_text    = "Parallel trends (2008 cohort: ID, LA, AR) — Weekly Wage",
  filename      = "graph3_parallel_trends_2008_wage.png",
  y_format      = dollar_format()
)

# ---- Graph 4: 2008 cohort — J2J Mobility ---------------------------
plot_cohort_trends(
  data          = table_summary_j2j,
  y_col         = "j2j_annual",
  y_label       = "Annual J2J flows (count)",
  cohort_codes  = cohort_2008_codes,
  cohort_colors = cohort_2008_colors,
  ctrl_codes    = ctrl_states,
  policy_year   = 2008,
  title_text    = "Parallel trends (2008 cohort: ID, LA, AR) — J2J Mobility",
  filename      = "graph4_parallel_trends_2008_j2j.png"
)

# ---- Graph 5: 2010 cohort — Weekly Wage ----------------------------
plot_cohort_trends(
  data          = table_summary_wages,
  y_col         = "mean_weekly_wage",
  y_label       = "Average weekly wage (USD)",
  cohort_codes  = cohort_2010_codes,
  cohort_colors = cohort_2010_colors,
  ctrl_codes    = ctrl_states,
  policy_year   = 2010,
  title_text    = "Parallel trends (2010 cohort: SC, MT, GA) — Weekly Wage",
  filename      = "graph5_parallel_trends_2010_wage.png",
  y_format      = dollar_format()
)

# ---- Graph 6: 2010 cohort — J2J Mobility ---------------------------
plot_cohort_trends(
  data          = table_summary_j2j,
  y_col         = "j2j_annual",
  y_label       = "Annual J2J flows (count)",
  cohort_codes  = cohort_2010_codes,
  cohort_colors = cohort_2010_colors,
  ctrl_codes    = ctrl_states,
  policy_year   = 2010,
  title_text    = "Parallel trends (2010 cohort: SC, MT, GA) — J2J Mobility",
  filename      = "graph6_parallel_trends_2010_j2j.png"
)

cat("\n=== All outputs saved. Ready for submission. ===\n")

# ============================================================
# SECTION 3: TWFE REGRESSIONS
# ============================================================
# Treatment states modelled separately by cohort year and
# enforceability direction to avoid pooling opposite effects.
#   Model A — LA + ID (2008, increase)
#   Model B — AR     (2008, decrease)
#   Model C — GA     (2010, increase)
#   Model D — SC + MT(2010, decrease)
# Each model uses flat-score control states (control_fips).
# ============================================================

# ---- Helper function to build standardized datasets ---------------------------
create_model_dataset <- function(data, treatment_fips, control_fips, treat_year, outcome_type = "cps") {
  # Filter data to treatment + control states
  df <- data %>% 
    filter(STATEFIP %in% c(treatment_fips, control_fips)) %>%
    mutate(
      treated    = if_else(STATEFIP %in% treatment_fips, 1L, 0L),
      post       = if_else(YEAR >= treat_year, 1L, 0L),
      treat_yr   = treat_year,
      DID        = treated * post,
      STATE_f    = factor(STATE_CODE),
      YEAR_f     = factor(YEAR),
      YEAR_num   = as.numeric(YEAR)
    )
  
  # Add individual controls for CPS data only
  if (outcome_type == "cps") {
    df <- df %>%
      mutate(
        FEMALE     = as.integer(SEX == 2),
        race_black = as.integer(RACE == 200),
        race_asian = as.integer(RACE %in% c(651, 652, 700)),
        race_other = as.integer(RACE %in% c(300, 801:830)),
        EDUC_CAT   = factor(case_when(
          EDUC < 60         ~ "lths",
          EDUC == 60        ~ "hs",
          EDUC %in% 65:90   ~ "somecol",
          EDUC >= 100       ~ "college",
          TRUE              ~ NA_character_
        ), levels = c("lths", "hs", "somecol", "college")),
        OCC_CAT    = factor(case_when(
          OCC %in% 10:430   ~ "mgmt",
          OCC %in% 500:960  ~ "professional",
          OCC %in% 1000:1560 ~ "service",
          OCC %in% 1600:2960 ~ "sales_office",
          OCC %in% 3000:3540 ~ "farming",
          OCC %in% 3600:4650 ~ "construction",
          OCC %in% 4700:5940 ~ "production",
          OCC %in% 6000:9750 ~ "transport",
          TRUE              ~ NA_character_
        )),
        IND_CAT    = factor(case_when(
          IND %in% 170:490   ~ "agriculture",
          IND %in% 570:690   ~ "mining",
          IND == 770         ~ "construction",
          IND %in% 1070:3990 ~ "manufacturing",
          IND %in% 4070:4590 ~ "wholesale",
          IND %in% 4670:5790 ~ "retail",
          IND %in% 6070:6390 ~ "transport",
          IND %in% 6470:6780 ~ "information",
          IND %in% 6870:7190 ~ "finance",
          IND %in% 7270:7790 ~ "professional",
          IND %in% 7860:8470 ~ "education_health",
          IND %in% 8560:8690 ~ "leisure",
          IND %in% 8770:9290 ~ "other_services",
          IND %in% 9370:9590 ~ "public_admin",
          TRUE               ~ NA_character_
        ))
      ) %>%
      droplevels()
  }
  
  return(df)
}

# ---- Build separate datasets per model ----------------------------------------
# Control group mean of the outcome variable
# Computed BEFORE stacking — on the full data_cps for the relevant cohort window
# Use the control states only (treated == 0) and the pre-treatment period

ctrl_mean_wage_2008 <- data_cps %>%
  filter(treated == 0,
         STATEFIP %in% control_fips,
         YEAR < 2008) %>%
  summarise(
    mean_log_weekly_wage = weighted.mean(log_weekly_wage, ASECWT, na.rm = TRUE)
  )

ctrl_mean_wage_2010 <- data_cps %>%
  filter(treated == 0,
         STATEFIP %in% control_fips,
         YEAR < 2010) %>%
  summarise(
    mean_log_weekly_wage = weighted.mean(log_weekly_wage, ASECWT, na.rm = TRUE)
  )

cat("Control mean wages (pre-2008):",
    round(ctrl_mean_wage_2008$mean_log_weekly_wage, 4), "log points\n")

cat("Control mean wages (pre-2010):",
    round(ctrl_mean_wage_2010$mean_log_weekly_wage, 4), "log points\n")

ctrl_mean_j2j_2008 <- j2j_annual %>%
  filter(treated == 0,
         STATEFIP %in% control_fips,
         YEAR < 2008) %>%
  summarise(mean_j2j = mean(j2j_annual, na.rm = TRUE))

ctrl_mean_j2j_2010 <- j2j_annual %>%
  filter(treated == 0,
         STATEFIP %in% control_fips,
         YEAR < 2010) %>%
  summarise(mean_j2j = mean(j2j_annual, na.rm = TRUE))

cat("Control mean J2J (pre-2008):", round(ctrl_mean_j2j_2008$mean_j2j, 0), "\n")
cat("Control mean J2J (pre-2010):", round(ctrl_mean_j2j_2010$mean_j2j, 0), "\n")

# Model A: Louisiana (22) + Idaho (16) — 2008 cohort, increase
cps_A <- create_model_dataset(data_cps, c(16L, 22L), control_fips, 2008L, "cps")
j2j_A <- create_model_dataset(j2j_annual, c(16L, 22L), control_fips, 2008L, "j2j")

# Model B: Arkansas (5) — 2008 cohort, decrease
cps_B <- create_model_dataset(data_cps, 5L, control_fips, 2008L, "cps")
j2j_B <- create_model_dataset(j2j_annual, 5L, control_fips, 2008L, "j2j")

# Model C: Georgia (13) — 2010 cohort, increase
# Georgia's 1.7% dip in 2008 is treated as negligible (below the 2.5% threshold,
# driven by a single survey question). Treatment year is 2010.
cps_C <- create_model_dataset(data_cps, 13L, control_fips, 2010L, "cps")
j2j_C <- create_model_dataset(j2j_annual, 13L, control_fips, 2010L, "j2j")

# Model D: South Carolina (45) + Montana (30) — 2010 cohort, decrease
cps_D <- create_model_dataset(data_cps, c(45L, 30L), control_fips, 2010L, "cps")
j2j_D <- create_model_dataset(j2j_annual, c(45L, 30L), control_fips, 2010L, "j2j")

# ---- Run TWFE regressions — wages ---------------------------------
# Model 1 (no controls), Model 2 (core controls) and Model 3 (all controls) for each dataset
# Factor variables rebuilt per dataset after droplevels()

run_wage_models <- function(df, label) {
  df <- droplevels(df)
  
  # feols() absorbs STATE_f + YEAR_f via the Frisch-Waugh-Lovell theorem —
  # no dummy matrix is ever materialised, so memory use stays low regardless
  # of how many categories EDUC_CAT / OCC_CAT / IND_CAT have.
  # Cluster SEs by state are specified once in the call.
  
  # ---- Model 1: no controls ----
  # enf_score (ω_st) is the continuous enforceability index; τ is the coefficient of interest
  m1 <- feols(log_weekly_wage ~ enf_score | STATE_f + YEAR_f,
              data = df, cluster = ~STATE_f)

  # ---- Model 2: core controls (age, sex, race) ----
  m2 <- feols(log_weekly_wage ~ enf_score + AGE + I(AGE^2) + FEMALE +
                race_black + race_asian + race_other | STATE_f + YEAR_f,
              data = df, weights = ~ASECWT, cluster = ~STATE_f)

  # ---- Model 3: all controls (+ education, occupation, industry) ----
  m3 <- feols(log_weekly_wage ~ enf_score + AGE + I(AGE^2) + FEMALE +
                race_black + race_asian + race_other +
                EDUC_CAT + OCC_CAT + IND_CAT | STATE_f + YEAR_f,
              data = df, weights = ~ASECWT, cluster = ~STATE_f)

  df$YEAR_num_demeaned <- df$YEAR_num - mean(df$YEAR_num, na.rm = TRUE)

  m4 <- feols(
    log_weekly_wage ~ enf_score + AGE + I(AGE^2) + FEMALE +
      race_black + race_asian + race_other + EDUC_CAT + OCC_CAT + IND_CAT +
      STATE_f:YEAR_num_demeaned +
      STATE_f + YEAR_f,
    data = df, weights = ~ASECWT, cluster = ~STATE_f
  )

  # Convert coeftable to matrix — same structure as coeftest(), so
  # print_reg_table() and model_stats() work unchanged.
  se1 <- as.matrix(summary(m1)$coeftable)
  se2 <- as.matrix(summary(m2)$coeftable)
  se3 <- as.matrix(summary(m3)$coeftable)
  se4 <- as.matrix(summary(m4)$coeftable)
  
  cat("\n===", label, "— WAGES ===\n")
  cat("Model 1 (no controls):\n");   print(se1["enf_score", ])
  cat("Model 2 (core controls):\n"); print(se2["enf_score", ])
  cat("Model 3 (all controls):\n");  print(se3["enf_score", ])
  cat("Model 4 (state trends):\n");  print(se4["enf_score", ])
  
  list(m1 = m1, m2 = m2, m3 = m3,m4 = m4,
       se1 = se1, se2 = se2, se3 = se3, se4 = se4)
}

results_A_wage <- run_wage_models(cps_A, "Model A: LA + ID (2008, increase)")
results_B_wage <- run_wage_models(cps_B, "Model B: AR (2008, decrease)")
results_C_wage <- run_wage_models(cps_C, "Model C: GA (2010, increase)")
results_D_wage <- run_wage_models(cps_D, "Model D: SC + MT (2010, decrease)")

# ---- Run TWFE regressions — J2J mobility --------------------------

run_j2j_model <- function(df, label) {
  m1  <- feols(j2j_annual ~ enf_score | STATE_f + YEAR_f,
               data = df, cluster = ~STATE_f)
  m2  <- feols(j2j_annual ~ enf_score +
                 STATE_f:YEAR_num |
                 STATE_f + YEAR_f,
               data = df, cluster = ~STATE_f)
  se1 <- as.matrix(summary(m1)$coeftable)
  se2 <- as.matrix(summary(m2)$coeftable)

  cat("\n===", label, "— J2J ===\n")
  print(se1["enf_score", ])
  
  list(m1 = m1, m2 = m2, se1 = se1, se2 = se2)
}


results_A_j2j <- run_j2j_model(j2j_A, "Model A: LA + ID (2008, increase)")
results_B_j2j <- run_j2j_model(j2j_B, "Model B: AR (2008, decrease)")
results_C_j2j <- run_j2j_model(j2j_C, "Model C: GA (2010, increase)")
results_D_j2j <- run_j2j_model(j2j_D, "Model D: SC + MT (2010, decrease)")

# ---- Output tables ------------------------------------------------
# Stargazer-style layout: one table per treatment group,
# models side-by-side, with model-fit statistics at the bottom.

# Helper: significance stars
sig_stars <- function(p) {
  ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.10, "*", "")))
}

# Helper: extract model-fit statistics — handles both feols and lm objects
model_stats <- function(m) {
  if (is.null(m)) return(list(n="", r2="", ar2="", rse="", f=""))
  
  if (inherits(m, "fixest")) {
    # Within R² / within Adj R² match what lm() with explicit dummies reports
    r2v  <- r2(m, type = "wr2")
    ar2v <- r2(m, type = "war2")
    # RSE = sqrt(SSR / df_residual); df.residual() accounts for absorbed FEs
    rse_val <- sqrt(sum(residuals(m)^2) / df.residual(m))
    list(
      n   = formatC(nobs(m), format = "d", big.mark = ","),
      r2  = sprintf("%.4f", r2v),
      ar2 = sprintf("%.4f", ar2v),
      rse = sprintf("%.4f (df = %d)", rse_val, df.residual(m)),
      f   = ""    # fixest uses Wald chi-sq, not classic F — omitted
    )
  } else {
    s <- summary(m)
    f <- s$fstatistic
    list(
      n   = formatC(nobs(m), format = "d", big.mark = ","),
      r2  = sprintf("%.4f", s$r.squared),
      ar2 = sprintf("%.4f", s$adj.r.squared),
      rse = sprintf("%.4f (df = %d)", s$sigma, s$df[2]),
      f   = if (!is.null(f))
        sprintf("%.2f (df = %g; %g)%s", f[1], f[2], f[3],
                sig_stars(pf(f[1], f[2], f[3], lower.tail = FALSE)))
      else ""
    )
  }
}

# Main table printer
# cols:      named list of se objects (name = column header)
# ms:        named list of lm objects (same names, for fit stats)
# ctrl_mean: optional scalar — pre-treatment mean of the outcome for control states
#            shown in every column (it is a data property, not model-specific)
print_reg_table <- function(cols, ms, title, dep_var, ctrl_mean = NULL) {
  fe_pat <- "^STATE_f|^YEAR_f|^\\(Intercept\\)|\\.cl"
  W      <- 22   # width per model column
  LW     <- 32   # width for row labels
  NC     <- length(cols)
  BAR    <- strrep("=", LW + NC * W)
  bar    <- strrep("-", LW + NC * W)
  
  # Collect all non-FE variable names across all models.
  # Treatment terms (DID / DID_increase / DID_decrease) are always shown first.
  all_vars <- unique(unlist(lapply(cols, function(se) {
    if (is.null(se)) return(NULL)
    rownames(se)[!grepl(fe_pat, rownames(se))]
  })))
  treat_terms <- c("enf_score", "DID", "DID_increase", "DID_decrease")
  all_vars <- c(
    intersect(treat_terms, all_vars),          # treatment vars first, in order
    setdiff(all_vars, treat_terms)             # then all other controls
  )
  
  # Print header
  cat(BAR, "\n")
  cat(title, "\n")
  cat("Dependent variable:", dep_var, "\n")
  cat(bar, "\n")
  hdr <- sprintf("%-*s", LW, "")
  for (nm in names(cols)) hdr <- paste0(hdr, sprintf("%*s", W, nm))
  cat(hdr, "\n", bar, "\n", sep = "")
  
  # Coefficient rows — coefficient then (SE) on the line below
  for (v in all_vars) {
    coef_line <- sprintf("%-*s", LW, v)
    se_line   <- sprintf("%-*s", LW, "")
    for (se in cols) {
      if (!is.null(se) && v %in% rownames(se)) {
        r   <- se[v, ]
        coef_line <- paste0(coef_line,
                            sprintf("%*s", W, sprintf("%.4f%s", r["Estimate"], sig_stars(r["Pr(>|t|)"]))))
        se_line   <- paste0(se_line,
                            sprintf("%*s", W, sprintf("(%.4f)", r["Std. Error"])))
      } else {
        coef_line <- paste0(coef_line, sprintf("%*s", W, ""))
        se_line   <- paste0(se_line,   sprintf("%*s", W, ""))
      }
    }
    cat(coef_line, "\n", se_line, "\n", sep = "")
  }
  
  # Fit statistics
  cat(bar, "\n")
  stat_line <- function(label, vals) {
    row <- sprintf("%-*s", LW, label)
    for (v in vals) row <- paste0(row, sprintf("%*s", W, v))
    cat(row, "\n")
  }
  stats <- lapply(ms, model_stats)
  stat_line("Observations",        sapply(stats, `[[`, "n"))
  stat_line("R²",                  sapply(stats, `[[`, "r2"))
  stat_line("Adjusted R²",         sapply(stats, `[[`, "ar2"))
  stat_line("Residual Std. Error", sapply(stats, `[[`, "rse"))
  stat_line("F Statistic",         sapply(stats, `[[`, "f"))

  # Control mean pre-treatment — same value across all columns
  if (!is.null(ctrl_mean)) {
    cm_str <- sprintf("%.4f", ctrl_mean)
    stat_line("Control Mean (pre-treat.)", rep(cm_str, length(cols)))
  }

  cat(BAR, "\n")
  cat("Note: *p<0.1; **p<0.05; ***p<0.01\n")
  cat("      State-clustered robust standard errors in parentheses\n")
  cat("      State FE and Year FE absorbed via Frisch-Waugh-Lovell (feols)\n")
  cat("      R² reported is within-R² (variation within state-year cells)\n")
  if (!is.null(ctrl_mean))
    cat("      Control Mean: weighted mean of outcome for control states in pre-treatment period\n")
  cat("\n")
}

# ---- Section 3 output — Wages ----
sink("results_continuous_wages.txt")
cat("Effect of NCA Enforceability Change on Log Weekly Wage\n")
cat("TWFE DiD | State & Year FE | SEs clustered by state\n\n")

for (mod in list(
  list(res = results_A_wage, label = "Model A: LA + ID (2008, increase)",
       ctrl_mean = ctrl_mean_wage_2008$mean_log_weekly_wage),
  list(res = results_B_wage, label = "Model B: AR (2008, decrease)",
       ctrl_mean = ctrl_mean_wage_2008$mean_log_weekly_wage),
  list(res = results_C_wage, label = "Model C: GA (2010, increase)",
       ctrl_mean = ctrl_mean_wage_2010$mean_log_weekly_wage),
  list(res = results_D_wage, label = "Model D: SC + MT (2010, decrease)",
       ctrl_mean = ctrl_mean_wage_2010$mean_log_weekly_wage)
)) {
  print_reg_table(
    cols = list(
      "(1) No Controls"    = mod$res$se1,
      "(2) Core Controls"  = mod$res$se2,
      "(3) All Controls"   = mod$res$se3,
      "(4) State Trends"   = mod$res$se4
    ),
    ms = list(
      "(1) No Controls"    = mod$res$m1,
      "(2) Core Controls"  = mod$res$m2,
      "(3) All Controls"   = mod$res$m3,
      "(4) State Trends"   = mod$res$m4
    ),
    title     = mod$label,
    dep_var   = "Log Weekly Wage",
    ctrl_mean = mod$ctrl_mean
  )
}

cat("(1) No controls\n")
cat("(2) Core controls: age, age², sex, race dummies (ref: white)\n")
cat("(3) All controls: + education category, occupation category, industry category\n")
cat("(4) State Trends")
sink()
cat("Saved: results_wages.txt\n")

# ---- Section 3 output — J2J Mobility ----
sink("results_continuous_j2j.txt")
cat("Effect of NCA Enforceability Change on Annual J2J Flows\n")
cat("TWFE DiD | State & Year FE | SEs clustered by state\n\n")

for (mod in list(
  list(res = results_A_j2j, label = "Model A: LA + ID (2008, increase)",
       ctrl_mean = ctrl_mean_j2j_2008$mean_j2j),
  list(res = results_B_j2j, label = "Model B: AR (2008, decrease)",
       ctrl_mean = ctrl_mean_j2j_2008$mean_j2j),
  list(res = results_C_j2j, label = "Model C: GA (2010, increase)",
       ctrl_mean = ctrl_mean_j2j_2010$mean_j2j),
  list(res = results_D_j2j, label = "Model D: SC + MT (2010, decrease)",
       ctrl_mean = ctrl_mean_j2j_2010$mean_j2j)
)) {
  print_reg_table(
    cols = list(
      "(1) No Controls"  = mod$res$se1,
      "(2) State Trends" = mod$res$se2
    ),
    ms = list(
      "(1) No Controls"  = mod$res$m1,
      "(2) State Trends" = mod$res$m2
    ),
    title     = mod$label,
    dep_var   = "Annual J2J Flows",
    ctrl_mean = mod$ctrl_mean
  )
}

sink()
cat("Saved: results_j2j.txt\n")
# ============================================================
# SECTION 4: EVENT STUDY
# ============================================================
# Run separately for each of the four datasets (A, B, C, D).
# Reference period = -1 (one year before treatment).
# event_time computed from treat_yr set in each dataset above.
# ============================================================

# the event study regressions use i(event_time_bin, treated, ref=-1).
add_event_time <- function(df) {
  df %>%
    mutate(
      event_time = YEAR - treat_yr,
      event_time_bin = case_when(
        event_time <= -4 ~ -4L,
        event_time >=  4 ~  4L,
        TRUE             ~ as.integer(event_time)
      ),
      event_f = relevel(factor(event_time_bin), ref = "-1")
    )
}

cps_A <- add_event_time(cps_A)
cps_B <- add_event_time(cps_B)
cps_C <- add_event_time(cps_C)
cps_D <- add_event_time(cps_D)

j2j_A <- add_event_time(j2j_A)
j2j_B <- add_event_time(j2j_B)
j2j_C <- add_event_time(j2j_C)
j2j_D <- add_event_time(j2j_D)


# Event study using feols() + manual ggplot2.
#
# WHY feols and not lm:
#   lm() + model.matrix expands STATE_f into ~20 dummies. Because `treated`
#   equals exactly STATE_fID + STATE_fLA (etc.), lm()'s internal QR then
#   flags the treated:event_f interaction columns as near-singular and sets
#   them to NA. The "safety pass" removes them → evt_terms is empty → blank plot.
#   feols() absorbs STATE_f + YEAR_f via FWL and never builds that dummy matrix,
#   so the i() interaction coefficients are always estimated cleanly.
#
# WHY manual ggplot and not iplot():
#   iplot() tries to reconstruct the event-time axis from fixest's internal
#   bin representation. When bins are created from a capped integer variable
#   (event_time_bin ∈ {-4,...,4}) rather than a continuous time variable, the
#   axis resolution fails and all y-values come out as NA. Building the chart
#   ourselves from coeftable() bypasses this completely.
run_event_study <- function(df, outcome, label, filename,
                            individual_controls = FALSE) {

  d_evt <- filter(df, event_time_bin >= -4 & event_time_bin <= 4) %>%
    droplevels()

  # i(event_time_bin, treated, ref = -1):
  #   creates one dummy per unique value of event_time_bin (except -1),
  #   multiplied by treated (numeric 0/1).
  #   Coefficient names: "treated:event_time_bin::-4", ..., "treated:event_time_bin::4"
  fml <- if (individual_controls) {
    as.formula(paste0(
      outcome,
      " ~ i(event_time_bin, treated, ref = -1)",
      " + AGE + I(AGE^2) + FEMALE + race_black + race_asian + race_other",
      " | STATE_f + YEAR_f"
    ))
  } else {
    as.formula(paste0(
      outcome,
      " ~ i(event_time_bin, treated, ref = -1)",
      " | STATE_f + YEAR_f"
    ))
  }

  m <- if (individual_controls) {
    feols(fml, data = d_evt, weights = ~ASECWT, cluster = ~STATE_f, notes = FALSE)
  } else {
    feols(fml, data = d_evt, cluster = ~STATE_f, notes = FALSE)
  }

  # ---- Extract event-study coefficients from coeftable ----
  # coeftable() never contains NAs for i() terms — feols handles rank
  # deficiency internally via the within-transformation.
  ct        <- as.data.frame(coeftable(m))
  evt_mask  <- grepl("event_time_bin", rownames(ct))

  if (!any(evt_mask)) {
    cat("WARNING: No i() terms found in coeftable for", label, "\n")
    return(invisible(NULL))
  }

  evt_names <- rownames(ct)[evt_mask]
  evt_coefs <- ct[evt_mask, "Estimate"]
  evt_ses   <- ct[evt_mask, "Std. Error"]

  # Parse the event-time integer from fixest coefficient names.
  evt_times <- as.integer(gsub(".*::(-?[0-9]+).*", "\\1", evt_names))

  # Add the reference period (t = -1) manually: β = 0 by construction
  plot_df <- data.frame(
    event_time = c(evt_times, -1L),
    coef       = c(evt_coefs,  0),
    se         = c(evt_ses,    0),
    stringsAsFactors = FALSE
  ) %>%
    arrange(event_time) %>%
    mutate(
      ci_lo    = coef - 1.96 * se,
      ci_hi    = coef + 1.96 * se,
      pt_shape = ifelse(event_time == -1L, 1L, 16L)  # 1 = open circle (ref), 16 = filled
    )

  # ---- ggplot2 event study chart ----
  p <- ggplot(plot_df, aes(x = event_time, y = coef)) +
    geom_hline(yintercept = 0,    linetype = "dashed", colour = "grey40") +
    geom_vline(xintercept = -0.5, linetype = "dotted", colour = "steelblue",
               alpha = 0.7) +
    geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
                alpha = 0.15, fill = "steelblue") +
    geom_line(colour = "steelblue") +
    geom_point(aes(shape = pt_shape), size = 3, colour = "steelblue") +
    scale_shape_identity(guide = "none") +
    scale_x_continuous(breaks = -4:4) +
    labs(
      title   = paste0("Event Study: ", label),
      x       = "Years relative to policy change",
      y       = "Estimated effect (vs. year −1)",
      caption = paste("Shaded band = 95% CI  |  Dotted line = treatment onset",
                      " |  Open circle = reference period (t = −1)")
    ) +
    theme_minimal(base_size = 12)

  print(p)                                               
  ggsave(filename, p, width = 10, height = 6, dpi = 150) 
  cat("Saved:", filename, "\n")

  # Helper: run Wald chi-square test on a named subset of coefficients.
  # Returns list(W, df, p) and prints results to the active sink.
  wald_test <- function(names_vec, period_label) {
    if (length(names_vec) == 0) return(invisible(NULL))
    beta <- coef(m)[names_vec]
    V    <- vcov(m)[names_vec, names_vec, drop = FALSE]
    W    <- tryCatch(
      as.numeric(t(beta) %*% solve(V) %*% beta),
      error = function(e) NA_real_
    )
    df_W  <- length(names_vec)
    p_val <- if (!is.na(W)) pchisq(W, df = df_W, lower.tail = FALSE) else NA_real_
    cat(sprintf("\n--- %s Wald test: %s ---\n", period_label, label))
    cat(sprintf("H0: all %s coefficients jointly = 0\n", tolower(period_label)))
    cat("Terms tested:", paste(names_vec, collapse = ", "), "\n")
    if (!is.na(W)) {
      cat(sprintf("Chi-sq(%d) = %.4f,  p-value = %.4f\n", df_W, W, p_val))
    } else {
      cat("Wald statistic could not be computed (VCV sub-matrix singular).\n")
      cat("Note: this occurs when there is only 1 treated cluster (e.g. Model B: AR).\n")
    }
    invisible(list(W = W, df = df_W, p = p_val))
  }

  # ---- Pre-trend test: H0 = all event_time < -1 coefficients are 0 ----
  # event_time == -1 is the reference period (β ≡ 0 by construction, excluded).
  # Rejection → pre-treatment trends differ between treated and control → parallel
  # trends assumption is violated.
  pre_mask  <- !is.na(evt_times) & (evt_times < -1)
  pre_names <- evt_names[pre_mask]
  pre_test  <- wald_test(pre_names, "Pre-trend")
  cat("\n")

  invisible(list(model = m, pre_test = pre_test))
}

# ---- Event studies — wages (core controls) and J2J (no individual controls) ----
# Hypothesis test output also saved to results_event_study.txt
# Each call is wrapped in tryCatch so one failing model does not abort the rest.

safe_es <- function(...) {
  tryCatch(
    withCallingHandlers(
      run_event_study(...),
      warning = function(w) {
        cat("WARNING (muffled):", conditionMessage(w), "\n")
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      cat("ERROR:", conditionMessage(e), "\n")
      invisible(NULL)
    }
  )
}
tryCatch({
  sink("results_continuous_event_study.txt")
  
cat("================================================================\n")
cat(" Event Study Results- Pre-Trend Joint Tests\n")
cat(" Test: Wald chi-square with state-clustered SEs\n")
cat("================================================================\n")

es_A_wage <- safe_es(cps_A, "log_weekly_wage",
                     "Model A: LA + ID (2008, increase) — Wages",
                     "continuous_es_A_wage.png", individual_controls = TRUE)

es_B_wage <- safe_es(cps_B, "log_weekly_wage",
                     "Model B: AR (2008, decrease) — Wages",
                     "continuous_es_B_wage.png", individual_controls = TRUE)

es_C_wage <- safe_es(cps_C, "log_weekly_wage",
                     "Model C: GA (2010, increase) — Wages",
                     "continuous_es_C_wage.png", individual_controls = TRUE)

es_D_wage <- safe_es(cps_D, "log_weekly_wage",
                     "Model D: SC + MT (2010, decrease) — Wages",
                     "continuous_es_D_wage.png", individual_controls = TRUE)

es_A_j2j <- safe_es(j2j_A, "j2j_annual",
                    "Model A: LA + ID (2008, increase) — J2J",
                    "continuous_es_A_j2j.png", individual_controls = FALSE)

es_B_j2j <- safe_es(j2j_B, "j2j_annual",
                    "Model B: AR (2008, decrease) — J2J",
                    "continuous_es_B_j2j.png", individual_controls = FALSE)

es_C_j2j <- safe_es(j2j_C, "j2j_annual",
                    "Model C: GA (2010, increase) — J2J",
                    "continuous_es_C_j2j.png", individual_controls = FALSE)

es_D_j2j <- safe_es(j2j_D, "j2j_annual",
                    "Model D: SC + MT (2010, decrease) — J2J",
                    "continuous_es_D_j2j.png", individual_controls = FALSE)

sink()   # explicit close — no on.exit needed
}, error = function(e) {
  if (sink.number() > 0) sink()   # close sink if open when error occurs
  cat("ERROR in event study block:", conditionMessage(e), "\n")
})

cat("\n=== Event studies complete ===\n")
cat("Plots: es_A_wage.png through es_D_j2j.png\n")
cat("Tests: results_event_study.txt\n")

# SECTION 4b: STATE-SPECIFIC TRENDS EVENT STUDY ---------
# ============================================================
# Run for Models A, B, D only — parallel trends rejected (p < 0.001).
# Model C (Georgia) passes parallel trends (p = 0.72); included for
# completeness only and noted as such in the output.

run_event_study_trends <- function(df, outcome, label, filename,
                                   individual_controls = FALSE) {
  
  # Ensure YEAR_num exists for the δs·t term
  if (!"YEAR_num" %in% names(df)) df$YEAR_num <- as.numeric(df$YEAR)
  
  d_evt <- filter(df, event_time_bin >= -4 & event_time_bin <= 4) %>%
    droplevels()
  
  # STATE_f:YEAR_num goes in the linear part of the formula (before |)
  # feols() does NOT de-mean interaction terms that interact a FE variable
  # with a continuous variable — it estimates δ_s as the between-state
  # variation in slopes, then absorbs the within-state demeaned residual
  fml <- if (individual_controls) {
    as.formula(paste0(
      outcome,
      " ~ i(event_time_bin, treated, ref = -1)",
      " + AGE + I(AGE^2) + FEMALE + race_black + race_asian + race_other",
      " + STATE_f:YEAR_num",    # δs·t: state-specific linear trend
      " | STATE_f + YEAR_f"
    ))
  } else {
    as.formula(paste0(
      outcome,
      " ~ i(event_time_bin, treated, ref = -1)",
      " + STATE_f:YEAR_num",    # δs·t: state-specific linear trend
      " | STATE_f + YEAR_f"
    ))
  }
  
  m <- if (individual_controls) {
    feols(fml, data = d_evt, weights = ~ASECWT, cluster = ~STATE_f, notes = FALSE)
  } else {
    feols(fml, data = d_evt, cluster = ~STATE_f, notes = FALSE)
  }
  
  ct       <- as.data.frame(coeftable(m))
  evt_mask <- grepl("event_time_bin", rownames(ct))
  
  if (!any(evt_mask)) {
    cat("WARNING: No i() terms found in coeftable for", label, "\n")
    return(invisible(NULL))
  }
  
  evt_names <- rownames(ct)[evt_mask]
  evt_coefs <- ct[evt_mask, "Estimate"]
  evt_ses   <- ct[evt_mask, "Std. Error"]
  evt_times <- as.integer(gsub(".*::(-?[0-9]+).*", "\\1", evt_names))
  
  plot_df <- data.frame(
    event_time = c(evt_times, -1L),
    coef       = c(evt_coefs,  0),
    se         = c(evt_ses,    0),
    stringsAsFactors = FALSE
  ) %>%
    arrange(event_time) %>%
    mutate(
      ci_lo    = coef - 1.96 * se,
      ci_hi    = coef + 1.96 * se,
      pt_shape = ifelse(event_time == -1L, 1L, 16L)
    )
  
  p <- ggplot(plot_df, aes(x = event_time, y = coef)) +
    geom_hline(yintercept = 0,    linetype = "dashed", colour = "grey40") +
    geom_vline(xintercept = -0.5, linetype = "dotted", colour = "steelblue",
               alpha = 0.7) +
    geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi),
                alpha = 0.15, fill = "steelblue") +
    geom_line(colour = "steelblue") +
    geom_point(aes(shape = pt_shape), size = 3, colour = "steelblue") +
    scale_shape_identity(guide = "none") +
    scale_x_continuous(breaks = -4:4) +
    labs(
      title   = paste0("Event Study (State Trends): ", label),
      x       = "Years relative to policy change",
      y       = "Estimated effect vs. year (deviation from state trend)",
      caption = paste(
        "State-specific linear trendsincluded.",
        "Pre-period coefficients test deviation from each state's own linear trend.",
        "Shaded band = 95% CI  |  Open circle = reference (t = -1)"
      )
    ) +
    theme_minimal(base_size = 12)
  
  print(p)
  ggsave(filename, p, width = 10, height = 6, dpi = 150)
  cat("Saved:", filename, "\n")
  
  wald_test_tr <- function(names_vec, period_label) {
    if (length(names_vec) == 0) return(invisible(NULL))
    beta  <- coef(m)[names_vec]
    V     <- vcov(m)[names_vec, names_vec, drop = FALSE]
    W     <- tryCatch(
      as.numeric(t(beta) %*% solve(V) %*% beta),
      error = function(e) NA_real_
    )
    df_W  <- length(names_vec)
    p_val <- if (!is.na(W)) pchisq(W, df = df_W, lower.tail = FALSE) else NA_real_
    cat(sprintf("\n--- %s Wald test (state trends): %s ---\n", period_label, label))
    cat("Terms tested:", paste(names_vec, collapse = ", "), "\n")
    if (!is.na(W)) {
      cat(sprintf("Chi-sq(%d) = %.4f,  p-value = %.4f\n", df_W, W, p_val))
    } else {
      cat("Wald statistic could not be computed (VCV sub-matrix singular).\n")
    }
    invisible(list(W = W, df = df_W, p = p_val))
  }
  
  pre_mask  <- !is.na(evt_times) & (evt_times < -1)
  pre_test  <- wald_test_tr(evt_names[pre_mask],  "Pre-trend")
  cat("\n")
  
  invisible(list(model = m, pre_test = pre_test))
}

safe_es_tr <- function(...) {
  tryCatch(
    withCallingHandlers(
      run_event_study_trends(...),
      warning = function(w) {
        cat("WARNING (muffled):", conditionMessage(w), "\n")
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      cat("ERROR:", conditionMessage(e), "\n")
      invisible(NULL)
    }
  )
}

tryCatch({
  sink("results_continuous_event_study_trends.txt")
  
  cat("================================================================\n")
  cat(" Event Study — State-Specific Linear Trends\n")
  cat(" Pre-trend H0: deviation from each state's OWN trend = 0\n")
  cat(" Test: Wald chi-square with state-clustered SEs\n")
  cat("================================================================\n")
  
  # Models A, B, D: parallel trends rejected — state trends are the primary fix
  cat("\n--- Model A: LA + ID (2008, increase) ---\n")
  es_A_wage_tr <- safe_es_tr(cps_A, "log_weekly_wage",
                             "Model A: LA + ID (2008, increase) \u2014 Wages",
                             "continuous_es_A_wage_trends.png", individual_controls = TRUE)
  es_A_j2j_tr  <- safe_es_tr(j2j_A, "j2j_annual",
                             "Model A: LA + ID (2008, increase) \u2014 J2J",
                             "continuous_es_A_j2j_trends.png",  individual_controls = FALSE)
  
  cat("\n--- Model B: AR (2008, decrease) ---\n")
  es_B_wage_tr <- safe_es_tr(cps_B, "log_weekly_wage",
                             "Model B: AR (2008, decrease) \u2014 Wages",
                             "continuous_es_B_wage_trends.png", individual_controls = TRUE)
  es_B_j2j_tr  <- safe_es_tr(j2j_B, "j2j_annual",
                             "Model B: AR (2008, decrease) \u2014 J2J",
                             "continuous_es_B_j2j_trends.png",  individual_controls = FALSE)
  
  cat("\n--- Model D: SC + MT (2010, decrease) ---\n")
  es_D_wage_tr <- safe_es_tr(cps_D, "log_weekly_wage",
                             "Model D: SC + MT (2010, decrease) \u2014 Wages",
                             "continuous_es_D_wage_trends.png", individual_controls = TRUE)
  es_D_j2j_tr  <- safe_es_tr(j2j_D, "j2j_annual",
                             "Model D: SC + MT (2010, decrease) \u2014 J2J",
                             "continuous_es_D_j2j_trends.png",  individual_controls = FALSE)
  
  # Model C: Georgia — parallel trends holds (p=0.72); included for completeness
  cat("\n--- Model C: GA (2010, increase) ---\n")
  es_C_wage_tr <- safe_es_tr(cps_C, "log_weekly_wage",
                             "Model C: GA (2010, increase) \u2014 Wages",
                             "continuous_es_C_wage_trends.png", individual_controls = TRUE)
  
  sink()
}, error = function(e) {
  if (sink.number() > 0) sink()
  cat("ERROR in state trends event study block:", conditionMessage(e), "\n")
})

cat("Saved: results_event_study_trends.txt\n")
cat("Plots: es_A_wage_trends.png, es_A_j2j_trends.png\n")
cat("       es_B_wage_trends.png, es_B_j2j_trends.png\n")
cat("       es_D_wage_trends.png, es_D_j2j_trends.png\n")
cat("       es_C_wage_trends.png (completeness only)\n")

# ============================================================
# SECTION 5: ROBUSTNESS CHECKS
# ============================================================
# Two checks:
#   1. Run binary DiD models using DiD instead of continuous enf_score
#   2. Each treatment state run individually against the full control pool

# ============================================================
# ---- Check 1: Binary specification ----

run_binary_models <- function(df, label) {
  df <- droplevels(df)
  
  # Binary DiD with all controls
  m_binary <- feols(log_weekly_wage ~ DID + AGE + I(AGE^2) + FEMALE +
                      race_black + race_asian + race_other +
                      EDUC_CAT + OCC_CAT + IND_CAT | STATE_f + YEAR_f,
                    data = df, weights = ~ASECWT, cluster = ~STATE_f)
  
  se_binary <- as.matrix(summary(m_binary)$coeftable)
  
  cat("\n===", label, "— BINARY SPECIFICATION ===\n")
  print(se_binary["DID", ])
  
  list(model = m_binary, se = se_binary)
}

# Run binary models for each dataset
binary_A <- run_binary_models(cps_A, "Model A: LA + ID (2008, increase)")
binary_B <- run_binary_models(cps_B, "Model B: AR (2008, decrease)")
binary_C <- run_binary_models(cps_C, "Model C: GA (2010, increase)")
binary_D <- run_binary_models(cps_D, "Model D: SC + MT (2010, decrease)")

# ---- J2J Binary specification ---------------------------------
# Run binary DiD models for J2J using DID instead of continuous enf_score

run_binary_j2j_models <- function(df, label) {
  df <- droplevels(df)
  
  # Binary DiD for J2J (no individual controls needed for aggregate data)
  m_binary <- feols(j2j_annual ~ DID | STATE_f + YEAR_f,
                    data = df, cluster = ~STATE_f)
  
  se_binary <- as.matrix(summary(m_binary)$coeftable)
  
  cat("\n===", label, "— J2J BINARY SPECIFICATION ===\n")
  print(se_binary["DID", ])
  
  list(model = m_binary, se = se_binary)
}

# Run J2J binary models for each dataset
binary_A_j2j <- run_binary_j2j_models(j2j_A, "Model A: LA + ID (2008, increase)")
binary_B_j2j <- run_binary_j2j_models(j2j_B, "Model B: AR (2008, decrease)")
binary_C_j2j <- run_binary_j2j_models(j2j_C, "Model C: GA (2010, increase)")
binary_D_j2j <- run_binary_j2j_models(j2j_D, "Model D: SC + MT (2010, decrease)")

# Output binary specification results (both wages and J2J)
sink("results_continuous_binary.txt")
cat("Robustness Check 1: Binary DiD Specification\n")
cat("TWFE DiD | State & Year FE | SEs clustered by state\n\n")

# Wages section
cat("=== WAGES ===\n")
print_reg_table(
  cols = list(
    "Model A (LA+ID)" = binary_A$se,
    "Model B (AR)"     = binary_B$se,
    "Model C (GA)"     = binary_C$se,
    "Model D (SC+MT)"  = binary_D$se
  ),
  ms = list(
    "Model A (LA+ID)" = binary_A$model,
    "Model B (AR)"     = binary_B$model,
    "Model C (GA)"     = binary_C$model,
    "Model D (SC+MT)"  = binary_D$model
  ),
  title   = "Binary DiD Specification (DID instead of continuous enf_score)",
  dep_var = "Log Weekly Wage"
)

cat("Note: Binary specification uses DID = treated * post\n")
cat("      All controls: age, age², sex, race, education, occupation, industry (ref: white)\n")
# J2J section
cat("\n=== J2J MOBILITY ===\n")
print_reg_table(
  cols = list(
    "Model A (LA+ID)" = binary_A_j2j$se,
    "Model B (AR)"     = binary_B_j2j$se,
    "Model C (GA)"     = binary_C_j2j$se,
    "Model D (SC+MT)"  = binary_D_j2j$se
  ),
  ms = list(
    "Model A (LA+ID)" = binary_A_j2j$model,
    "Model B (AR)"     = binary_B_j2j$model,
    "Model C (GA)"     = binary_C_j2j$model,
    "Model D (SC+MT)"  = binary_D_j2j$model
  ),
  title   = "Binary DiD Specification - J2J (DID instead of continuous enf_score)",
  dep_var = "Annual J2J Flows"
)

cat("Note: Binary specification uses DID = treated * post\n")
cat("      No individual controls for aggregate state-year J2J data\n")
sink()
cat("Saved: results_continuous_binary.txt\n")

# ---- Check 2: Individual treatment states ----
# Each state is isolated by keeping only that state plus all control states.
# Reveals whether pooled results (e.g. LA+ID together) are driven by one state.

run_single_state <- function(df, state_code, label) {
  d  <- df %>% filter(STATE_CODE == state_code | treated == 0) %>% droplevels()
  m  <- feols(log_weekly_wage ~ enf_score + AGE + I(AGE^2) + FEMALE +
                race_black + race_asian + race_other | STATE_f + YEAR_f,
              data = d, weights = ~ASECWT, cluster = ~STATE_f)
  se <- as.matrix(summary(m)$coeftable)
  cat("\n===", label, "===\n")
  print(se["enf_score", ])
  invisible(list(model = m, se = se))
}

# 2008 cohort
rc1_ID <- run_single_state(cps_A, "ID", "Idaho alone (2008, increase)")
rc1_LA <- run_single_state(cps_A, "LA", "Louisiana alone (2008, increase)")
rc1_AR <- run_single_state(cps_B, "AR", "Arkansas alone (2008, decrease)")

# 2010 cohort
rc1_GA <- run_single_state(cps_C, "GA", "Georgia alone (2010, increase)")
rc1_SC <- run_single_state(cps_D, "SC", "South Carolina alone (2010, decrease)")
rc1_MT <- run_single_state(cps_D, "MT", "Montana alone (2010, decrease)")

# Output — one table with all six states side by side
sink("results_continuous_robustness_individual_states.txt")
cat("Robustness Check 1: Individual State Results\n")
cat("TWFE DiD (core controls) | State & Year FE | SEs clustered by state\n\n")

print_reg_table(
  cols = list(
    "Idaho (↑)"       = rc1_ID$se,
    "Louisiana (↑)"   = rc1_LA$se,
    "Arkansas (↓)"    = rc1_AR$se,
    "Georgia (↑)"     = rc1_GA$se,
    "S. Carolina (↓)" = rc1_SC$se,
    "Montana (↓)"     = rc1_MT$se
  ),
  ms = list(
    "Idaho (↑)"       = rc1_ID$model,
    "Louisiana (↑)"   = rc1_LA$model,
    "Arkansas (↓)"    = rc1_AR$model,
    "Georgia (↑)"     = rc1_GA$model,
    "S. Carolina (↓)" = rc1_SC$model,
    "Montana (↓)"     = rc1_MT$model
  ),
  title   = "Individual Treatment States vs Full Flat-Score Control Pool",
  dep_var = "Log Weekly Wage"
)
sink()
cat("Saved: results_robustness_individual_states.txt\n")

