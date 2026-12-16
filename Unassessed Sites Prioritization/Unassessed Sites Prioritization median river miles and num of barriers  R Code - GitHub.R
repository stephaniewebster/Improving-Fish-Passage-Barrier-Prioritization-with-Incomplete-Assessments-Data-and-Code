# Incomplete Assessment Prioritization Scenarios 


setwd()

library(tidyverse)
library(readxl)
library(ggplot2)
library(boot)


#################### Load Data ####################
df <- read_xlsx("All Runs Results 0.60 V2.xlsx")  #0.60 cutoff



#################### Data Preparation #################### 
# Name groups
groups <- c("Control", "All Passable", "All Barriers", "Predicted Scores")

#designate number of barriers and river miles gained as their own objects
breaking_cols <- c(
  "BreakingBarrier_Control",
  "BreakingBarrier_Run1",
  "BreakingBarrier_Run2",
  "BreakingBarrier_Run4"
)

gain_cols <- c(
  "GainMiles_Control",
  "GainMiles_Run1",
  "GainMiles_Run2",
  "GainMiles_Run4"
)


#designate simulated assessed sites for each group as its own object
replace_cols <- c(
  "SimulatedUnassessed_Control",
  "SimulatedUnassessed_Run1",
  "SimulatedUnassessed_Run2",
  "SimulatedUnassessed_Run4"
)


#Make new table in long format for analysis 
long_dat <- map_dfr(seq_along(groups), function(i) {
  
  tibble(
    HUC8 = df$HUC8,
    Group = groups[i],
    BreakingBarrier = str_to_lower(
      as.character(df[[breaking_cols[i]]])
    ),
    GainMiles = as.numeric(df[[gain_cols[i]]]),
    Replaced = str_to_lower(
      as.character(df[[replace_cols[i]]])
    )  
  )
})

#Check new table
head(long_dat)


# Make summary table for each group containing the number of barriers
# and median river miles gained
summary_dat <- long_dat %>%
  group_by(Group) %>%
  summarise(
    N = n(),
    Barriers = sum(BreakingBarrier == "yes", na.rm = TRUE),
    MedianGainMiles = median(GainMiles, na.rm = TRUE),
    Replaced = sum(Replaced == "yes", na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Group = dplyr::recode(Group, "Control" = "Observed"),
    Group = factor(
      Group,
      levels = c(
        "Observed",
        "All Passable",
        "All Barriers",
        "Predicted Scores"
      )
    )
  )

summary_dat


#################### Plot ####################
### Number of Barriers Plot
barrier_plot <- ggplot(
  summary_dat,
  aes(x = Group, y = Barriers, fill = Group)
) +
  geom_col(width = 0.7) +
  
  scale_fill_manual(
    values = c(
      "Observed" = "#4D4D4D",
      "All Passable" = "#3182BD",
      "All Barriers" = "#DE2D26",
      "Predicted Scores" = "goldenrod"
    )
  ) +
  
  labs(
    x = NULL,
    y = "Number of Barriers"
  ) +
  
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

barrier_plot


### Median river miles gained plot
gain_plot <- ggplot(
  summary_dat,
  aes(x = Group, y = MedianGainMiles, fill = Group)
) +
  geom_col(width = 0.7) +
  
  scale_fill_manual(
    values = c(
      "Observed" = "#4D4D4D",
      "All Passable" = "#3182BD",
      "All Barriers" = "#DE2D26",
      "Predicted Scores" = "goldenrod"
    )
  ) +
  
  labs(
    x = NULL,
    y = "Median River Miles Gained"
  ) +
  
  theme_classic(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    )
  )

gain_plot











################################ This following section is trying to account for variation among HUCs (Unsuccessful)
huc8_gain <- long_dat %>%
  group_by(Group, HUC8) %>%
  summarise(
    MedianGainHUC8 = median(GainMiles, na.rm = TRUE),
    NumberReplaced = sum(Replaced == "yes", na.rm = TRUE),
    .groups = "drop"
  )


### Calculate scenario-level median and IQR of HUC8 medians
scenario_gain <- huc8_gain %>%
  group_by(Group) %>%
  summarise(
    MedianGain = median(MedianGainHUC8, na.rm = TRUE),
    Q1GainHUC8 = quantile(MedianGainHUC8, 0.25, na.rm = TRUE),
    Q3GainHUC8 = quantile(MedianGainHUC8, 0.75, na.rm = TRUE),
    .groups = "drop"
  )


### Set scenario order
scenario_gain$Group <- factor(
  scenario_gain$Group,
  levels = groups
)

huc8_gain$Group <- factor(
  huc8_gain$Group,
  levels = groups
)


### River Miles gained plot
gain_plot <- ggplot(
  scenario_gain,
  aes(x = Group, y = MedianGain)
) +
  
  # Interquartile range of HUC8-specific medians
  geom_linerange(
    aes(
      ymin = Q1GainHUC8,
      ymax = Q3GainHUC8
    ),
    linewidth = 0.8,
    color = "black"
  )  +
  
  # Individual HUC8 medians
  geom_point(
    data = huc8_gain %>%
      filter(!is.na(MedianGainHUC8)),
    aes(
      x = Group,
      y = MedianGainHUC8,
      shape = factor(NumberReplaced)
    ),
    position = position_jitter(
      width = 0.08,
      height = 0
    ),
    size = 4,
    fill = "white",
    color = "black",
    stroke = 1
  ) +
  
  # Scenario-level median
  geom_point(
    aes(fill = Group),
    shape = 21,
    size = 6,
    color = "black",
    stroke = 1
  ) +
  
  # Scenario colors
  scale_fill_manual(
    values = c(
      "Control" = "#4D4D4D",
      "All Passable" = "#2CA25F",
      "All Barriers" = "#DE2D26",
      "Predicted Scores" = "#3182BD"
    )
  ) +
  
  # Number of replaced sites
  scale_shape_manual(
    values = c(
      "0" = 21,
      "4" = 22,
      "9" = 23,
      "31" = 24
    ),
    name = "Number of replaced sites"
  ) +
  
  # Log scale because of large HUC8 values
  scale_y_log10() +
  
  labs(
    x = NULL,
    y = "River Miles Gained"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    ),
    legend.position = "right"
  )

gain_plot


##################################################################################
### Number of replaced sites vs. median river miles gained

ggplot(
  huc8_gain,
  aes(
    x = NumberReplaced,
    y = MedianGainHUC8,
    color = Group,
    shape = Group
  )
) +
  geom_point(size = 4) +
  
  scale_color_manual(
    values = c(
      "Control" = "#4D4D4D",
      "All Passable" = "#2CA25F",
      "All Barriers" = "#DE2D26",
      "Predicted Scores" = "#3182BD"
    )
  ) +
  
  scale_y_log10() +
  
  labs(
    x = "Number of replaced sites",
    y = "Median River Miles Gained",
    color = "Scenario",
    shape = "Scenario"
  ) +
  
  theme_classic(base_size = 14)


########################################################################
#Instead of treating the scenarios as four independent groups, calculate the change from Control within each HUC8:

### Calculate median river miles gained for each HUC8 within each scenario
huc8_gain <- long_dat %>%
  group_by(Group, HUC8) %>%
  summarise(
    MedianGainHUC8 = median(GainMiles, na.rm = TRUE),
    NumberReplaced = sum(Replaced == "yes", na.rm = TRUE),
    .groups = "drop"
  )

### Reshape HUC8 data so each scenario is a separate column
huc8_change <- huc8_gain %>%
  select(HUC8, Group, MedianGainHUC8) %>%
  pivot_wider(
    names_from = Group,
    values_from = MedianGainHUC8
  )

huc8_change


### Calculate change in median river miles gained relative to Control
huc8_change <- huc8_change %>%
  mutate(
    Change_AllPassable = `All Passable` - Control,
    Change_AllBarriers = `All Barriers` - Control,
    Change_Predicted = `Predicted Scores` - Control
  )

huc8_change


### Convert changes to long format for plotting
change_long <- huc8_change %>%
  select(
    HUC8,
    Change_AllPassable,
    Change_AllBarriers,
    Change_Predicted
  ) %>%
  pivot_longer(
    cols = starts_with("Change_"),
    names_to = "Scenario",
    values_to = "Change"
  ) %>%
  mutate(
    Scenario = recode(
      Scenario,
      "Change_AllPassable" = "All Passable",
      "Change_AllBarriers" = "All Barriers",
      "Change_Predicted" = "Predicted Scores"
    )
  )


### Plot change in median river miles gained relative to Control

ggplot(
  change_long,
  aes(
    x = Scenario,
    y = Change
  )
) +
  
  # Zero line = no change from Control
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.7
  ) +
  
  # Individual HUC8 changes
  geom_point(
    position = position_jitter(
      width = 0.08,
      height = 0
    ),
    size = 4,
    fill = "white",
    color = "black",
    stroke = 1
  ) +
  
  # Median change across HUC8s
  stat_summary(
    fun = median,
    geom = "point",
    shape = 21,
    size = 6,
    fill = "black",
    color = "black"
  ) +
  
  # IQR
  stat_summary(
    fun.data = function(y) {
      data.frame(
        ymin = quantile(y, 0.25, na.rm = TRUE),
        ymax = quantile(y, 0.75, na.rm = TRUE)
      )
    },
    geom = "errorbar",
    width = 0.15,
    linewidth = 0.8
  ) +
  
  labs(
    x = NULL,
    y = "Change in Median River Miles Gained\n(relative to Control)"
  ) +
  
  theme_classic(base_size = 14) +
  
  theme(
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    ),
    legend.position = "right"
  )


########################################### Bootstrapping?

### Function to calculate the median
median_fun <- function(data, indices) {
  median(data[indices], na.rm = TRUE)
}


### Calculate 95% bootstrap CI for the median within each group
bootstrap_summary <- long_dat %>%
  group_by(Group) %>%
  summarise(
    MedianGainMiles = median(GainMiles, na.rm = TRUE),
    
    boot_results = list(
      boot(
        data = GainMiles[!is.na(GainMiles)],
        statistic = median_fun,
        R = 2000
      )
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    CI_lower = map_dbl(
      boot_results,
      ~ quantile(.x$t, 0.025, na.rm = TRUE)
    ),
    CI_upper = map_dbl(
      boot_results,
      ~ quantile(.x$t, 0.975, na.rm = TRUE)
    )
  ) %>%
  select(Group, MedianGainMiles, CI_lower, CI_upper)

bootstrap_summary
### Combine bootstrap with Huc-level data
gain_plot_dat <- bootstrap_summary
