## USAPI Marine Debris R Script

library(tidyverse)
library(ggplot2)
library(scales)
library(knitr)
library(DescTools)


####################################
##### SOURCES OF MARINE DEBRIS #####
####################################
#load sources data
usapi_sources <- read.csv("DATA/usapi_sources.csv")


# Define source columns
source_vars <- c(
  "SUP",
  "fishing_gear",
  "littering",
  "runoff",
  "solid_waste",
  "natural_disasters",
  "ADV")

# Publication-friendly labels
source_labels <- c(
  SUP = "Single-Use Plastics",
  fishing_gear = "Fishing Gear",
  littering = "Illegal Littering\n& Dumping",
  runoff = "Stormwater &\nUrban Runoff",
  solid_waste = "Solid Waste\nManagement",
  natural_disasters = "Natural Disasters",
  ADV = "ADV")

source_colors <-(values = c(
  "Illegal Littering\n& Dumping"= "#fde725",
  "Single-Use Plastics" = "#90d743",
  "Solid Waste\nManagement" = "#35b779",
  "Stormwater &\nUrban Runoff" = "#21918c",
  "Natural Disasters" = "#31688e",
  "Fishing Gear" = "#443983",
  "ADV" = "#440154"))


# Source order (bottom to top in horizontal plots)
source_order <- c(
  "Illegal Littering\n& Dumping",
  "Single-Use Plastics",
  "Solid Waste\nManagement",
  "Stormwater &\nUrban Runoff",
  "Natural Disasters",
  "Fishing Gear",
  "ADV")


# Convert to long format
source_long <- usapi_sources %>%
  select(-job)%>%
  pivot_longer(
    cols = c(-location),
    names_to = "source",
    values_to = "selected") %>%
  mutate(
    source = factor(source),
    selected = as.numeric(selected)) %>%
  mutate(
    source_label = recode(source, !!!source_labels),
    source_label = factor(
      source_label,
      levels = source_order))


# Calculate overall percentages
overall_sources <- source_long %>%
  group_by(source) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") %>%
  mutate(
    source_label = recode(
      as.character(source),
      !!!source_labels),
    source_label = factor(
      source_label,
      levels = c(
        source_labels["ADV"],
        source_labels["fishing_gear"],
        source_labels["natural_disasters"],
        source_labels["runoff"],
        source_labels["solid_waste"],
        source_labels["SUP"],
        source_labels["littering"])))

overall_sources <- overall_sources %>%
  mutate(
    panel_label = paste0(
      "USAPI (n=", nrow(usapi_sources), ")"))



# Overall USAPI plot
usapi_sources_plot <- ggplot(
  overall_sources,
  aes(x = percent,
      y = source_label,
      fill = source_label)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(
      label = paste0(
        round(percent, 1), "% (n = ", n_selected, ")")),
    hjust = -0.1,
    size = 3 ) +
  facet_wrap(~panel_label) +
  scale_x_continuous(
    limits = c(0, 120),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)) +
  scale_fill_manual(values = source_colors) +
  labs(
    x = NULL,
    y = NULL) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(size = 9),
    strip.background = element_rect(
      fill = "white",
      color = "black",
      linewidth = 0.6),
    strip.text = element_text(
      face = "bold",
      size = 10),
    strip.placement = "outside")

usapi_sources_plot
ggsave("PLOTS/usapi_sources_plot.png", width = 7, height = 6)


### LOCATION PLOT

# Calculate location sample sizes
location_n <- usapi_sources %>%
  filter(!is.na(location)) %>%
  count(location, name = "n_location")

# Calculate location-specific percentages
location_source_summary <- source_long %>%
  filter(!is.na(location)) %>%
  group_by(location, source_label) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") %>%
  left_join(location_n, by = "location") %>%
  mutate(
    location_label = paste0(
      location, " (n=", n_location, ")"))

# Preserve location order from original dataset
location_source_summary <- location_source_summary %>%
  mutate(
    location_label = factor(
      location_label,
      levels = unique(location_label)))

# Location-specific horizontal bar plots
location_source_plot <- ggplot(
  location_source_summary,
  aes(
    x = percent,
    y = source_label,
    fill = source_label)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(
      label = paste0(round(percent, 1), "%")),
    hjust = -0.1,
    size = 3) +
  facet_wrap(
    ~location_label,
    ncol = 3)+
  scale_x_continuous(
    limits = c(0, 120),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)) +
  scale_fill_manual(values = source_colors) +
  scale_y_discrete(limits = rev)+
  labs(
    x = "Respondents selecting priority (%)",
    y = NULL) +
  theme_classic() +
  theme(legend.position = "none",
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size = 9),
        axis.title.x = element_text(size = 10),
        strip.text = element_text(
          face = "bold",
          size = 10),
        panel.spacing = unit(1, "lines"))

location_source_plot
ggsave("PLOTS/location_source_plot.png", width = 7, height = 6)






# percent of respondents selecting each source
overall_sources <- source_long %>%
  group_by(source) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop")

overall_sources


# Cochran's Q test
#Question: Are some sources of marine debris selected more frequently than others across the USAPI?

CochranQTest(
  as.matrix(usapi_sources[, sources]))

# YES - p <0.001 

# Post-hoc analysis using McNemar Test

# Create all possible pairs of impacts
sources_pairs <- combn(sources_vars, 2, simplify = FALSE)

# Run pairwise McNemar tests
mcnemar_results_sources <- map_dfr(sources_pairs, function(pair) {
  
  test <- mcnemar.test(
    table(
      usapi_sources[[pair[1]]],
      usapi_sources[[pair[2]]]
    ),
    correct = TRUE)
  tibble(
    source1 = pair[1],
    source2 = pair[2],
    statistic = unname(test$statistic),
    p_value = test$p.value)
})

# Apply Benjamini-Hochberg correction
mcnemar_results_sources <- mcnemar_results_sources %>%
  mutate(
    p_adjusted = p.adjust(p_value, method = "BH"),
    significant = p_adjusted < 0.05)

mcnemar_results_sources

# Question: Do responses differ among locations?

location_sources <- source_long %>%
  filter(!is.na(location)) %>%
  group_by(location, source) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop")

location_sources


# Run Fisher's exact test for each source
fisher_results_sources <- map_dfr(sources, function(s) {
  
  dat <- usapi_sources %>%
    filter(!is.na(location), !is.na(.data[[s]]))
  tab <- table(
    dat$location,
    dat[[s]])
  test <- fisher.test(
    tab,
    simulate.p.value = TRUE,
    B = 50000)
  tibble(
    source = s,
    p_value = test$p.value)})

# Adjust p-values using BH
fisher_results_sources <- fisher_results_sources %>%
  mutate(
    source_label = recode(source, !!!source_labels),
    p_adjusted = p.adjust(p_value, method = "BH")) %>%
  arrange(p_adjusted)

fisher_results_sources



# Generate all pairs of locations
location_pairs_sources <- combn(
  unique(usapi_sources$location),
  2,
  simplify = FALSE)

# Run pairwise Fisher tests for every source
pairwise_fisher_sources <- map_dfr(sources, function(s) {
  
  map_dfr(location_pairs_sources, function(pair) {
    dat <- usapi_sources %>%
      filter(
        location %in% pair,
        !is.na(.data[[s]]))
    tab <- table(
      factor(dat$location, levels = pair),
      dat[[s]])
    test <- fisher.test(tab)
    tibble(
      source = s,
      location1 = pair[1],
      location2 = pair[2],
      p_value = test$p.value)})})

# Apply BH correction across all 105 comparisons
pairwise_fisher_sources <- pairwise_fisher_sources %>%
  mutate(
    source_label = recode(source, !!!source_labels),
    p_adjusted = p.adjust(p_value, method = "BH")) 

pairwise_fisher_sources



###############################################################
################ IMPACTS OF MARINE DEBRIS #####################
###############################################################

#load impacts data
usapi_impacts <- read.csv("DATA/usapi_impacts.csv")

impact_vars <- c(
  "wildlife",
  "human_health",
  "food_security",
  "economic",
  "culture",
  "environmental")

impact_labels <- c(
  wildlife = "Wildlife Entanglement\n& Ingestion",
  human_health = "Human Health",
  food_security = "Food Security",
  economic = "Economic Impacts",
  culture = "Indigenous &\nCultural Practices",
  environmental = "Environmental\nDegradation")


impact_colors <- c(
  "Environmental\nDegradation"= "#fde725",
  "Human Health"= "#7ad151",
  "Food Security"= "#22a884",
  "Wildlife Entanglement\n& Ingestion" ="#2a788e",
  "Economic Impacts"= "#414487",
  "Indigenous &\nCultural Practices" = "#440154")

# Impact order (bottom to top in horizontal plots)
impact_order <- c(
  "Environmental\nDegradation",
  "Human Health",
  "Food Security",
  "Wildlife Entanglement\n& Ingestion",
  "Economic Impacts",
  "Indigenous &\nCultural Practices")



# Convert to long format
impacts_long <- usapi_impacts %>%
  select(-job)%>%
  pivot_longer(
    cols = c(-location),
    names_to = "impact",
    values_to = "selected") %>%
  mutate(
    impact = factor(impact),
    selected = as.numeric(selected)) %>%
  mutate(
    impact_label = recode(impact, !!!impact_labels),
    impact_label = factor(
      impact_label,
      levels = impact_order))


# Calculate overall percentages
overall_impacts <- impacts_long %>%
  group_by(impact) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") %>%
  mutate(
    impact_label = recode(
      as.character(impact),
      !!!impact_labels),
    impact_label = factor(
      impact_label,
      levels = c(
        impact_labels["culture"],
        impact_labels["economic"],
        impact_labels["wildlife"],
        impact_labels["food_security"],
        impact_labels["human_health"],
        impact_labels["environmental"])))

overall_impacts <- overall_impacts %>%
  mutate(
    panel_label = paste0(
      "USAPI (n=", nrow(usapi_impacts), ")"))


# Overall USAPI plot
usapi_impacts_plot <- ggplot(
  overall_impacts,
  aes(x = percent,
      y = impact_label,
      fill = impact_label)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(
      label = paste0(
        round(percent, 1), "% (n = ", n_selected, ")")),
    hjust = -0.1,
    size = 3 ) +
  facet_wrap(~panel_label) +
  scale_x_continuous(
    limits = c(0, 120),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)) +
  scale_fill_manual(values = impact_colors) +
  labs(
    x = NULL,
    y = NULL) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(size = 9),
    strip.background = element_rect(
      fill = "white",
      color = "black",
      linewidth = 0.6),
    strip.text = element_text(
      face = "bold",
      size = 10),
    strip.placement = "outside")

usapi_impacts_plot
ggsave("PLOTS/usapi_impacts_plot.png", width = 7, height = 6)


### LOCATION PLOT

# Calculate location sample sizes
location_n <- usapi_impacts %>%
  filter(!is.na(location)) %>%
  count(location, name = "n_location")

# Calculate location-specific percentages
location_impact_summary <- impacts_long %>%
  filter(!is.na(location)) %>%
  group_by(location, impact_label) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") %>%
  left_join(location_n, by = "location") %>%
  mutate(
    location_label = paste0(
      location, " (n=", n_location, ")"))

# Preserve location order from original dataset
location_impact_summary <- location_impact_summary %>%
  mutate(
    location_label = factor(
      location_label,
      levels = unique(location_label)))

# Location-specific horizontal bar plots
location_impact_plot <- ggplot(
  location_impact_summary,
  aes(
    x = percent,
    y = impact_label,
    fill = impact_label)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(
      label = paste0(round(percent, 1), "%")),
    hjust = -0.1,
    size = 3) +
  facet_wrap(
    ~location_label,
    ncol = 3)+
  scale_x_continuous(
    limits = c(0, 120),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)) +
  scale_fill_manual(values = impact_colors) +
  scale_y_discrete(limits = rev)+
  labs(
    x = "Respondents selecting priority (%)",
    y = NULL) +
  theme_classic() +
  theme(legend.position = "none",
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size = 9),
        axis.title.x = element_text(size = 10),
        strip.text = element_text(
          face = "bold",
          size = 10),
        panel.spacing = unit(1, "lines"))

location_impact_plot
ggsave("PLOTS/location_impact_plot.png", width = 7, height = 6)



# percent of respondents selecting each source
overall_impacts <- impacts_long %>%
  group_by(impact) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") 

overall_impacts



# frequency of impacts selected by location
location_impacts <- impacts_long %>%
  filter(!is.na(location)) %>%
  group_by(location, impact) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop")

location_impacts


# Cochran's Q test
#Question: Are some impacts selected more frequently than others across the USAPI?

CochranQTest(
  as.matrix(usapi_impacts[, impact_vars]))

# p < 0.001 - YES - impacts are percieved differently across the USAPI


# Post-hoc analysis using McNemar Test
# Create all possible pairs of impacts
impact_pairs <- combn(impact_vars, 2, simplify = FALSE)

# Run pairwise McNemar tests
mcnemar_results <- map_dfr(impact_pairs, function(pair) {
  test <- mcnemar.test(
    table(
      usapi_impacts[[pair[1]]],
      usapi_impacts[[pair[2]]]),
    correct = TRUE)
  tibble(
    impact1 = pair[1],
    impact2 = pair[2],
    statistic = unname(test$statistic),
    p_value = test$p.value)})

# Apply Benjamini-Hochberg correction
mcnemar_results <- mcnemar_results %>%
  mutate(
    p_adjusted = p.adjust(p_value, method = "BH"),
    significant = p_adjusted < 0.05)

mcnemar_results



# Question: Do responses differ among locations?
# Fisher's exact test 

location_tests <- map_dfr(impact_vars, function(impact) {
  test_data <- usapi_impacts %>%
    select(location, all_of(impact)) %>%
    drop_na()
  test <- fisher.test(
    table(test_data$location, test_data[[impact]]))
  tibble(
    impact = impact,
    p_value = test$p.value)})

# Correct for multiple comparisons
location_tests <- location_tests %>%
  mutate(p_adjusted = p.adjust(p_value, method = "BH"))

location_tests



# Generate all pairs of locations
location_pairs <- combn(
  unique(usapi_impacts$location),
  2,
  simplify = FALSE)

# Run pairwise Fisher's exact tests
fisher_posthoc <- map_dfr(impact_vars, function(impact) {
  map_dfr(location_pairs, function(pair) {
        dat <- usapi_impacts %>%
      filter(location %in% pair) %>%
      select(location, all_of(impact)) %>%
      drop_na()
        tab <- table(
      factor(dat$location, levels = pair),
      factor(dat[[impact]], levels = c(0, 1)))
    # Fisher's exact test
    test <- fisher.test(tab)
    tibble(
      impact = impact,
      location1 = pair[1],
      location2 = pair[2],
      p_value = test$p.value)})})

# Adjust p-values across all 90 comparisons
fisher_posthoc <- fisher_posthoc %>%
  mutate(
    p_adjusted = p.adjust(p_value, method = "BH"),
    significant = p_adjusted < 0.05)

fisher_posthoc

fisher_posthoc %>%
  filter(p_adjusted < 0.05) %>%
  arrange(impact, p_adjusted)


######################################################################
######### USAPI PRIORITY CONCERNS ####################################
######################################################################
#load priority data
usapi_priorities <- read.csv("DATA/usapi_priorities.csv")


priority_vars <- c(
  "foreign_pollution",
  "solid_waste_management",
  "public_awareness",
  "SUP_availability",
  "limited_enforcement")

priority_labels <- c(
  foreign_pollution = "Transboundary\nplastic pollution",
  public_awareness = "Public awareness",
  solid_waste_management = "Solid waste\nmanagement",
  limited_enforcement = "Limitations in regulations\n& enforcement",
  SUP_availability = "Availability of SUPs") 

priority_colors <- c(
  "Availability of SUPs" = "#fde725",
  "Limitations in regulations\n& enforcement" = "#5ec962",
  "Solid waste\nmanagement" = "#21918c",
  "Public awareness" = "#3b528b",
  "Transboundary\nplastic pollution" = "#440154")

# Priority order (bottom to top in horizontal plots)
priority_order <- c(
  "Transboundary plastic pollution",
  "Public awareness",
  "Solid waste management",
  "Limitations in regulations & enforcement",
  "Availability of SUPs")

# Convert to long format
priority_long <- usapi_priorities %>%
  pivot_longer(
    cols = c(-location),
    names_to = "priority",
    values_to = "selected") %>%
  mutate(
    priority = factor(priority),
    selected = as.numeric(selected)) %>%
  mutate(
    priority_label = recode(priority, !!!priority_labels),
    priority_label = factor(
      priority_label,
      levels = priority_order))


# Calculate overall percentages
overall_priorities <- priority_long %>%
  group_by(priority) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") %>%
  mutate(
    priority_label = recode(
      as.character(priority),
      !!!priority_labels),
    priority_label = factor(
      priority_label,
      levels = c(
        priority_labels["foreign_pollution"],
        priority_labels["public_awareness"],
        priority_labels["solid_waste_management"],
        priority_labels["limited_enforcement"],
        priority_labels["SUP_availability"])))

overall_priorities <- overall_priorities %>%
  mutate(
    panel_label = paste0(
      "USAPI (n=", nrow(usapi_priorities), ")"))

# Overall USAPI plot
usapi_priority_plot <- ggplot(
  overall_priorities,
  aes(x = percent,
    y = priority_label,
    fill = priority_label)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(
      label = paste0(
        round(percent, 1), "% (n = ", n_selected, ")")),
    hjust = -0.1,
    size = 3 ) +
  facet_wrap(~panel_label) +
  scale_x_continuous(
    limits = c(0, 120),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)) +
  scale_fill_manual(values = priority_colors) +
  labs(
    x = NULL,
    y = NULL) +
  theme_classic() +
  theme(
    legend.position = "none",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.y = element_text(size = 9),
    strip.background = element_rect(
      fill = "white",
      color = "black",
      linewidth = 0.6),
    strip.text = element_text(
      face = "bold",
      size = 10),
    strip.placement = "outside")

usapi_priority_plot
ggsave("PLOTS/usapi_priority_plot.png", width = 7, height = 6)


### LOCATION PLOT

# Calculate location sample sizes
location_n <- usapi_priorities %>%
  filter(!is.na(location)) %>%
  count(location, name = "n_location")

# Calculate location-specific percentages
location_priority_summary <- priority_long %>%
  filter(!is.na(location)) %>%
  group_by(location, priority_label) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") %>%
  left_join(location_n, by = "location") %>%
  mutate(
    location_label = paste0(
      location, " (n=", n_location, ")"))

# Preserve location order from original dataset
location_priority_summary <- location_priority_summary %>%
  mutate(
    location_label = factor(
      location_label,
      levels = unique(location_label)))

# Location-specific horizontal bar plots
location_priority_plot <- ggplot(
  location_priority_summary,
  aes(
    x = percent,
    y = priority_label,
    fill = priority_label)) +
  geom_col(width = 0.8) +
  geom_text(
    aes(
      label = paste0(round(percent, 1), "%")),
    hjust = -0.1,
    size = 3) +
  facet_wrap(
    ~location_label,
    ncol = 3)+
  scale_x_continuous(
    limits = c(0, 120),
    breaks = seq(0, 100, 20),
    expand = c(0, 0)) +
  scale_fill_manual(values = priority_colors) +
  labs(
    x = "Respondents selecting priority (%)",
    y = NULL) +
  theme_classic() +
  theme(legend.position = "none",
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(size = 9),
    axis.title.x = element_text(size = 10),
    strip.text = element_text(
      face = "bold",
      size = 10),
    panel.spacing = unit(1, "lines"))

location_priority_plot
ggsave("PLOTS/location_priority_plot.png", width = 7, height = 6)



### STATS ###

priority_summary <- usapi_priorities %>%
  pivot_longer(
    cols = all_of(priority_vars),
    names_to = "priority",
    values_to = "selected") %>%
  group_by(priority) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_responded = sum(!is.na(selected)),
    percentage = n_selected / n_responded * 100,
    .groups = "drop")

priority_summary



# percent of respondents selecting each source
overall_priorities <- priority_long %>%
  group_by(priority) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_respondents = sum(!is.na(selected)),
    percent = n_selected / n_respondents * 100,
    .groups = "drop") 

overall_priorities


# Cochran's Q test
#Question: Are some impacts selected more frequently than others across the USAPI?

CochranQTest(
  as.matrix(usapi_priorities[, priority_vars]))

# p = 0.001 - YES - priority concerns are percieved differently across the USAPI


# Post-hoc analysis using McNemar Test
# Create all possible pairs of impacts
priority_pairs <- combn(priority_vars, 2, simplify = FALSE)

# Run pairwise McNemar tests
mcnemar_results_priority <- map_dfr(priority_pairs, function(pair) {
  test <- mcnemar.test(
    table(
      usapi_priorities[[pair[1]]],
      usapi_priorities[[pair[2]]]),
    correct = TRUE)
  tibble(
    priority1 = pair[1],
    priority2 = pair[2],
    statistic = unname(test$statistic),
    p_value = test$p.value)})

# Apply Benjamini-Hochberg correction
mcnemar_results_priority <- mcnemar_results_priority %>%
  mutate(
    p_adjusted = p.adjust(p_value, method = "BH"),
    significant = p_adjusted < 0.05)

mcnemar_results_priority



# Question: Do responses differ among locations?
priority_location_summary <- usapi_priorities %>%
  pivot_longer(
    cols = all_of(priority_vars),
    names_to = "priority",
    values_to = "selected") %>%
  group_by(location, priority) %>%
  summarise(
    n_selected = sum(selected == 1, na.rm = TRUE),
    n_responded = sum(!is.na(selected)),
    percentage = n_selected / n_responded * 100,
    .groups = "drop")

priority_location_summary
# Fisher's exact test for each priority
fisher_location_results <- map_dfr(priority_vars, function(var) {
  test_data <- usapi_priorities %>%
    select(location, selected = all_of(var)) %>%
    filter(!is.na(selected)) %>%
    mutate(
      selected = factor(selected, levels = c(0, 1)))
  test_table <- table(
    test_data$location,
    test_data$selected)
  test <- fisher.test(test_table)
  tibble(
    priority = var,
    p_value = test$p.value)}) %>%
  mutate(
    p_adjusted = p.adjust(p_value, method = "BH"))

fisher_location_results



# Generate all pairs of locations
location_pairs_priorities <- combn(
  unique(usapi_priorities$location),
  2,
  simplify = FALSE)

# Run pairwise Fisher tests for every source
pairwise_fisher_priorities <- map_dfr(priority_vars, function(s) {
  
  map_dfr(location_pairs_priorities, function(pair) {
    dat <- usapi_priorities %>%
      filter(
        location %in% pair,
        !is.na(.data[[s]]))
    tab <- table(
      factor(dat$location, levels = pair),
      dat[[s]])
    test <- fisher.test(tab)
    tibble(
      priority = s,
      location1 = pair[1],
      location2 = pair[2],
      p_value = test$p.value)})})

# Apply BH correction across all 105 comparisons
pairwise_fisher_priorities <- pairwise_fisher_priorities %>%
  mutate(
    priority_label = recode(priority, !!!priority_labels),
    p_adjusted = p.adjust(p_value, method = "BH")) 

pairwise_fisher_priorities


