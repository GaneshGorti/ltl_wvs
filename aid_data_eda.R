library(haven)
library(dplyr)
library(ggplot2)
library(scales)

aid_data <- read.csv("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/data/pik_priorities_long_allwaves(05232025).csv")

aid_data$year <- as.factor(aid_data$year)

aid_data_morocco <- aid_data %>%
  filter(country == "South Africa" | country == "Morocco" | country == "Indonesia" | country == "Colombia")

#Check the number of unique respondents in each wave
unique_respondents <- aid_data_morocco %>%
  distinct(id, year, country, stakeholder) %>%
  group_by(country, year, stakeholder) %>%
  summarise(n_respondents = n(), .groups = "drop")

aid_data$policy <- as.factor(aid_data$policy)

aid_data$stakeholder <- as.factor(aid_data$stakeholder)

aid_data$sdg <- as.factor(aid_data$sdg)

#plot year and policy priorities for environment weighted by number of respondents per year
aid_data %>%
  filter(year %in% c("2017", "2024")) %>%
  count(policy)

#only if policy == environment
# Calculate total per year and environment share
# Create proportion data
prop_data <- aid_data %>%
  distinct(id, .keep_all = TRUE) %>%  # keep one row per respondent-year
  group_by(year) %>%
  summarise(
    total = n(),
    env_count = sum(policy == "Environment", na.rm = TRUE),
    proportion = env_count / total,
    .groups = "drop"
  )

# Plot proportion
plot_year <- ggplot(prop_data, aes(x = year, y = proportion, fill = year)) +
  geom_bar(stat = "identity", fill = "grey56") +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(title = "Proportion Working on Environment Policy by Year",
       x = "Year",
       y = "Share of Respondents") +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    #plot.title = element_text(hjust = 0.5, size = 14),
    legend.text = element_text(size = 8),
    legend.key.size = unit(0.2, "cm"),
    plot.margin = margin(40, 40, 40, 40),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill=NA, linewidth=.5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_year

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_year.pdf", plot = plot_year, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Plot proportions by stakeholder group
prop_data_stakeholder <- aid_data %>%
  filter(!is.na(policy), policy == "Environment") %>%
  group_by(year, stakeholder) %>%
  summarise(env_count = n(), .groups = "drop")

total_data_stakeholder <- aid_data %>%
  filter(!is.na(policy)) %>%
  group_by(year, stakeholder) %>%
  summarise(total_count = n(), .groups = "drop")

plot_data <- left_join(prop_data_stakeholder, total_data_stakeholder, by = c("year", "stakeholder")) %>%
  mutate(proportion = env_count / total_count)

plot_year_stakeholder <- ggplot(plot_data, aes(x = year, y = proportion, fill = stakeholder)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Proportion Working on Environment Policy by Year and Stakeholder",
    x = "Year",
    y = "Share of Respondents",
    fill = "Stakeholder"
  ) +
  scale_fill_brewer(palette = "Greys") +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    #plot.title = element_text(hjust = 0.5, size = 14),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill=NA, linewidth=.5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_year_stakeholder

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_year_stakeholder.pdf", plot = plot_year_stakeholder, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Importing country codes from: https://github.com/lukes/ISO-3166-Countries-with-Regional-Codes/blob/master/all/all.csv

country_codes <- read.csv("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/data/Other data/country_codes.csv")

#Merge country codes with aid_data by alpha.3 and iso
aid_data_country_codes <- left_join(aid_data, country_codes, by = c("iso" = "alpha.3"))

aid_data_country_codes$stakeholder

aid_data_country_codes <- aid_data_country_codes %>%
  filter(!is.na(region))

aid_data_country_codes <- aid_data_country_codes %>%
  filter(stakeholder == "Government Agency, Ministry or Office")

#sdg13 plots --> subsetting per unique respondent
#Step 1: Get all unique respondents per year
respondents_per_year <- aid_data_country_codes %>%
  filter(!is.na(id), !is.na(year)) %>%
  distinct(id, year, region, stakeholder)

#Step 2: Identify respondents who selected SDG13
sdg13_flags <- aid_data_country_codes %>%
  filter(sdg == "sdg13", priority == 1) %>%
  distinct(id, year, region, stakeholder) %>%
  mutate(sdg13_selected = TRUE)

#Step 3: Merge & fill missing as FALSE
sdg13_respondents <- respondents_per_year %>%
  left_join(sdg13_flags, by = c("id", "year", "region", "stakeholder")) %>%
  mutate(sdg13_selected = ifelse(is.na(sdg13_selected), FALSE, sdg13_selected))

# Step 4: Summarize by year
prop_sdg13 <- sdg13_respondents %>%
  group_by(year, region) %>%
  summarise(
    n_total = n(),
    n_sdg13 = sum(sdg13_selected),
    proportion_sdg13 = n_sdg13 / n_total,
    .groups = "drop"
  )

#calculate the number of respondents in each wave
n_respondents_wave <- respondents_per_year %>%
  group_by(year, region, stakeholder) %>%
  summarise(n_respondents = n(), .groups = "drop")

#Step 4: Plotting prop_sdg13
plot_prop_sdg13 <- ggplot(prop_sdg13, aes(x = year, y = proportion_sdg13)) +
  geom_col(fill = "grey56") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Proportion Prioritizing SDG13 by Year",
    x = "Year",
    y = "Proportion of Respondents"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) + facet_grid(~ region)

plot_prop_sdg13

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_prop_sdg13_gov.pdf", plot = plot_prop_sdg13, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#sdg13 plots --> not subsetting per unique respondent
respondents_per_year_retry <- aid_data_country_codes %>%
  filter(!is.na(id), !is.na(year))

#Step 2: Identify respondents who selected SDG13
sdg13_flags_retry <- aid_data_country_codes %>%
  filter(sdg == "sdg13", priority == 1) %>%
  distinct(id, year, region) %>%
  mutate(sdg13_selected = TRUE)

#Step 3: Merge & fill missing as FALSE
sdg13_respondents_retry <- respondents_per_year_retry %>%
  left_join(sdg13_flags_retry, by = c("id", "year", "region")) %>%
  mutate(sdg13_selected = ifelse(is.na(sdg13_selected), FALSE, sdg13_selected))

#Exclude sector = Environment and Natural Resource Management
sdg13_respondents_retry <- sdg13_respondents_retry %>%
  filter(sector != "Environment and Natural Resource Management")

#Subset to unique id, year, country, while retaining all other columns
sdg13_respondents_retry_lm <- sdg13_respondents_retry %>%
  distinct(id, year, country, .keep_all = TRUE)

sdg13_respondents_retry_lm <- lm(sdg13_selected ~ region + year + gender, data = sdg13_respondents_retry_lm)
summary(sdg13_respondents_retry_lm)

# Step 4: Summarize by year
prop_sdg13_retry <- sdg13_respondents_retry %>%
  group_by(year, region) %>%
  summarise(
    n_total = n(),
    n_sdg13 = sum(sdg13_selected),
    proportion_sdg13 = n_sdg13 / n_total,
    .groups = "drop"
  )

prop_sdg13_retry <- prop_sdg13_retry %>% filter(!is.na(region))

#Step 5: Plotting prop_sdg13
plot_prop_sdg13_retry <- ggplot(prop_sdg13_retry, aes(x = year, y = proportion_sdg13)) +
  geom_col(fill = "grey56") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "",
    x = "Year",
    y = "Proportion of Respondents"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) + facet_grid(~ region)

plot_prop_sdg13_retry

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_prop_sdg13_retry_gov.pdf", plot = plot_prop_sdg13_retry, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Finding unique countries in each region 
unique_countries_region <- aid_data_country_codes %>%
  filter(!is.na(region)) %>%
  distinct(country, region) %>%
  group_by(region) %>%
  summarise(n_countries = n(), countries = paste(country, collapse = ", "), .groups = "drop")

#sdg 7, 11, 12, 14, 15 plots --> not subsetting per unique respondent
respondents_per_year_retry_allsdg <- aid_data_country_codes %>%
  filter(!is.na(id), !is.na(year))

#Step 2: Identify respondents who selected sdg 7, 11, 12, 14, 15
sdgall_flags_retry <- aid_data_country_codes %>%
  filter(sdg %in% c("sdg7", "sdg11", "sdg12", "sdg14", "sdg15"),
         priority == 1) %>%
  distinct(id, year, region, sdg) %>%
  mutate(value = TRUE) %>%
  tidyr::pivot_wider(names_from = sdg, values_from = value, values_fill = FALSE) %>%
  dplyr::rename_with(~ paste0(.x, "_selected"), starts_with("sdg"))

#Step 3: Merge & fill missing as FALSE
sdgall_respondents_retry <- respondents_per_year_retry_allsdg %>%
  left_join(sdgall_flags_retry, by = c("id", "year", "region")) %>%
  mutate(
    sdg7_selected  = ifelse(is.na(sdg7_selected),  FALSE, sdg7_selected),
    sdg11_selected = ifelse(is.na(sdg11_selected), FALSE, sdg11_selected),
    sdg12_selected = ifelse(is.na(sdg12_selected), FALSE, sdg12_selected),
    #sdg13_selected = ifelse(is.na(sdg13_selected), FALSE, sdg13_selected),
    sdg14_selected = ifelse(is.na(sdg14_selected), FALSE, sdg14_selected),
    sdg15_selected = ifelse(is.na(sdg15_selected), FALSE, sdg15_selected)
  )

#Exclude sector = Environment and Natural Resource Management
sdgall_respondents_retry <- sdgall_respondents_retry %>%
  filter(sector != "Environment and Natural Resource Management")

# Step 4: Summarize by year
prop_sdgall_retry <- sdgall_respondents_retry %>%
  group_by(year, region) %>%
  summarise(
    n_total = n(),
    n_any_sdg = sum(sdg7_selected | sdg11_selected | sdg12_selected | 
                     sdg14_selected | sdg15_selected),
    proportion_any_sdg = n_any_sdg / n_total,
    .groups = "drop"
  )

#Drop region == is.NA
prop_sdgall_retry <- prop_sdgall_retry %>% filter(!is.na(region))

#Step 5: Plotting prop_sdg13
plot_prop_sdgall_retry <- ggplot(prop_sdgall_retry, aes(x = year, y = proportion_any_sdg)) +
  geom_col(fill = "grey56") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "",
    x = "Year",
    y = "Proportion of Respondents"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) + facet_grid(~ region)

plot_prop_sdgall_retry

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_prop_sdgall_retry_gov.pdf", plot = plot_prop_sdgall_retry, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#sdg8 plots --> not subsetting per unique respondent
respondents_per_year_retry <- aid_data_country_codes %>%
  filter(!is.na(id), !is.na(year))

#Step 2: Identify respondents who selected SDG13
sdg8_flags_retry <- aid_data_country_codes %>%
  filter(sdg == "sdg8", priority == 1) %>%
  distinct(id, year, region) %>%
  mutate(sdg8_selected = TRUE)

#Step 3: Merge & fill missing as FALSE
sdg8_respondents_retry <- respondents_per_year_retry %>%
  left_join(sdg8_flags_retry, by = c("id", "year", "region")) %>%
  mutate(sdg8_selected = ifelse(is.na(sdg8_selected), FALSE, sdg8_selected))

#find unique countries where region == europe

# #Exclude sector = Environment and Natural Resource Management
# sdg13_respondents_retry <- sdg8_respondents_retry %>%
#   filter(sector != "Environment and Natural Resource Management")

#Step 4: Summarize by year
prop_sdg8_retry <- sdg8_respondents_retry %>%
  group_by(year, region) %>%
  summarise(
    n_total = n(),
    n_sdg8 = sum(sdg8_selected),
    proportion_sdg8 = n_sdg8 / n_total,
    .groups = "drop"
  )

prop_sdg8_retry <- prop_sdg8_retry %>% filter(!is.na(region))

#Step 5: Plotting prop_sdg13
plot_prop_sdg8_retry <- ggplot(prop_sdg8_retry, aes(x = year, y = proportion_sdg8, fill = stakeholder)) +
  geom_col(fill = "grey56") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "",
    x = "Year",
    y = "Proportion of Respondents"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) + facet_grid(~ region)

plot_prop_sdg8_retry

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_prop_sdg8_retry_gov.pdf", plot = plot_prop_sdg8_retry, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#################
#MCA
#read more here: https://rpubs.com/nirmal/MCA_in_R
#also read: https://vgonzenbach.github.io/multivariate-cookbook/correspondence-analysis.html
#################

library(tidyverse)
library(FactoMineR)
library(factoextra)

# --- Step 1: Reshape your data ---
# Example: aid_data has respondent_id, wave, sdg, selected (0/1)

aid_wide <- aid_data_country_codes %>%
  pivot_wider(
    id_cols = c(id, year, country, stakeholder, region, gender, education, sector),
    names_from = sdg,
    values_from = priority,
    values_fill = list(selected = 0) # fill missing with 0
  )

aid_wide <- aid_wide %>%
  filter(sector != "Environment and Natural Resource Management")

# Now you have columns like: respondent_id, wave, SDG1, SDG2, ..., SDG13

# --- Step 2: Run MCA (for one wave) ---
# Filter to a single wave first
aid_wave_2017 <- aid_wide %>% filter(year == 2017)

# Select only the SDG columns (binary)
sdg_vars_2017 <- aid_wave_2017 %>% select(starts_with("sdg"))

# MCA requires factors, so convert 0/1 to factor
sdg_factors_2017 <- sdg_vars_2017 %>% mutate(across(everything(), as.factor))

# Run MCA
res.mca_2017 <- MCA(sdg_factors_2017, graph = FALSE)

# --- Step 3: Visualize ---
# Plot SDGs in MCA space
plot_2017 <- fviz_mca_var(res.mca_2017, repel = TRUE)

plot_2017 <- plot_2017 + labs (title = "") +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    legend.key.size = unit(0.3, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) 

plot_2017

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/mca_plot_2017_gov.pdf", plot = plot_2017, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

# You can also plot respondents (might be messy)
# fviz_mca_ind(res.mca, repel = TRUE, alpha.ind = 0.05)

# --- Step 4: Compare across waves ---
# Repeat MCA separately for each wave
# Filter to 2020
aid_wave_2020 <- aid_wide %>% filter(year == 2020)

# Select only the SDG columns (binary)
sdg_vars_2020 <- aid_wave_2020 %>% select(starts_with("sdg"))

# MCA requires factors, so convert 0/1 to factor
sdg_factors_2020 <- sdg_vars_2020 %>% mutate(across(everything(), as.factor))

# Run MCA
res.mca_2020 <- MCA(sdg_factors_2020, graph = FALSE)

# --- Step 3: Visualize ---
# Plot SDGs in MCA space
plot_2020 <- fviz_mca_var(res.mca_2020, repel = TRUE)

plot_2020 <- plot_2020 + labs (title = "") +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) 

plot_2020

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/mca_plot_2020_gov.pdf", plot = plot_2020, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

# Filter to 2024
aid_wave_2024 <- aid_wide %>% filter(year == 2024)

# Select only the SDG columns (binary)
sdg_vars_2024 <- aid_wave_2024 %>% select(starts_with("sdg"))

# MCA requires factors, so convert 0/1 to factor
sdg_factors_2024 <- sdg_vars_2024 %>% mutate(across(everything(), as.factor))

# Run MCA
res.mca_2024 <- MCA(sdg_factors_2024, graph = FALSE)

# --- Step 3: Visualize ---
# Plot SDGs in MCA space
plot_2024 <- fviz_mca_var(res.mca_2024, repel = TRUE)

plot_2024 <- plot_2024 + labs (title = "") +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  ) 

plot_2024

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/mca_plot_2024_gov.pdf", plot = plot_2024, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#################
#Wave data 
#################
data_wave_2017 <- read.csv("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/data/pik_data_deliverable_28042025/pik_2017.csv")

data_wave_2020 <- read.csv("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/data/pik_data_deliverable_28042025/pik_2020.csv")

data_wave_2024 <- read.csv("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/data/pik_data_deliverable_28042025/pik_2024.csv")

data_wave_2020$Q7a_2_f <- as.factor(data_wave_2020$Q7a_2)

data_wave_2020$Q7a_2_n <- as.numeric(data_wave_2020$Q7a_2_f)

#Look at how respondents respond to question on SDGs in country priorities using 2024 wave 
data_wave_2024$q7_f <- as.factor(data_wave_2024$q7)

table(data_wave_2024$q7_f)

#Remove "Don't know / Not sure", -99,  and empty responses
data_wave_2024_subset <- data_wave_2024 %>%
  filter(!q7_f %in% c("Don't know / Not sure", "", "-99"))

#Need to match country code with the data_Wave first using q1 and name
data_wave_2024_subset <- left_join(data_wave_2024_subset, country_codes, by = c("q1" = "name"))
data_wave_2024_subset <- data_wave_2024_subset %>%
  filter(!is.na(region))

#Calculate proportion of respondents per region for each of q7 categories
prop_q7_region <- data_wave_2024_subset %>%
  group_by(region, q7_f) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(region) %>%
  mutate(total = sum(n),
         proportion = n / total) %>%
  ungroup()

#plot the proportions
plot_q7_region <- ggplot(prop_q7_region, aes(x = region, y = proportion, fill = q7_f)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "",
    x = "Region",
    y = "Proportion of Respondents",
    fill = "SDG Influence"
  ) +
  scale_fill_brewer(palette = "Greys") +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_q7_region

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_q7_region.pdf", plot = plot_q7_region, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Checking how many are citizens of the country in 2020 and 2024 
table(data_wave_2020$Q39)
table(data_wave_2024$q41)

##########
#2020 data -- citizen vs non-citizen and climate prioritization
##########
#Make -99, Prefer not to say and empty responses as NA for citizenship question in 2020 // note the question does not specifically ask for citizenship
data_wave_2020 <- data_wave_2020 %>%
  mutate(Q39 = ifelse(Q39 %in% c("-99", "Prefer not to say", ""), NA, Q39))

#Create a binary variable coded as if the response is not -99 for Q6_28 and no if the response is -99
data_wave_2020 <- data_wave_2020 %>%
  mutate(Q6_28_binary = ifelse(Q6_28 == "-99", "No", "Yes"))

#Subset to remove NAs
data_wave_2020_climteaction_citizen <- data_wave_2020 %>%
  filter(!is.na(Q39))

#Create a proportion of respondents who prioritized Q6_28 by Q39 using country (Q1)
prop_climateaction_citizen <- data_wave_2020_climteaction_citizen %>%
  group_by(Q1, Q39, Q6_28_binary) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(Q39) %>%
  mutate(total = sum(n),
         proportion = n / total) %>%
  ungroup()

data_wave_2020$Q6_28_binary <- as.factor(data_wave_2020$Q6_28_binary)
data_wave_2020$Q6_28_binary <- as.numeric(data_wave_2020$Q6_28_binary)
data_wave_2020$Q39 <- as.factor(data_wave_2020$Q39)
data_wave_2020$Q39 <- as.numeric(data_wave_2020$Q39)

table(data_wave_2020$Q37)

data_wave_2020 <- data_wave_2020 %>% 
  mutate(Q38 = ifelse(Q38 %in% c("", "-99"), NA, Q38))

data_wave_2020 <- data_wave_2020 %>% 
  mutate(Q37 = ifelse(Q37 %in% c("", "-99"), NA, Q37))

sdg13_citvsnoncit <- lm(Q6_28_binary ~ Q39 + factor(Q37) + factor(Q38)+ factor(Q1), data = data_wave_2020)
summary(sdg13_citvsnoncit)

table(data_wave_2020$Q38)

table(data_wave_2020_climteaction_citizen$Q39, data_wave_2020_climteaction_citizen$Q6_28_binary)

#Run a chi-squared test to see if the relationship is significant
chisq_test <- chisq.test(table(data_wave_2020_climteaction_citizen$Q39, data_wave_2020_climteaction_citizen$Q6_28_binary))

##########
#2024 data - citizen vs non-citizen and climate prioritization
##########
data_wave_2024 <- data_wave_2024 %>% 
  mutate(q61 = ifelse(q61 %in% c("-99", "Prefer not to say", "", "Non-binary / Third gender", "Prefer to self-identify"), NA, q61))

data_wave_2024 <- data_wave_2024 %>% 
  mutate(q39 = ifelse(q39 %in% c("", "-99"), NA, q39))

table(data_wave_2024$q40)

data_wave_2024 <- data_wave_2024 %>% 
  mutate(q40 = ifelse(q40 %in% c("", "-99"), NA, q40))

#Create a binary variable coded as if the response is not -99 for Q6_28 and no if the response is -99
data_wave_2024 <- data_wave_2024 %>%
  mutate(q5_13_binary = ifelse(q5_13 == "-99", "No", "Yes"))

data_wave_2024$q5_13_binary <- as.factor(data_wave_2024$q5_13_binary)
data_wave_2024$q5_13_binary <- as.numeric(data_wave_2024$q5_13_binary)
data_wave_2024$q41 <- as.factor(data_wave_2024$q41)
data_wave_2024$q41 <- as.numeric(data_wave_2024$q41)

#Retain only Male and Female in q61 and change rest to NAs
data_wave_2024 <- data_wave_2024 %>% 
  mutate(q41 = ifelse(q41 %in% c("-99", "Prefer not to say", ""), NA, q41))

sdg13_citvsnoncit_2024 <- lm(q5_13_binary ~ q41 + factor(q61) + factor(q39) + factor(q40) + factor(q1), data = data_wave_2024)
summary(sdg13_citvsnoncit_2024)

table(data_wave_2024$q40)

table(data_wave_2024$q61)

##########################
###########
####
##########
#########################
#WVS data 
########################
###########
####
##########

wvs_data <- readRDS("/Users/ganeshgorti/Downloads/Trends_VS_1981_2022_rds_v4_0.rds")

wvs_data_v7 <- wvs_data %>%
  filter(s002 == 7)

table(wvs_data$B008)

#Plot proportion of respondents selecting environment over economy based on responses to B008
#First change -5, -2, and -1 to NA
wvs_data_v7 <- wvs_data_v7 %>%
  mutate(B008 = ifelse(B008 %in% c(-5, -2, -1), NA, B008))

table(wvs_data_v7$B008)

#Calculate proportion of respondents selecting environment over economy by country (selecting 1 for B008)
prop_env_econ <- wvs_data_v7 %>%
  filter(!is.na(B008)) %>%
  group_by(COUNTRY_ALPHA, B008) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(COUNTRY_ALPHA) %>%
  mutate(total = sum(n),
         proportion_env = n / total) %>%
  filter(B008 == 1) %>%
  ungroup()

#Create a proportion of respondents selecting environment over economy overall and calcuate 95% CI 
n_total <- nrow(wvs_data_v7 %>% filter(!is.na(B008)))
n_env <- nrow(wvs_data_v7 %>% filter(B008 == 1))
prop_env_overall <- n_env / n_total
se_prop_env <- sqrt(prop_env_overall * (1 - prop_env_overall) / n_total)
ci_env_low <- prop_env_overall - 1.96 * se_prop_env
ci_env_high <- prop_env_overall + 1.96 * se_prop_env
prop_env_econ_wvs <- data.frame(prop_env_overall, ci_env_low, ci_env_high)

#################
#####Aid-Data
#################

# aid_data_wvs <- read.csv("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/data/pik_priorities_long_allwaves(05232025).csv")
# 
# #Listing environmental SDGs
# env_sdgs <- c("sdg6", "sdg7", "sdg11", "sdg12", "sdg13", "sdg14", "sdg15")
# 
# #Calculate the number of people who said 1 to more than  above environmental SDGs using the sdg and priority columns
# elite_summary_df <- aid_data_wvs %>%
#   group_by(id) %>%
#   summarise(
#     env_count = sum(priority[sdg %in% env_sdgs], na.rm = TRUE),
#     total_selected = sum(priority, na.rm = TRUE)
#   ) %>%
#   mutate(
#     env_share = env_count / total_selected,
#     env_majority = if_else(env_share >= 0.5, 1, 0)
#   )
# 
# #Calculate proportion of respondents selecting environment over economy by country (selecting 1 for env_sdg)
# prop_env_sdg <- aid_data_wvs %>%
#   filter(!is.na(env_sdgs)) %>%
#   group_by(iso, env_sdg) %>%
#   summarise(n = n(), .groups = "drop") %>%
#   group_by(iso) %>%
#   mutate(total = sum(n),
#          proportion_env_sdg = n / total) %>%
#   filter(env_sdg == 1) %>%
#   ungroup()

#The counts are off because NAs are being coded as selecting all SDGs, using wave data instead 

elite_df <- data_wave_2024

#Changing empty spaces and -99 to NAs
elite_df <- elite_df %>%
  mutate(across(starts_with("q5_"), ~na_if(., "-99"))) %>%
  mutate(across(starts_with("q5_"), ~na_if(., "")))

#Creating binary variable for each SDG
elite_df <- elite_df %>%
  mutate(across(starts_with("q5_"), ~ ifelse(!is.na(.), 1, 0)))

#Changing column names
names(elite_df)[grep("^q5_", names(elite_df))] <- paste0("sdg", 1:18)

#Remove columns labelled sdg 17 and 18
elite_df <- elite_df %>%
  select(-sdg17, -sdg18)

#Cacluating the number of environmental SDGs selected
elite_df <- elite_df %>%
  mutate(
    env_count = rowSums(select(., all_of(env_sdgs))),
    env_share = env_count / 6,
    env_majority = if_else(env_count >= 3, 1, 0)
  )

#Summary stats and confidence intervals
n <- nrow(elite_df)
mean_env_share <- mean(elite_df$env_share, na.rm = TRUE)
sd_env_share <- sd(elite_df$env_share, na.rm = TRUE)
prop_env_majority <- mean(elite_df$env_majority, na.rm = TRUE)

# 95% CI (normal approximation)
ci_share_low <- mean_env_share - 1.96 * sd_env_share / sqrt(n)
ci_share_high <- mean_env_share + 1.96 * sd_env_share / sqrt(n)

se_majority <- sqrt(prop_env_majority * (1 - prop_env_majority) / n)
ci_majority_low <- prop_env_majority - 1.96 * se_majority
ci_majority_high <- prop_env_majority + 1.96 * se_majority

prop_env_econ_aiddata <- data.frame(
  mean_env_share, ci_share_low, ci_share_high,
  prop_env_majority, ci_majority_low, ci_majority_high
)

#Bootstrapped CIs
library(boot)

stat_env_share <- function(data, indices) {
  d <- data[indices, ]
  mean(d$env_share, na.rm = TRUE)
}

boot_res <- boot(elite_df, statistic = stat_env_share, R = 2000)
boot.ci(boot_res, type = "perc")

#Plot the means and CIs from prop_env_econ_wvs and prop_env_econ_aiddata
combined_prop <- data.frame(
  source = c("WVS", "AidData"),
  mean = c(prop_env_econ_wvs$prop_env_overall, prop_env_econ_aiddata$prop_env_majority),
  ci_low = c(prop_env_econ_wvs$ci_env_low, prop_env_econ_aiddata$ci_majority_low),
  ci_high = c(prop_env_econ_wvs$ci_env_high, prop_env_econ_aiddata$ci_majority_high)
)

plot_combined_prop <- ggplot(combined_prop, aes(x = source, y = mean)) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.2) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(
    title = "",
    x = "Data Source",
    y = "Proportion Prioritizing Environment"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_combined_prop + coord_flip()

#need to ensure that the same countries are in both datasets for regional comparison
country_codes_in_elite_df <- elite_df %>%
  select(q1) %>%
  distinct() %>%
  left_join(country_codes, by = c("q1" = "name"))

#Removing everything after comma in names in country_codes
country_codes <- country_codes %>%
  mutate(name = sub(",.*", "", name))

#rerunning the above merge
country_codes_in_elite_df <- elite_df %>%
  select(q1) %>%
  distinct() %>%
  left_join(country_codes, by = c("q1" = "name"))

#Okay the names are clearly off, first cleaning the aid_data names
elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "the Philippines", "Philippines", `q1`))

elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "Federated States of Micronesia", "Micronesia", `q1`))

elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "Congo, Republic of", "Congo", `q1`))

elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "Congo, Democratic Republic of", "Democratic Republic of Congo", `q1`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Congo, Democratic Republic of the", "Democratic Republic of Congo", `name`))

elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "Korea, Democratic People's Republic of", "Korea", `q1`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Korea, Democratic People's Republic of", "Korea", `name`))

elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "Kyrgyz Republic", "Kyrgyzstan", `q1`))

elite_df <- elite_df %>%
  mutate(`q1` = ifelse(`q1` == "Macedonia", "North Macedonia", `q1`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Syrian Arab Republic", "Syria", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Lao People's Democratic Republic", "Laos", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Saint Vincent and the Grenadines", "St. Vincent and the Grenadines", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Saint Lucia", "St. Lucia", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Viet Nam", "Vietnam", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Russian Federation", "Russia", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Côte d'Ivoire", "Cote d'Ivoire", `name`))

country_codes <- country_codes %>%
  mutate(`name` = ifelse(`name` == "Cabo Verde", "Cape Verde", `name`))

country_codes_in_wvs_df <- wvs_data_v7 %>%
  select(COUNTRY_ALPHA) %>%
  distinct() %>%
  left_join(country_codes, by = c("COUNTRY_ALPHA" = "alpha.3"))

#Find countries that are in both datasets
common_countries <- intersect(country_codes_in_elite_df$alpha.3, country_codes_in_wvs_df$COUNTRY_ALPHA)
  
#Return a df with country codes for countries in elite_df
country_codes_in_elite_df <- elite_df %>%
  select(q1) %>%
  distinct() %>%
  left_join(country_codes, by = c("q1" = "name"))

#Merge wvs_data_v7 with country codes to get region information
wvs_data_v7_merge <- left_join(wvs_data_v7, country_codes, by = c("COUNTRY_ALPHA" = "alpha.3"))

#Subset to only countries in common_countries 
wvs_data_v7_merge <- wvs_data_v7_merge %>%
  filter(COUNTRY_ALPHA %in% common_countries)

table(wvs_data_v7_merge$region)

# #Calculate proportion of respondents selecting environment over economy by region (selecting 1 for B008)
# prop_env_econ_region <- wvs_data_v7_merge %>%
#   filter(!is.na(B008), !is.na(region)) %>%
#   group_by(region, B008) %>%
#   summarise(n = n(), .groups = "drop") %>%
#   group_by(region) %>%
#   mutate(total = sum(n),
#          proportion_env = n / total) %>%
#   filter(B008 == 1) %>%
#   ungroup()

#Create mean and 95% CI for each region
prop_env_econ_region_summary <- wvs_data_v7_merge %>%
  filter(!is.na(B008), !is.na(region)) %>%
  group_by(region) %>%
  summarise(
    n = n(),
    n_env = sum(B008 == 1),
    mean_env = n_env / n,
    se_env = sqrt(mean_env * (1 - mean_env) / n),
    ci_low = mean_env - 1.96 * se_env,
    ci_high = mean_env + 1.96 * se_env,
    .groups = "drop"
  )

#Doing this with elite_df
elite_df_merge <- left_join(elite_df, country_codes, by = c("q1" = "name"))

#Subsetting to only countries in common_countries
elite_df_merge <- elite_df_merge %>%
  filter(alpha.3 %in% common_countries)

#List countries in Oceania
elite_df_oceania <- elite_df %>%
  filter(region == "Oceania")

#List all unique countries in Oceania 
unique(elite_df_oceania$q1)

#Okay, no countries in Oceania are in WVS data

#Create mean and 95% CI for each region
prop_env_aiddata_region_summary <- elite_df_merge %>%
  filter(!is.na(region)) %>%
  group_by(region) %>%
  summarise(
    n = n(),
    n_env = sum(env_majority == 1, na.rm = TRUE),
    mean_env = n_env / n,
    se_env = sqrt(mean_env * (1 - mean_env) / n),
    ci_low = mean_env - 1.96 * se_env,
    ci_high = mean_env + 1.96 * se_env,
    .groups = "drop"
  )

#Plot the proportions
combined_prop_region <- left_join(prop_env_econ_region_summary, prop_env_aiddata_region_summary, by = "region", suffix = c("_wvs", "_aiddata"))

#Convert region with no name to NA
combined_prop_region <- combined_prop_region %>%
  mutate(region = ifelse(region == "", NA, region))

combined_prop_region <- combined_prop_region %>% filter(!is.na(region))

plot_combined_prop_region <- ggplot(combined_prop_region) +
  geom_point(aes(x = region, y = mean_env_wvs, color = "WVS"), size = 3, position = position_nudge(x = -0.1)) +
  geom_errorbar(aes(x = region, ymin = ci_low_wvs, ymax = ci_high_wvs), width = 0.2, color = "black", position = position_nudge(x = -0.1)) +
  geom_point(aes(x = region, y = mean_env_aiddata, color = "AidData"), size = 3, position = position_nudge(x = 0.1)) +
  geom_errorbar(aes(x = region, ymin = ci_low_aiddata, ymax = ci_high_aiddata), width = 0.2, color = "black", position = position_nudge(x = 0.1)) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(
    title = "",
    x = "Region",
    y = "Proportion Prioritizing Environment",
    color = "Data Source"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_combined_prop_region

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_combined_prop_region.pdf", plot = plot_combined_prop_region, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Calculating a better tradeoff score

#environment sdgs -- more constrained compared to the above one (removed sdg11)
environment_sdgs <- c("sdg6", "sdg7", "sdg12", "sdg13", "sdg14", "sdg15")

#economic sdgs
economic_sdgs <- c("sdg1", "sdg8", "sdg9", "sdg10")

#Count the number of economic and environmental sdgs 
elite_df_merge <- elite_df_merge %>%
  mutate(
    econ_count = rowSums(select(., all_of(economic_sdgs))), 
    environmental_count = rowSums(select(., all_of(environment_sdgs)))
  )

#Creating a tradeoff score
elite_df_merge <- elite_df_merge %>%
  mutate(
    env_tradeoff = if_else((environmental_count + econ_count) > 0, 
                           environmental_count / (environmental_count + econ_count), 
                           NA_real_)
  )

elite_df_merge$env_tradeoff

#Creating another version where we only consider those who selected at least one environmental and one economic SDG
elite_df_merge <- elite_df_merge %>%
  mutate(
    env_tradeoff_alt = if_else((environmental_count >= 1 & econ_count >= 1), 
                           environmental_count / (environmental_count + econ_count), 
                           NA_real_)
  )

elite_df_merge$env_tradeoff_alt

#creating binary measure of tradeoff
elite_df_merge <- elite_df_merge %>%
  mutate(
    env_tradeoff_binary = if_else(env_tradeoff > 0.5, 1, 0)
  )

#creating binary measure of tradeoff_alt
elite_df_merge <- elite_df_merge %>%
  mutate(
    env_tradeoff_alt_binary = if_else(env_tradeoff_alt > 0.5, 1, 0)
  )

#Remove rows with NA in env_tradeoff_binary
elite_df_tradeoff <- elite_df_merge %>%
  filter(!is.na(env_tradeoff_binary))

#Remove rows with NA in env_tradeoff_alt_binary
elite_df_tradeoff_alt <- elite_df_merge %>%
  filter(!is.na(env_tradeoff_alt_binary))

#Create mean and 95% CI for each region based on env_tradeoff_binary
prop_tradeoff_aiddata_region_summary <- elite_df_tradeoff %>%
  filter(!is.na(region)) %>%
  group_by(region) %>%
  summarise(
    n = n(),
    n_env = sum(env_tradeoff_binary == 1, na.rm = TRUE),
    mean_env = n_env / n,
    se_env = sqrt(mean_env * (1 - mean_env) / n),
    ci_low = mean_env - 1.96 * se_env,
    ci_high = mean_env + 1.96 * se_env,
    .groups = "drop"
  )

prop_tradeoff_aiddata_region_summary

#Create mean and 95% CI for each region based on env_tradeoff_alt_binary
prop_tradeoff_alt_aiddata_region_summary <- elite_df_tradeoff_alt %>%
  filter(!is.na(region)) %>%
  group_by(region) %>%
  summarise(
    n = n(),
    n_env = sum(env_tradeoff_alt_binary == 1, na.rm = TRUE),
    mean_env = n_env / n,
    se_env = sqrt(mean_env * (1 - mean_env) / n),
    ci_low = mean_env - 1.96 * se_env,
    ci_high = mean_env + 1.96 * se_env,
    .groups = "drop"
  )

prop_tradeoff_alt_aiddata_region_summary

#Plot the proportions based on tradeoff score
combined_prop_region_tradeoff <- left_join(prop_env_econ_region_summary, prop_tradeoff_aiddata_region_summary, by = "region", suffix = c("_wvs", "_aiddata"))

#Convert region with no name to NA
combined_prop_region_tradeoff <- combined_prop_region_tradeoff %>%
  mutate(region = ifelse(region == "", NA, region))

combined_prop_region_tradeoff <- combined_prop_region_tradeoff %>% filter(!is.na(region))

plot_combined_prop_region_tradeoff <- ggplot(combined_prop_region_tradeoff) +
  geom_point(aes(x = region, y = mean_env_wvs, color = "WVS"), size = 3, position = position_nudge(x = -0.1)) +
  geom_errorbar(aes(x = region, ymin = ci_low_wvs, ymax = ci_high_wvs), width = 0.2, color = "black", position = position_nudge(x = -0.1)) +
  geom_point(aes(x = region, y = mean_env_aiddata, color = "AidData"), size = 3, position = position_nudge(x = 0.1)) +
  geom_errorbar(aes(x = region, ymin = ci_low_aiddata, ymax = ci_high_aiddata), width = 0.2, color = "black", position = position_nudge(x = 0.1)) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(
    title = "",
    x = "Region",
    y = "Proportion Prioritizing Environment",
    color = "Data Source"
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 6),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_combined_prop_region_tradeoff

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_combined_prop_region_tradeoff.pdf", plot = plot_combined_prop_region_tradeoff, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Plot the proportions based on tradeoff_alt score
combined_prop_region_tradeoff_alt <- left_join(prop_env_econ_region_summary, prop_tradeoff_alt_aiddata_region_summary, by = "region", suffix = c("_wvs", "_aiddata"))

#Convert region with no name to NA
combined_prop_region_tradeoff_alt <- combined_prop_region_tradeoff_alt %>%
  mutate(region = ifelse(region == "", NA, region))

combined_prop_region_tradeoff_alt <- combined_prop_region_tradeoff_alt %>% filter(!is.na(region))

#Plot the proportions
plot_combined_prop_region_tradeoff_alt <- ggplot(combined_prop_region_tradeoff_alt) +
  geom_point(aes(x = region, y = mean_env_wvs, color = "Citizen surveys"), size = 3, position = position_nudge(x = -0.1)) +
  geom_errorbar(aes(x = region, ymin = ci_low_wvs, ymax = ci_high_wvs), width = 0.2, color = "black", position = position_nudge(x = -0.1)) +
  geom_point(aes(x = region, y = mean_env_aiddata, color = "Elite surveys"), size = 3, position = position_nudge(x = 0.1)) +
  geom_errorbar(aes(x = region, ymin = ci_low_aiddata, ymax = ci_high_aiddata), width = 0.2, color = "black", position = position_nudge(x = 0.1)) +
  scale_y_continuous(labels = percent_format(), limits = c(0, 1)) +
  labs(
    title = "",
    x = "Region",
    y = "Proportion Prioritizing Environment",
    color = ""
  ) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 12),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8)
  )

plot_combined_prop_region_tradeoff_alt

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_combined_prop_region_tradeoff_alt.pdf", plot = plot_combined_prop_region_tradeoff_alt, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)

#Running regressions 

#Combine elite and wvs data
#First rename q1 to country in elite_df
names(elite_df_tradeoff)[names(elite_df_tradeoff) == "q1"] <- "country"
names(wvs_data_v7_merge)[names(wvs_data_v7_merge) == "name"] <- "country"

elite_reg_df <- elite_df_tradeoff %>%
  mutate(group = "Elite", env_pref = env_tradeoff_binary) %>%
  select(country, group, region, env_pref)

table(elite_reg_df$env_pref)

citizen_reg_df <- wvs_data_v7_merge %>%
  mutate(group = "Citizen", env_pref = B008) %>%
  select(country, group, region, env_pref)

#drop observations that are not 1 or 2 in citizen_reg_df
citizen_reg_df <- citizen_reg_df %>%
  filter(env_pref %in% c(1, 2))

#change env_pref in citizen_reg_df to 0 if 2
citizen_reg_df <- citizen_reg_df %>%
  mutate(env_pref = ifelse(env_pref == 2, 0, env_pref))

table(citizen_reg_df$env_pref)

combined_df <- bind_rows(elite_reg_df, citizen_reg_df)

table(combined_df$env_pref)

#Running regression 
model <- lm(env_pref ~ group + factor(country),
             data = combined_df)
summary(model)

#Running robust reg
library(estimatr)
model_robust <- lm_robust(env_pref ~ group + factor(country),
            data = combined_df)
summary(model_robust)

#Plot elite vs non-elite effects 
library(emmeans)

# Estimated marginal means (predicted probabilities)
emm <- emmeans(model, ~ group, type = "response")
emm

library(ggplot2)

#Convert to df
emm_df <- as.data.frame(emm)

plot_reg <- ggplot(emm_df, aes(x = group, y = emmean, fill = group)) +
  geom_point(color = "black", show.legend = F) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.1) +
  theme_minimal(base_size = 14) +
  labs(
    title = "EMM of prioritizing the environment",
    y = "EMM (from model with country FE)",
    x = NULL, 
    fill = "Group"
  ) +
  scale_fill_manual(values = c("darkgrey", "lightgrey")) +
  theme_classic() +
  theme(
    axis.line = element_line(color = "black"),
    panel.grid.minor = element_blank(),
    legend.text = element_text(size = 12),
    legend.key.size = unit(0.1, "cm"),
    plot.margin = margin(10, 10, 20, 20),
    text = element_text(family = "LM Roman 10"), 
    panel.border = element_rect(colour = "black", fill = NA, linewidth = .5), 
    axis.title = element_text(size = 13), 
    axis.text = element_text(size = 8), 
    axis.text.x = element_text(size = 12)
  )

plot_reg

ggsave("/Users/ganeshgorti/Documents/Work/MCC:PIK/Projects/AidData/EDA/plots/plot_reg.pdf", plot = plot_reg, width = 180, height = 120, unit = "mm", dpi = 300, device = cairo_pdf)