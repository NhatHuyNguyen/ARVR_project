# ==========================================================
# Mean Comparison by Socioeconomic Factor (Male vs Female)
# ==========================================================

library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)

# === 1. Load dataset ===
file_path <- "./data/5 - Social-economic-factors-and-deaths-by-suicide.xlsx"
sheet_name <- "MADIP Table S1"
raw_data <- read_excel(file_path, sheet = sheet_name, skip = 6)

# === 2. Helper function to extract section ===
extract_section <- function(df, start_label, next_labels) {
  start_idx <- which(str_detect(df[[1]], regex(start_label, ignore_case = TRUE)))[1]
  if (is.na(start_idx)) return(NULL)
  next_idx <- nrow(df)
  for (lab in next_labels) {
    idx <- which(str_detect(df[[1]], regex(lab, ignore_case = TRUE)))[1]
    if (!is.na(idx) && idx > start_idx) {
      next_idx <- min(next_idx, idx)
    }
  }
  df[(start_idx + 1):(next_idx - 1), ]
}

# === 3. Define the list of factors ===
factors <- c("Age group", "Indigenous status", "Marital status",
             "Family household composition", "Educational attainment",
             "Labour force participation", "Occupation", "Synthetic income")

# === 4. Extract all sections dynamically ===
clean_sections <- lapply(factors, function(f) {
  sec <- extract_section(raw_data, f, factors)
  if (is.null(sec)) return(NULL)
  colnames(sec)[c(1, 7, 9)] <- c("Category", "Male_aHR", "Female_aHR")
  sec <- sec[, c("Category", "Male_aHR", "Female_aHR")]
  sec$Factor <- f
  sec
})

combined <- bind_rows(clean_sections) %>%
  filter(!is.na(Category), !str_detect(Category, "Total|Notes|Source|Not applicable")) %>%
  mutate(across(c(Male_aHR, Female_aHR), ~ str_replace_all(., "–", "-")))

# === 5. Extract numeric hazard ratios ===
extract_hr <- function(x) as.numeric(str_extract(x, "^[0-9.]+"))

tidy_data <- combined %>%
  mutate(
    Male_HR = extract_hr(Male_aHR),
    Female_HR = extract_hr(Female_aHR)
  ) %>%
  select(Factor, Male_HR, Female_HR)

# === 6. Compute mean HR by factor for males and females ===
mean_summary <- tidy_data %>%
  group_by(Factor) %>%
  summarise(
    Male_Mean = mean(Male_HR, na.rm = TRUE),
    Female_Mean = mean(Female_HR, na.rm = TRUE)
  ) %>%
  pivot_longer(cols = c(Male_Mean, Female_Mean),
               names_to = "Sex", values_to = "Mean_HR") %>%
  mutate(Sex = ifelse(Sex == "Male_Mean", "Male", "Female"))

# === 7. Plot: Mean comparison by factor (Left-aligned titles) ===
ggplot(mean_summary, aes(x = Mean_HR, y = reorder(Factor, Mean_HR), fill = Sex)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.66) +
  geom_vline(xintercept = 1.5, linetype = "dashed", color = "gray50") +
  scale_fill_manual(values = c("Male" = "#5A5A5A", "Female" = "#A62B43")) +
  labs(
    title = "Suicide Risk among male and female by Socioeconomic Factors",
    x = "Hazard Ratio (HR)",
    y = NULL,
    fill = "Sex"
  ) +
  geom_text(
    data = subset(mean_summary, Factor == "Marital status" & Sex == "Female"),
    aes(label = round(Mean_HR, digits = 2), x = Mean_HR + 0.07),
    color = "#A62B43", size = 4, fontface = "italic", hjust = 1, vjust = 1.2
  ) +
  geom_text(
    data = subset(mean_summary, Factor == "Labour force participation" & Sex == "Male"),
    aes(label =round(Mean_HR, digits = 2) , x = Mean_HR + 0.07),
    color = "#5A5A5A", size = 4, fontface = "italic", hjust = 1, vjust = -0.5
  ) +
  geom_text(
    data = subset(mean_summary, Factor == "Labour force participation" & Sex == "Female"),
    aes(label = round(Mean_HR, digits = 2), x = Mean_HR + 0.07),
    color = "#A62B43", size = 4, fontface = "italic", hjust = 1, vjust = 1.2
  ) +
  geom_text(
    data = subset(mean_summary, Factor == "Synthetic income" & Sex == "Female"),
    aes(label = round(Mean_HR, digits = 2), x = Mean_HR + 0.07),
    color = "#A62B43", size = 4, fontface = "italic", hjust = 1, vjust = 1.2
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.major = element_blank(),
    axis.text.y = element_text(color = "gray50", size = 10),
    plot.title = element_text(face = "bold", size = 25, hjust = 0),
    plot.subtitle = element_text(size = 11, hjust = 0),
    axis.title.x = element_text(color = "gray50", hjust = 0),
    legend.position = "right"
  )
