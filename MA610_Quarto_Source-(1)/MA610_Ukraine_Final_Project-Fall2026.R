#------------------------------------------------------------
# MA610: Introduction to Data Science
# Final Group Project - Fall 2026
#
# Mental Health of Academic Staff in Ukraine
# During the Full-Scale War
#------------------------------------------------------------

#------------------------------------------------------------
# 1. Loading required packages
#------------------------------------------------------------

library(tidyverse)
library(janitor)

ukraine_blue <- "#0057B7"
ukraine_yellow <- "#FFD700"

#------------------------------------------------------------
# 2. Importing the original dataset
#------------------------------------------------------------

# 2.1 Data source:
# 2.2 https://zenodo.org/records/20203266

data_file <- "MA610-mental_health_academic_staff_ukraine_public_use-Fall26.csv"
if (!file.exists(data_file)) {
  data_file <- file.choose()
}
ukraine_raw <- read_csv(data_file, show_col_types = FALSE)

# 2.3 Standardizing variable names
ukraine_raw <- ukraine_raw %>%
  clean_names()

# 2.4 Examining the imported dataset
print(dim(ukraine_raw))
print(names(ukraine_raw))
print(head(ukraine_raw))
str(ukraine_raw)

# 2.5 Summary of the original dataset
print(summary(ukraine_raw))

#------------------------------------------------------------
# 3. Checking data quality
#------------------------------------------------------------

# 3.1 Total number of missing values
print(sum(is.na(ukraine_raw)))

# 3.2 Number of missing values in each variable
print(colSums(is.na(ukraine_raw)))

# 3.3 Number of duplicate observations
print(sum(duplicated(ukraine_raw)))

# 3.4 Number of duplicate respondent IDs
print(sum(duplicated(ukraine_raw$respondent_id)))

# 3.5 Number of unique respondents
print(n_distinct(ukraine_raw$respondent_id))

#------------------------------------------------------------
# 4. Selecting variables for analysis
#------------------------------------------------------------

ukraine <- ukraine_raw %>%
  select(
    respondent_id,
    age_group_public,
    gender,
    displacement_public,
    gad7_total,
    phq8_total,
    functional_difficulty,
    career_change_intention,
    institutional_support_rating,
    support_importance,
    university_support_programs,
    psychological_support_accessibility_rating
  )

# 4.1 Examining the selected dataset
print(dim(ukraine))
str(ukraine)

# 4.2 Checking for missing values
print(colSums(is.na(ukraine)))

#------------------------------------------------------------
# 5. Examining unusual values and categorical levels
#------------------------------------------------------------

# 5.1 Examining the range of anxiety scores
print(range(ukraine$gad7_total))

# 5.2 Examining the range of depression scores
print(range(ukraine$phq8_total))

# 5.3 Checking for anxiety scores outside the valid range
print(sum(ukraine$gad7_total < 0 |
      ukraine$gad7_total > 21))

# 5.4 Checking for depression scores outside the valid range
print(sum(ukraine$phq8_total < 0 |
      ukraine$phq8_total > 24))

# 5.5 Examining categorical variables
print(table(ukraine$age_group_public))
print(table(ukraine$gender))
print(table(ukraine$displacement_public))
print(table(ukraine$functional_difficulty))
print(table(ukraine$career_change_intention))
print(table(ukraine$institutional_support_rating))
print(table(ukraine$support_importance))
print(table(ukraine$psychological_support_accessibility_rating))
print(table(ukraine$university_support_programs))

#------------------------------------------------------------
# 6. Converting demographic variables into factors
#------------------------------------------------------------

ukraine <- ukraine %>%
  mutate(
    age_group_public = factor(
      age_group_public,
      levels = c("le_45", "ge_46"),
      labels = c("45 or younger", "46 or older"),
      ordered = TRUE
    ),
    
    gender = factor(
      gender,
      levels = c("female", "male"),
      labels = c("Female", "Male")
    ),
    
    displacement_public = factor(
      displacement_public,
      levels = c("stayed", "displaced"),
      labels = c("Non-displaced", "Displaced")
    )
  )

#------------------------------------------------------------
# 6.1 Recoding functional difficulty
#------------------------------------------------------------

ukraine <- ukraine %>%
  mutate(
    functional_difficulty = factor(
      functional_difficulty,
      levels = c(0, 1, 2, 3),
      labels = c(
        "Not difficult",
        "Somewhat difficult",
        "Very difficult",
        "Extremely difficult"
      ),
      ordered = TRUE
    )
  )

# 6.2 Verifying the transformation
print(table(ukraine$functional_difficulty, useNA = "ifany"))

#------------------------------------------------------------
# 6.3 Recoding career change intention
#------------------------------------------------------------

# 6.4 Constructing an ordinal variable for career change intention
# 6.5 Code 99 represents "Prefer not to say"
ukraine <- ukraine %>%
  mutate(
    career_change_ordinal = case_when(
      career_change_intention == 99 ~ NA_real_,
      TRUE ~ career_change_intention
    )
  )

# 6.6 Converting the constructed variable into an ordered factor
ukraine <- ukraine %>%
  mutate(
    career_change_ordinal = factor(
      career_change_ordinal,
      levels = c(0, 1, 2, 3),
      labels = c(
        "Almost never",
        "Rarely",
        "Often",
        "Extremely often/always"
      ),
      ordered = TRUE
    )
  )

# 6.7 Preserving all original response categories
ukraine <- ukraine %>%
  mutate(
    career_change_intention = factor(
      career_change_intention,
      levels = c(0, 1, 2, 3, 99),
      labels = c(
        "Almost never",
        "Rarely",
        "Often",
        "Extremely often/always",
        "Prefer not to say"
      )
    )
  )

# 6.8 Verifying both variables
print(table(ukraine$career_change_intention, useNA = "ifany"))
print(table(ukraine$career_change_ordinal, useNA = "ifany"))

#------------------------------------------------------------
# 6.9 Constructing institutional support level
#------------------------------------------------------------

# 6.10 Combining six original levels into three categories

ukraine <- ukraine %>%
  mutate(
    institutional_support_level = case_when(
      institutional_support_rating %in% c(0, 1) ~ "Low",
      institutional_support_rating %in% c(2, 3) ~ "Moderate",
      institutional_support_rating %in% c(4, 5) ~ "High",
      TRUE ~ NA_character_
    )
  )

# 6.11 Converting the constructed variable into an ordered factor

ukraine <- ukraine %>%
  mutate(
    institutional_support_level = factor(
      institutional_support_level,
      levels = c("Low", "Moderate", "High"),
      ordered = TRUE
    )
  )

# 6.12 Converting the original rating into an ordered factor

ukraine <- ukraine %>%
  mutate(
    institutional_support_rating = factor(
      institutional_support_rating,
      levels = 0:5,
      ordered = TRUE
    )
  )

# 6.13 Verifying the transformation

print(table(ukraine$institutional_support_rating,
      ukraine$institutional_support_level,
      useNA = "ifany"))
#------------------------------------------------------------
# 6.14 Recoding importance of support
#------------------------------------------------------------

ukraine <- ukraine %>%
  mutate(
    support_importance = factor(
      support_importance,
      levels = c(0, 1, 2, 3, 4),
      labels = c(
        "Absolutely not important",
        "Not important",
        "Neutral",
        "Important",
        "Very important"
      ),
      ordered = TRUE
    )
  )

# 6.15 Verifying the transformation
print(table(ukraine$support_importance, useNA = "ifany"))

#------------------------------------------------------------
# 6.16 Recoding university support programs
#------------------------------------------------------------

ukraine <- ukraine %>%
  mutate(
    university_support_programs = factor(
      university_support_programs,
      levels = c(0, 1, 2, 3, 99),
      labels = c(
        "No and not needed",
        "No but needed",
        "Yes but ineffective",
        "Yes and effective",
        "Do not know"
      )
    )
  )

# 6.17 Verifying the transformation
print(table(ukraine$university_support_programs,
      useNA = "ifany"))

#------------------------------------------------------------
# 6.18 Constructing psychological support accessibility level
#------------------------------------------------------------

ukraine <- ukraine %>%
  mutate(
    psychological_support_accessibility_level = case_when(
      psychological_support_accessibility_rating %in%
        c(0, 1) ~ "Low",
      
      psychological_support_accessibility_rating %in%
        c(2, 3) ~ "Moderate",
      
      psychological_support_accessibility_rating %in%
        c(4, 5) ~ "High",
      
      TRUE ~ NA_character_
    )
  )

# 6.19 Converting the constructed variable into an ordered factor
ukraine <- ukraine %>%
  mutate(
    psychological_support_accessibility_level = factor(
      psychological_support_accessibility_level,
      levels = c("Low", "Moderate", "High"),
      ordered = TRUE
    )
  )

# 6.20 Converting the original rating into an ordered factor
ukraine <- ukraine %>%
  mutate(
    psychological_support_accessibility_rating = factor(
      psychological_support_accessibility_rating,
      levels = 0:5,
      ordered = TRUE
    )
  )

# 6.21 Verifying the transformation
print(table(
  ukraine$psychological_support_accessibility_rating,
  ukraine$psychological_support_accessibility_level,
  useNA = "ifany"
))

#------------------------------------------------------------
# 6.22 Constructing anxiety and depression severity variables
#------------------------------------------------------------

ukraine <- ukraine %>%
  mutate(
    anxiety_severity = case_when(
      gad7_total >= 0  & gad7_total <= 4  ~ "Minimal",
      gad7_total >= 5  & gad7_total <= 9  ~ "Mild",
      gad7_total >= 10 & gad7_total <= 14 ~ "Moderate",
      gad7_total >= 15 & gad7_total <= 21 ~ "Severe",
      TRUE ~ NA_character_
    ),
    
    depression_severity = case_when(
      phq8_total >= 0  & phq8_total <= 4  ~ "Minimal",
      phq8_total >= 5  & phq8_total <= 9  ~ "Mild",
      phq8_total >= 10 & phq8_total <= 14 ~ "Moderate",
      phq8_total >= 15 & phq8_total <= 19 ~ "Moderately severe",
      phq8_total >= 20 & phq8_total <= 24 ~ "Severe",
      TRUE ~ NA_character_
    )
  )

# 6.23 Converting constructed variables into ordered factors
ukraine <- ukraine %>%
  mutate(
    anxiety_severity = factor(
      anxiety_severity,
      levels = c(
        "Minimal",
        "Mild",
        "Moderate",
        "Severe"
      ),
      ordered = TRUE
    ),
    
    depression_severity = factor(
      depression_severity,
      levels = c(
        "Minimal",
        "Mild",
        "Moderate",
        "Moderately severe",
        "Severe"
      ),
      ordered = TRUE
    )
  )

# 6.24 Verifying constructed variables
print(table(ukraine$anxiety_severity, useNA = "ifany"))
print(table(ukraine$depression_severity, useNA = "ifany"))

#------------------------------------------------------------
# 6.25 Verifying the prepared dataset
#------------------------------------------------------------

# 6.26 Dimensions before and after data preparation
print(dim(ukraine_raw))
print(dim(ukraine))

# 6.27 Examining variable names and types
print(names(ukraine))
str(ukraine)

# 6.28 Checking for missing values
print(colSums(is.na(ukraine)))

# 6.29 Checking for duplicate observations
print(sum(duplicated(ukraine)))

# 6.30 Checking for duplicate respondent IDs
print(sum(duplicated(ukraine$respondent_id)))

# 6.31 Number of unique respondents
print(n_distinct(ukraine$respondent_id))

#------------------------------------------------------------
# 7. Descriptive statistics for categorical variables
#------------------------------------------------------------

categorical_long <- ukraine %>%
  select(
    age_group_public,
    gender,
    displacement_public,
    functional_difficulty,
    career_change_intention,
    institutional_support_level,
    support_importance,
    university_support_programs,
    psychological_support_accessibility_level,
    anxiety_severity,
    depression_severity
  ) %>%
  mutate(across(everything(), as.character)) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "category"
  )

# 7.1 Calculating frequencies and percentages
categorical_statistics <- categorical_long %>%
  group_by(variable, category) %>%
  summarize(
    frequency = n(),
    .groups = "drop"
  ) %>%
  group_by(variable) %>%
  mutate(
    percentage = round(
      frequency / sum(frequency) * 100, 2
    )
  ) %>%
  ungroup()

# 7.2 Displaying all descriptive statistics
print(categorical_statistics, n = Inf, width = Inf)


# 7.3 Verifying the total frequency and percentage
# 7.4 for each categorical variable

print(categorical_statistics %>%
  group_by(variable) %>%
  summarize(
    total_frequency = sum(frequency),
    total_percentage = sum(percentage),
    .groups = "drop"
  ))

#------------------------------------------------------------
# 8. Quantitative descriptive statistics and exploratory data analysis
#------------------------------------------------------------

ukraine_long <- ukraine %>%
  pivot_longer(
    cols = c(gad7_total, phq8_total),
    names_to = "mental_health_indicator",
    values_to = "score"
  ) %>%
  mutate(
    mental_health_indicator = factor(
      mental_health_indicator,
      levels = c("gad7_total", "phq8_total"),
      labels = c(
        "Anxiety (GAD-7)",
        "Depression (PHQ-8)"
      )
    )
  )

print(dim(ukraine_long))
print(head(ukraine_long))

#------------------------------------------------------------
# 8.1 Descriptive statistics for quantitative variables
#------------------------------------------------------------

descriptive_statistics <- ukraine_long %>%
  group_by(mental_health_indicator) %>%
  summarize(
    n = sum(!is.na(score)),
    mean = mean(score, na.rm = TRUE),
    median = median(score, na.rm = TRUE),
    sd = sd(score, na.rm = TRUE),
    min = min(score, na.rm = TRUE),
    Q1 = quantile(score, 0.25, na.rm = TRUE),
    Q3 = quantile(score, 0.75, na.rm = TRUE),
    max = max(score, na.rm = TRUE),
    IQR = IQR(score, na.rm = TRUE),
    range = max(score, na.rm = TRUE) -
      min(score, na.rm = TRUE),
    .groups = "drop"
  )

print(as.data.frame(descriptive_statistics))

#------------------------------------------------------------
# 8.2 Histograms of anxiety and depression scores
#------------------------------------------------------------

print(ggplot(
  ukraine_long,
  aes(
    x = score,
    fill = mental_health_indicator,
    color = mental_health_indicator
  )
) +
  geom_histogram(
    binwidth = 1,
    boundary = -0.5,
    linewidth = 0.4
  ) +
  scale_fill_manual(
    values = c(
      "Anxiety (GAD-7)" = ukraine_blue,
      "Depression (PHQ-8)" = ukraine_yellow
    )
  ) +
  scale_color_manual(
    values = c(
      "Anxiety (GAD-7)" = ukraine_yellow,
      "Depression (PHQ-8)" = ukraine_blue
    )
  ) +
  facet_wrap(
    ~ mental_health_indicator,
    scales = "free_x",
    ncol = 2
  ) +
  scale_x_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Distribution of Anxiety and Depression Scores",
    subtitle = "Academic Staff in Ukraine",
    x = "Mental Health Score",
    y = "Frequency"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  ))
#------------------------------------------------------------
# 8.3 Boxplots of anxiety and depression scores
#------------------------------------------------------------

print(ggplot(
  ukraine_long,
  aes(
    x = mental_health_indicator,
    y = score,
    fill = mental_health_indicator
  )
) +
  geom_boxplot(
    width = 0.5,
    alpha = 0.75
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black"
  ) +
  scale_fill_manual(
    values = c(ukraine_blue, ukraine_yellow)
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Anxiety and Depression Scores",
    subtitle = "Black diamonds represent mean scores",
    x = NULL,
    y = "Mental Health Score"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 8.4 Identifying potential outliers
#------------------------------------------------------------

outlier_statistics <- ukraine_long %>%
  group_by(mental_health_indicator) %>%
  summarize(
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    IQR = IQR(score),
    lower_fence = Q1 - 1.5 * IQR,
    upper_fence = Q3 + 1.5 * IQR,
    lower_outliers = sum(score < lower_fence),
    upper_outliers = sum(score > upper_fence),
    total_outliers = lower_outliers + upper_outliers,
    .groups = "drop"
  )

print(as.data.frame(outlier_statistics))

#------------------------------------------------------------
# 8.5 Distribution of anxiety severity
#------------------------------------------------------------

anxiety_summary <- categorical_statistics %>%
  filter(variable == "anxiety_severity") %>%
  transmute(anxiety_severity = factor(category,
    levels = levels(ukraine$anxiety_severity)), frequency, percentage) %>%
  arrange(anxiety_severity)

print(as.data.frame(anxiety_summary))

print(ggplot(
  anxiety_summary,
  aes(
    x = anxiety_severity,
    y = percentage,
    fill = anxiety_severity
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(percentage, "%")),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#C65C55"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 50),
    breaks = seq(0, 50, by = 10)
  ) +
  labs(
    title = "Distribution of Anxiety Severity",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Anxiety Severity (GAD-7)",
    y = "Percentage of Respondents"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 8.6 Distribution of depression severity
#------------------------------------------------------------

depression_summary <- categorical_statistics %>%
  filter(variable == "depression_severity") %>%
  transmute(depression_severity = factor(category,
    levels = levels(ukraine$depression_severity)), frequency, percentage) %>%
  arrange(depression_severity)

print(as.data.frame(depression_summary))

print(ggplot(
  depression_summary,
  aes(
    x = depression_severity,
    y = percentage,
    fill = depression_severity
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(percentage, "%")),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#D57B53",
      "#C65C55"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 50),
    breaks = seq(0, 50, by = 10)
  ) +
  scale_x_discrete(
    labels = c(
      "Minimal",
      "Mild",
      "Moderate",
      "Moderately\nsevere",
      "Severe"
    )
  ) +
  labs(
    title = "Distribution of Depression Severity",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Depression Severity (PHQ-8)",
    y = "Percentage of Respondents"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ))
#------------------------------------------------------------
# 8.7 Distribution of functional difficulty
#------------------------------------------------------------

functional_summary <- categorical_statistics %>%
  filter(variable == "functional_difficulty") %>%
  transmute(functional_difficulty = factor(category,
    levels = levels(ukraine$functional_difficulty)), frequency, percentage) %>%
  arrange(functional_difficulty)

print(as.data.frame(functional_summary))

print(ggplot(
  functional_summary,
  aes(
    x = functional_difficulty,
    y = percentage,
    fill = functional_difficulty
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(percentage, "%")),
    vjust = -0.5,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#C65C55"
    )
  ) +
  scale_y_continuous(
    limits = c(0, 70),
    breaks = seq(0, 70, by = 10)
  ) +
  scale_x_discrete(
    labels = c(
      "Not\ndifficult",
      "Somewhat\ndifficult",
      "Very\ndifficult",
      "Extremely\ndifficult"
    )
  ) +
  labs(
    title = "Distribution of Functional Difficulty",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Level of Functional Difficulty",
    y = "Percentage of Respondents"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 9. Research Question 1: Displacement and functional difficulty
#------------------------------------------------------------

displacement_statistics <- ukraine_long %>%
  group_by(
    displacement_public,
    mental_health_indicator
  ) %>%
  summarize(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    max = max(score),
    IQR = IQR(score),
    .groups = "drop"
  )

print(displacement_statistics %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  as.data.frame())

#------------------------------------------------------------
# 9.1 Comparing anxiety and depression scores by displacement status
#------------------------------------------------------------

print(ggplot(
  ukraine_long,
  aes(
    x = displacement_public,
    y = score,
    fill = displacement_public
  )
) +
  geom_boxplot(
    width = 0.55,
    alpha = 0.75
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black"
  ) +
  facet_wrap(
    ~ mental_health_indicator,
    ncol = 2
  ) +
  scale_fill_manual(
    values = c(
      "Non-displaced" = ukraine_blue,
      "Displaced" = ukraine_yellow
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Anxiety and Depression by Displacement Status",
    subtitle = "Black diamonds represent mean scores",
    x = "Displacement Status",
    y = "Mental Health Score"
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 9.2 Descriptive statistics by functional difficulty
#------------------------------------------------------------

functional_statistics <- ukraine_long %>%
  group_by(
    functional_difficulty,
    mental_health_indicator
  ) %>%
  summarize(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    max = max(score),
    IQR = IQR(score),
    .groups = "drop"
  )

print(functional_statistics %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  as.data.frame())
#------------------------------------------------------------
# 9.3 Contingency table of displacement status and functional difficulty
#------------------------------------------------------------

functional_table <- table(
  ukraine$displacement_public,
  ukraine$functional_difficulty
)
print(functional_table)

combined_statistics <- ukraine_long %>%
  group_by(
    displacement_public,
    functional_difficulty,
    mental_health_indicator
  ) %>%
  summarize(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    max = max(score),
    IQR = IQR(score),
    .groups = "drop"
  )

print(combined_statistics %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  as.data.frame())

#------------------------------------------------------------
# 9.4 Comparing mental health scores by displacement status and functional difficulty
#------------------------------------------------------------

print(ggplot(
  ukraine_long,
  aes(
    x = functional_difficulty,
    y = score,
    fill = functional_difficulty
  )
) +
  geom_boxplot(
    width = 0.6,
    alpha = 0.75
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 2.5,
    color = "black"
  ) +
  facet_grid(
    mental_health_indicator ~ displacement_public
  ) +
  scale_fill_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#C65C55"
    )
  ) +
  scale_x_discrete(
    labels = c(
      "Not\ndifficult",
      "Somewhat\ndifficult",
      "Very\ndifficult",
      "Extremely\ndifficult"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Mental Health Scores and Functional Difficulty",
    subtitle = "Comparison by displacement status",
    x = "Level of Functional Difficulty",
    y = "Mental Health Score"
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(size = 9)
  ))

# 9.5 Calculating conditional percentages of functional
# 9.6 difficulty within each displacement group
print(round(prop.table(functional_table, margin = 1) * 100, 2))

#------------------------------------------------------------
# 10. Research Question 2: Mental health, career intentions and support
#------------------------------------------------------------

# 10.1 Pearson correlation coefficient
print(cor(
  ukraine$gad7_total,
  ukraine$phq8_total,
  method = "pearson"
))

# 10.2 Spearman rank correlation coefficient
print(cor(
  ukraine$gad7_total,
  ukraine$phq8_total,
  method = "spearman"
))

#------------------------------------------------------------
# 10.3 Scatterplot of anxiety and depression scores
#------------------------------------------------------------

print(ggplot(
  ukraine,
  aes(x = gad7_total, y = phq8_total)
) +
  geom_jitter(
    position = position_jitter(
      width = 0.15,
      height = 0.15,
      seed = 123
    ),
    color = ukraine_blue,
    alpha = 0.5,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "gray25",
    linewidth = 2
  ) +
  geom_smooth(
    method = "lm", formula = y ~ x, se = FALSE,
    color = ukraine_yellow, linewidth = 1
  ) +
  scale_x_continuous(
    breaks = seq(0, 21, by = 3)
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Relationship Between Anxiety and Depression",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Anxiety Score (GAD-7)",
    y = "Depression Score (PHQ-8)"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 10.4 Mental health scores by career change intention
#------------------------------------------------------------

career_statistics <- ukraine_long %>%
  filter(!is.na(career_change_ordinal)) %>%
  group_by(
    career_change_ordinal,
    mental_health_indicator
  ) %>%
  summarize(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    max = max(score),
    IQR = IQR(score),
    .groups = "drop"
  )

print(career_statistics %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  as.data.frame())

#------------------------------------------------------------
# 10.5 Mental health scores by institutional support level
#------------------------------------------------------------

support_statistics <- ukraine_long %>%
  group_by(
    institutional_support_level,
    mental_health_indicator
  ) %>%
  summarize(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    max = max(score),
    IQR = IQR(score),
    .groups = "drop"
  )

print(support_statistics %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  as.data.frame())

#------------------------------------------------------------
# 10.6 Comparing anxiety and depression scores by career change intention
#------------------------------------------------------------

print(ggplot(
  ukraine_long %>%
    filter(!is.na(career_change_ordinal)),
  aes(
    x = career_change_ordinal,
    y = score,
    fill = career_change_ordinal
  )
) +
  geom_boxplot(
    width = 0.6,
    alpha = 0.75
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black"
  ) +
  facet_wrap(
    ~ mental_health_indicator,
    ncol = 2
  ) +
  scale_fill_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#C65C55"
    )
  ) +
  scale_x_discrete(
    labels = c(
      "Almost\nnever",
      "Rarely",
      "Often",
      "Extremely\noften/always"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Mental Health Scores and Career Change Intentions",
    subtitle = "Academic Staff in Ukraine (n = 417)",
    x = "Frequency of Thoughts About Changing Jobs",
    y = "Mental Health Score",
    caption = "Black diamonds represent mean scores."
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(size = 9)
  ))

#------------------------------------------------------------
# 10.7 Comparing anxiety and depression scores by institutional support level
#------------------------------------------------------------

print(ggplot(
  ukraine_long,
  aes(
    x = institutional_support_level,
    y = score,
    fill = institutional_support_level
  )
) +
  geom_boxplot(
    width = 0.6,
    alpha = 0.75
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3,
    color = "black"
  ) +
  facet_wrap(
    ~ mental_health_indicator,
    ncol = 2
  ) +
  scale_fill_manual(
    values = c(
      "Low" = "#C65C55",
      "Moderate" = "#FFD700",
      "High" = "#529580"
    )
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Mental Health Scores and Institutional Support",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Perceived Institutional Support Level",
    y = "Mental Health Score",
    caption = "Black diamonds represent mean scores."
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 10.8 Relationship between institutional support and career change intentions
#------------------------------------------------------------

support_career_table <- table(
  ukraine$institutional_support_level,
  ukraine$career_change_ordinal
)

# 10.9 Contingency table
print(support_career_table)

# 10.10 Marginal frequencies
print(addmargins(support_career_table))

# 10.11 Conditional percentages within each support level
print(round(
  prop.table(support_career_table, margin = 1) * 100,
  2
))

#------------------------------------------------------------
# 10.12 Distribution of career change intentions within each institutional support level
#------------------------------------------------------------

print(ggplot(
  ukraine %>%
    filter(!is.na(career_change_ordinal)),
  aes(
    x = institutional_support_level,
    fill = career_change_ordinal
  )
) +
  geom_bar(
    position = "fill",
    width = 0.65,
    color = "white"
  ) +
  scale_fill_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#C65C55"
    )
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    breaks = seq(0, 1, by = 0.2)
  ) +
  labs(
    title = "Career Change Intentions by Institutional Support",
    subtitle = "Academic Staff in Ukraine (n = 417)",
    x = "Perceived Institutional Support Level",
    y = "Percentage of Respondents",
    fill = "Career Change Intention"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold")
  ) +
  guides(
    fill = guide_legend(nrow = 2)
  ))

#------------------------------------------------------------
# 10.13 Combined descriptive statistics for Research Question 2
#------------------------------------------------------------

support_career_statistics <- ukraine_long %>%
  filter(!is.na(career_change_ordinal)) %>%
  group_by(
    institutional_support_level,
    career_change_ordinal,
    mental_health_indicator
  ) %>%
  summarize(
    n = n(),
    mean = mean(score),
    median = median(score),
    sd = sd(score),
    min = min(score),
    Q1 = quantile(score, 0.25),
    Q3 = quantile(score, 0.75),
    max = max(score),
    IQR = IQR(score),
    .groups = "drop"
  )

print(support_career_statistics %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  as.data.frame())

#------------------------------------------------------------
# 10.14 Correlation analysis by institutional support and career change intention
#------------------------------------------------------------

grouped_correlation <- ukraine %>%
  filter(!is.na(career_change_ordinal)) %>%
  group_by(
    institutional_support_level,
    career_change_ordinal
  ) %>%
  summarize(
    n = n(),
    pearson_r = cor(
      gad7_total,
      phq8_total,
      method = "pearson"
    ),
    spearman_r = cor(
      gad7_total,
      phq8_total,
      method = "spearman"
    ),
    .groups = "drop"
  )

print(grouped_correlation %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  as.data.frame())

#------------------------------------------------------------
# 10.15 Relationship between anxiety and depression by institutional support level
#------------------------------------------------------------

print(ggplot(
  ukraine,
  aes(
    x = gad7_total,
    y = phq8_total,
    color = institutional_support_level
  )
) +
  geom_jitter(
    position = position_jitter(
      width = 0.15,
      height = 0.15,
      seed = 123
    ),
    alpha = 0.6,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "black",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ institutional_support_level,
    ncol = 3
  ) +
  scale_color_manual(
    values = c(
      "Low" = "#C65C55",
      "Moderate" = "#FFD700",
      "High" = "#529580"
    )
  ) +
  scale_x_continuous(
    breaks = seq(0, 21, by = 3)
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Anxiety and Depression by Institutional Support",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Anxiety Score (GAD-7)",
    y = "Depression Score (PHQ-8)"
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 10.16 Correlation coefficients by institutional support
#------------------------------------------------------------

support_correlation <- ukraine %>%
  group_by(institutional_support_level) %>%
  summarize(
    n = n(),
    pearson_r = cor(
      gad7_total,
      phq8_total,
      method = "pearson"
    ),
    spearman_r = cor(
      gad7_total,
      phq8_total,
      method = "spearman"
    ),
    .groups = "drop"
  )

print(support_correlation %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  as.data.frame())

#------------------------------------------------------------
# 10.17 Relationship between anxiety and depression by career change intention
#------------------------------------------------------------

print(ggplot(
  ukraine %>%
    filter(!is.na(career_change_ordinal)),
  aes(
    x = gad7_total,
    y = phq8_total,
    color = career_change_ordinal
  )
) +
  geom_jitter(
    position = position_jitter(
      width = 0.15,
      height = 0.15,
      seed = 123
    ),
    alpha = 0.6,
    size = 2
  ) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "black",
    linewidth = 0.8
  ) +
  facet_wrap(
    ~ career_change_ordinal,
    ncol = 2
  ) +
  scale_color_manual(
    values = c(
      "#529580",
      "#FFD700",
      "#DB9953",
      "#C65C55"
    )
  ) +
  scale_x_continuous(
    breaks = seq(0, 21, by = 3)
  ) +
  scale_y_continuous(
    breaks = seq(0, 24, by = 3)
  ) +
  labs(
    title = "Anxiety and Depression by Career Change Intention",
    subtitle = "Academic Staff in Ukraine (n = 417)",
    x = "Anxiety Score (GAD-7)",
    y = "Depression Score (PHQ-8)"
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  ))

#------------------------------------------------------------
# 10.18 Correlation coefficients by career change intention
#------------------------------------------------------------

career_correlation <- ukraine %>%
  filter(!is.na(career_change_ordinal)) %>%
  group_by(career_change_ordinal) %>%
  summarize(
    n = n(),
    pearson_r = cor(
      gad7_total,
      phq8_total,
      method = "pearson"
    ),
    spearman_r = cor(
      gad7_total,
      phq8_total,
      method = "spearman"
    ),
    .groups = "drop"
  )

print(career_correlation %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  as.data.frame())

#------------------------------------------------------------
# 11. Additional analysis for practical recommendations
#------------------------------------------------------------

importance_summary <- categorical_statistics %>%
  filter(variable == "support_importance") %>%
  transmute(support_importance = factor(category,
    levels = levels(ukraine$support_importance)), frequency, percentage) %>%
  arrange(support_importance)

print(as.data.frame(importance_summary))

programs_summary <- categorical_statistics %>%
  filter(variable == "university_support_programs") %>%
  transmute(university_support_programs = factor(category,
    levels = levels(ukraine$university_support_programs)), frequency, percentage) %>%
  arrange(university_support_programs)

print(as.data.frame(programs_summary))

print(ggplot(
  programs_summary,
  aes(
    x = percentage,
    y = reorder(university_support_programs, percentage),
    fill = university_support_programs
  )
) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(percentage, "%")),
    hjust = -0.15,
    size = 4
  ) +
  scale_fill_manual(
    values = c(
      "No and not needed" = "#A0A0A0",
      "No but needed" = "#C65C55",
      "Yes but ineffective" = "#FFD700",
      "Yes and effective" = "#529580",
      "Do not know" = "#346686"
    )
  ) +
  scale_x_continuous(
    limits = c(0, 35),
    breaks = seq(0, 35, by = 5)
  ) +
  labs(
    title = "University Mental Health Support Programs",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Percentage of Respondents",
    y = NULL
  ) +
  theme_bw(base_size = 13) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  ))

accessibility_summary <- categorical_statistics %>%
  filter(variable == "psychological_support_accessibility_level") %>%
  transmute(psychological_support_accessibility_level = factor(category,
    levels = levels(ukraine$psychological_support_accessibility_level)), frequency, percentage) %>%
  arrange(psychological_support_accessibility_level)

print(as.data.frame(accessibility_summary))

support_accessibility_long <- ukraine %>%
  select(
    institutional_support_level,
    psychological_support_accessibility_level
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "support_indicator",
    values_to = "support_level"
  ) %>%
  mutate(
    support_indicator = factor(
      support_indicator,
      levels = c(
        "institutional_support_level",
        "psychological_support_accessibility_level"
      ),
      labels = c(
        "Institutional Support",
        "Psychological Support Accessibility"
      )
    )
  )

support_accessibility_summary <- support_accessibility_long %>%
  group_by(support_indicator, support_level) %>%
  summarize(
    frequency = n(),
    .groups = "drop"
  ) %>%
  group_by(support_indicator) %>%
  mutate(
    percentage = round(frequency / sum(frequency) * 100, 2)
  ) %>%
  ungroup()

print(as.data.frame(support_accessibility_summary))

print(ggplot(
  support_accessibility_summary,
  aes(
    x = support_level,
    y = percentage,
    fill = support_indicator
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7, color = "gray30", linewidth = 0.3
  ) +
  geom_text(
    aes(label = paste0(percentage, "%")),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Institutional Support" = ukraine_blue,
      "Psychological Support Accessibility" = ukraine_yellow
    )
  ) +
  scale_y_continuous(
    limits = c(0, 50),
    breaks = seq(0, 50, by = 10)
  ) +
  labs(
    title = "Institutional Support and Psychological Support Accessibility",
    subtitle = "Academic Staff in Ukraine (n = 430)",
    x = "Perceived Support Level",
    y = "Percentage of Respondents",
    fill = "Support Indicator"
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  ))

