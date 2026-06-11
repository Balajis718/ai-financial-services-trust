#==============================================================================================
# MANM531 - PROJECT/DISSERTATION FOR BUSINESS ANALYTICS
# Topic – Examine the Impact of emotional responses and psychological perceptions on user trust and 
#         engagement with personalized AI-driven financial services
# Script: MANM531_Code_6898095.R
# Purpose: 
#   1. Data Cleaning and Preparation
#   2. Exploratory Data Analysis (EDA)
#   3. Reliability Analysis
#   4. Correlation Analysis
#   5. Visualizations
#   6. Regression Analysis
#   7. Mediation Analysis
#   8. Moderation Analysis
#   9. Additional Analyses and Robustness Checks
# Author: Balaji Sekar
# Supervisor: Dr. Athina Ioannou
# University Number: 6898095
# Date: 12/January/2026
#==============================================================================================

#==============================================================================================
# 0. Setup and Load Data
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 0.1 Packages
#----------------------------------------------------------------------------------------------
install.packages("writexl")
install.packages("dplyr")
install.packages("mediation")
install.packages("tidyr")
install.packages("ggplot2")
install.packages("modelsummary")
install.packages("flextable")
library(readxl)
library(dplyr)
library(writexl)
library(psych)
library(scales)
library(tidyr)
library(car)        # To run VIF code
library(lmtest)     # coeftest
library(sandwich)   # robust SE package
library(ggplot2)
library(mediation)
library(modelsummary)
library(officer)
library(flextable)
library(scales)
library(stringr)
library(stargazer)
library(broom)

#----------------------------------------------------------------------------------------------
# 0.2 Load Raw Data from Excel
#----------------------------------------------------------------------------------------------
survey_data_raw <- read_excel("C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Survey_Data_Raw.xlsx")

#==============================================================================================
# 1. Initial Data Cleaning and Filtering
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 1.1 Remove First Row (Question Text)
#----------------------------------------------------------------------------------------------
survey_data <- survey_data_raw[-1, ]

#----------------------------------------------------------------------------------------------
# 1.2 Filter Valid Responses (Progress > 75, Q2 != "No")
#----------------------------------------------------------------------------------------------
colnames(survey_data_raw)
survey_data <- survey_data %>%
  filter(
    as.numeric(Progress) > 75,   # keep only progress > 75
    Q2 != "No"           # drop rows where Q2 == "No"
  ) %>%
  select(-c(
    StartDate, EndDate, Status, Progress, `Duration (in seconds)`, 
    Finished, RecordedDate, ResponseId, RecipientLastName, 
    RecipientFirstName, RecipientEmail, ExternalReference,
    DistributionChannel, UserLanguage, Q_RecaptchaScore, Q2
  ))

#==============================================================================================
# 2. Demographic Variable Construction
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 2.1 Education Variable Cleaning
#----------------------------------------------------------------------------------------------
survey_data <- survey_data %>%
  mutate(
    education_final = case_when(
      Q6 != "Other" & Q6 != "" & !is.na(Q6) ~ Q6,
      Q6 == "Other" & !is.na(Q6_5_TEXT) & Q6_5_TEXT != "" ~ Q6_5_TEXT,
      TRUE ~ NA_character_
    )
  )%>%
  select(-Q6, -Q6_5_TEXT)

#----------------------------------------------------------------------------------------------
# 2.2 Location Variable Cleaning
#----------------------------------------------------------------------------------------------
survey_data <- survey_data %>%
  mutate(
    location_final = case_when(
      # UK with town/city provided
      Q9 == "United Kingdom" & !is.na(Q9_1_TEXT) & Q9_1_TEXT != "" ~ 
        paste0("United Kingdom - ", Q9_1_TEXT),
      
      # UK but no town entered
      Q9 == "United Kingdom" & (is.na(Q9_1_TEXT) | Q9_1_TEXT == "") ~ 
        "United Kingdom",
      
      # Other country with text provided
      Q9 == "Other" & !is.na(Q9_2_TEXT) & Q9_2_TEXT != "" ~ 
        paste0("Other - ", Q9_2_TEXT),
      
      # Other selected but no country entered
      Q9 == "Other" & (is.na(Q9_2_TEXT) | Q9_2_TEXT == "") ~ 
        "Other",
      
      TRUE ~ NA_character_
    )
  )%>%
  select(-Q9, -Q9_1_TEXT, -Q9_2_TEXT)

#==============================================================================================
# 3. Scale Coding and Transformation
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 3.1 Likert Scale Mapping
#----------------------------------------------------------------------------------------------
likert_map <- c(
  "Strongly disagree" = 1,
  "Somewhat disagree" = 2,
  "Neither agree nor disagree" = 3,
  "Somewhat agree" = 4,
  "Strongly agree" = 5
)

likert_columns <- grep("Q10_|Q11_|Q12_|Q13_|Q15_", names(survey_data), value = TRUE)

survey_data[likert_columns] <- lapply(survey_data[likert_columns], function(x) as.numeric(likert_map[as.character(x)]))

#----------------------------------------------------------------------------------------------
# 3.2 Familiarity Scale Mapping
#----------------------------------------------------------------------------------------------
familiarity_map <- c(
  "Not familiar at all" = 1,
  "Heard of them but not used" = 2,
  "Somewhat familiar" = 3,
  "Very familiar" = 4
)

survey_data$Q14 <- as.numeric(familiarity_map[ survey_data$Q14 ])

#==============================================================================================
# 4. Variable Renaming (Construct-Level Labels)
#==============================================================================================

survey_data <- survey_data %>%
  rename(
    # Awareness & usage items
    awareness_on_ai       = Q10_1,   # Awareness
    usage_ever_used       = Q10_2,   # Usage Experience
    usage_regular         = Q10_3,   # Usage Experience
    usage_helpful         = Q10_4,   # Usage Experience
    clarity_diff_ai_human = Q10_5,   # Clarity of Differentiation
    
    # Reliability & Trust items
    reliability_acc       = Q11_1,   # Reliability
    reliability_conf      = Q11_2,   # Reliability
    trust_best_interest   = Q11_3,   # Trust
    trust_understanding   = Q11_4,   # Trust
    trust_error_concern   = Q11_5,   # Trust
    
    # Emotional & psychological items
    comfort_confidence       = Q12_1,   # Comfort / Confidence
    anxiety                  = Q12_2,   # Anxiety
    positive_affect_interest = Q12_3,   # Positive affect interest - Satisfaction
    control                  = Q12_4,   # Perceived Control
    positive_affect_excited  = Q12_5,   # Positive affect excited - Satisfaction
    
    # Privacy / data sharing items
    privacy_comfort_share = Q13_1,  # Privacy Concerns
    privacy_secure_data   = Q13_2,  # Privacy Concerns
    privacy_misuse_worry  = Q13_3,  # Privacy Concerns
    privacy_transparency  = Q13_4,  # Privacy Concerns
    privacy_protection    = Q13_5,  # Privacy Concerns
    
    # Engagement / willingness items
    engage_continue_use   = Q15_1,   # Engagement
    engage_recommend      = Q15_2,   # Engagement
    engage_explore        = Q15_3,   # Engagement
    engage_enjoy          = Q15_4,   # Engagement
    engage_wellbeing      = Q15_5,   # Engagement
    
    # Familiarity item
    familiarity_with_ai   = Q14,   # Familiarity with AI financial advisors
    
    # Demographic renames
    gender               = Q3,
    age                  = Q4,
    income_level         = Q5,
    occupation           = Q7,
    marital_status       = Q8,
    
    # Open ended questions
    trust_distrust       = Q16, 
    positive_negative_feedback = Q17,
    improvements         = Q18
  )

#==============================================================================================
# 5. Reverse Coding
#==============================================================================================

# Control Reverse Coding (Q12_4)
survey_data$control_reverse <- 6 - survey_data$control

# Trust Error Concern Reverse Coded (Q11_5)
survey_data$trust_error_concern_reverse <- 6 - survey_data$trust_error_concern

# PRIVACY CONCERNS Reverse Coded (Q13 set)
survey_data$privacy_comfort_share_reverse <- 6 - survey_data$privacy_comfort_share
survey_data$privacy_secure_data_reverse   <- 6 - survey_data$privacy_secure_data
survey_data$privacy_transparency_reverse  <- 6 - survey_data$privacy_transparency
survey_data$privacy_protection_reverse    <- 6 - survey_data$privacy_protection

#==============================================================================================
# 6. Composite Scale Creation
#==============================================================================================
# TRUST SCALE
survey_data$trust_mean <- rowMeans(survey_data[, c(
  "trust_best_interest",
  "trust_understanding"
)], na.rm = TRUE)

# PRIVACY CONCERNS SCALE
survey_data$privacy_safety_mean <- rowMeans(survey_data[, c(
  "privacy_comfort_share_reverse",
  "privacy_secure_data_reverse",
  "privacy_transparency_reverse",
  "privacy_protection_reverse"
)], na.rm = TRUE)

# ENGAGEMENT SCALE
survey_data$engagement_mean <- rowMeans(survey_data[, c(
  "engage_continue_use",
  "engage_recommend",
  "engage_explore",
  "engage_enjoy",
  "engage_wellbeing"
)], na.rm = TRUE)

# Positive Affect Scale
survey_data$positive_affect_mean <- rowMeans(survey_data[, c(
  "positive_affect_interest",
  "positive_affect_excited"
)], na.rm = TRUE)

# ----------------------------------------------------

# Verify composite scales

# To Verify if they exist
head(survey_data[, c("trust_mean", "privacy_safety_mean", "engagement_mean", "positive_affect_mean", "control_reverse")])

# To Verify if they are numeric
str(survey_data[, c("trust_mean", "privacy_safety_mean", "engagement_mean")])

# To Verify if it has no missing values
summary(survey_data$trust_mean)

#==============================================================================================
# Export Cleaned Dataset
#==============================================================================================
write_xlsx(survey_data, "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Disseration_Cleaned_data.xlsx")

#==============================================================================================
# 7. Reliability Analysis
#==============================================================================================

# For Trust
alpha_trust <- psych::alpha(survey_data[, c("trust_best_interest", "trust_understanding")])

# For Privacy Concerns
alpha_privacy <- psych::alpha(survey_data[, c("privacy_comfort_share_reverse", "privacy_secure_data_reverse", "privacy_transparency_reverse", "privacy_protection_reverse")])

# For Engagement
alpha_engage <- psych::alpha(survey_data[, c("engage_continue_use", "engage_recommend", "engage_explore", "engage_enjoy", "engage_wellbeing")])

# For Positive Affect
alpha_affect <- psych::alpha(survey_data[, c("positive_affect_interest", "positive_affect_excited")])

reliability_table <- data.frame(Construct = c("Trust", "Privacy and Safety", "Engagement", "Positive Affect"),
                                Items = c(2, 4, 5, 2),
                                Cronbach_Alpha = c(round(alpha_trust$total$raw_alpha, 2), round(alpha_privacy$total$raw_alpha, 2),
                                                   round(alpha_engage$total$raw_alpha, 2), round(alpha_affect$total$raw_alpha, 2)))

print(reliability_table)

# Export reliability table to Word
ft_reliability <- autofit(flextable(reliability_table))
doc_reliability <- body_add_flextable(body_add_par(read_docx(), "Table 4.3 Reliablity Analysis", style = "heading 2"), ft_reliability)
print(doc_reliability, target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Table_4_3_Reliability.docx")

#==============================================================================================
# 8. Exploratory Data Analysis and Correlations
#==============================================================================================

# 0) Define core variables used in modelling ----
core_vars <- c(
  "anxiety",
  "trust_mean",
  "engagement_mean",
  "positive_affect_mean",
  "comfort_confidence",
  "privacy_safety_mean",
  "trust_error_concern_reverse",
  "control_reverse",
  "clarity_diff_ai_human"
)

# ---- 1) Basic dataset health check ----
# To check how many rows and columns are in the cleaned dataset
cat("Total rows (N):", nrow(survey_data), "\n")
cat("Total columns:", ncol(survey_data), "\n")

# Missingness summary
missing_summary <- survey_data %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_count") %>%
  mutate(
    missing_pct = round(missing_count / nrow(survey_data) * 100, 2)
  ) %>%
  arrange(desc(missing_count))

print(missing_summary, n = Inf)

# Focus missingness just for modelling variables
missing_core <- survey_data %>%
  summarise(across(all_of(core_vars), ~ sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_count") %>%
  mutate(missing_pct = round(missing_count / nrow(survey_data) * 100, 2)) %>%
  arrange(desc(missing_count))

print(missing_core)

# ---- 2) Descriptive statistics for key constructs ----
core_df <- survey_data %>% select(all_of(core_vars))

# Fast descriptive summary (mean, sd, min, max, n)
table_4_1 <- psych::describe(core_df) %>%
  as.data.frame() %>%
  transmute(Variable = rownames(.), N   = n,Mean = round(mean, 2), SD = round(sd, 2), Min = min, Max = max, Skewness = round(skew, 2),
            Kurtosis = round(kurtosis, 2))
table_4_1

# Export descriptive statistics to Word
ft_key_stats <- autofit(flextable(table_4_1))
doc_key_stats <- body_add_flextable(body_add_par(read_docx(), "Table 4.1 Descriptive Statistics", style = "heading 2"), ft)
print(doc_key_stats, target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Table_4_1.docx")

# ---- 3) Correlation analysis (core constructs) ----
cor_core <- cor(core_df, use = "pairwise.complete.obs", method = "pearson")
print(round(cor_core, 3))

# Export correlation matrix to Word
cor_df <- as.data.frame(round(cor_core, 3))
cor_df$Variable <- rownames(cor_df)
rownames(cor_df) <- NULL
cor_df <- cor_df[, c("Variable", setdiff(names(cor_df), "Variable"))]

# Exporting Correlation table to Word
ft_cor <- autofit(flextable(cor_df))
doc_correlation <- body_add_flextable(body_add_par(read_docx(), "Table 4.2 Pearson correlation matrix", style = "heading 2"), ft_cor)
print(doc_correlation, target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Table_4_2_Correlations.docx")

# Correlation heatmap
corrplot::corrplot(cor_core, method = "color", type = "upper",
                   addCoef.col = "black", number.cex = 0.7,
                   tl.cex = 0.9, diag = FALSE)

#  ---- 4) Demographic summaries ----
demographics <- c("gender", "age", "education_final", "occupation_status", "income_level", "location_final", "marital_status")

for (v in demographics) {
  if (v %in% names(survey_data)) {
    cat("\n---", v, "---\n")
    print(table(survey_data[[v]], useNA = "ifany"))
    print(round(prop.table(table(survey_data[[v]], useNA = "ifany")) * 100, 2))
  }
}

# ---- 5) Key plots (GGPlots) ----

# 5a) Trust distribution
ggplot(survey_data, aes(x = trust_mean)) +
  geom_histogram(binwidth = 0.5, boundary = 0.5, closed = "left", fill = "steelblue", color = "black") +
  scale_x_continuous(breaks = seq(1, 5, 0.5), limits = c(1, 5)) +
  labs(
    title = "Distribution of Trust in AI-Driven Financial Services",
    x = "Trust (mean score, 1–5)",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray", size = 0.5), 
    panel.grid.minor = element_line(color = "lightgray", size = 0.2)
  )

# 5b) Engagement distribution
ggplot(survey_data, aes(x = engagement_mean)) +
  geom_histogram(binwidth = 0.5, boundary = 0.5, closed = "left", fill = "lightseagreen", color = "black") +
  scale_x_continuous(breaks = seq(1, 5, 0.5), limits = c(1, 5)) +
  labs(
    title = "Distribution of Engagement with AI-Driven Financial Services",
    x = "Engagement (mean score, 1–5)",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray", size = 0.5), 
    panel.grid.minor = element_line(color = "lightgray", size = 0.2)
  )

# 5c) Relationship: Trust vs Engagement (core relationship)
ggplot(survey_data, aes(x = trust_mean, y = engagement_mean)) +
  geom_point(alpha = 0.6, color = "coral", size = 3) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "darkgreen") +
  scale_x_continuous(limits = c(1, 5), breaks = seq(1, 5, 1)) +
  scale_y_continuous(limits = c(1, 5), breaks = seq(1, 5, 1)) +
  labs(
    title = "Trust and Engagement Relationship",
    x = "Trust (mean score)",
    y = "Engagement (mean score)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray", size = 0.5), 
    panel.grid.minor = element_line(color = "lightgray", size = 0.2)
  )

# 5d) Engagement vs Privacy
ggplot(survey_data, aes(x = privacy_safety_mean, y = engagement_mean)) +
  geom_point(alpha = 0.6, color = "skyblue", size = 3) +
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "red") +
  scale_x_continuous(limits = c(1, 5), breaks = seq(1, 5, 1)) +
  scale_y_continuous(limits = c(1, 5), breaks = seq(1, 5, 1)) +
  labs(
    title = "Privacy & Safety Concerns and Engagement",
    x = "Privacy & Safety concerns (mean score)",
    y = "Engagement (mean score)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray", size = 0.5), 
    panel.grid.minor = element_line(color = "lightgray", size = 0.2)
  )

# 5e) Bar plot for gender distribution
if ("gender" %in% names(survey_data)) {
  ggplot(survey_data, aes(x = gender, fill = gender)) +  # Map the 'fill' to the 'gender' variable
    geom_bar(color = "black", width = 0.7) +  # Bar color outline
    scale_fill_manual(values = c("pink", "skyblue", "lightgreen", "black")) +  # Custom colors for each gender
    labs(
      title = "Gender Distribution",
      x = "Gender",
      y = "Count"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      axis.title.x = element_text(face = "bold"),
      axis.title.y = element_text(face = "bold"),
      axis.text.x = element_text(size = 12, angle = 45, hjust = 1),
      panel.grid.major = element_line(color = "gray", size = 0.5), 
      panel.grid.minor = element_line(color = "lightgray", size = 0.2)
    )
}

# 6) Quick multicollinearity preview (Just for my understanding before full models)
m_vif_check <- lm(
  engagement_mean ~ trust_mean + positive_affect_mean + comfort_confidence + privacy_safety_mean,
  data = survey_data
)
car::vif(m_vif_check)

# 7) GGPlot: Demographic Composition by Age and Occupation

# Age is already categorical (e.g., "26-35 years old"):
demo_plot_data <- survey_data %>%
  filter(!is.na(age), !is.na(occupation)) %>%
  mutate(
    age = factor(age),  # keeps existing ordering if it's already a factor
    occupation = str_wrap(as.character(occupation), width = 18)
  )

ggplot(demo_plot_data, aes(x = age, fill = occupation)) +
  geom_bar(position = "fill", width = 0.8, color = "white", linewidth = 0.2) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Sample Composition by Age Group and Occupation",
    x = "Age group",
    y = "Share of respondents",
    fill = "Occupation"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "right",
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    axis.text.x = element_text(angle = 25, hjust = 1),
    panel.grid.major = element_line(color = "gray", size = 0.5), 
    panel.grid.minor = element_line(color = "lightgray", size = 0.2)
  )
#==============================================================================================
# 9. Regression Analysis
#==============================================================================================

#==============================================================================================
# 9.1 Multiple Linear Regression Models - Trust
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 9.1.1 Trust Base Model
#----------------------------------------------------------------------------------------------
m_trust_base <- lm(trust_mean ~ anxiety + positive_affect_mean + comfort_confidence + clarity_diff_ai_human + control_reverse + 
                     privacy_safety_mean + trust_error_concern_reverse, data = survey_data)

summary(m_trust_base)
vif(m_trust_base)

#----------------------------------------------------------------------------------------------
# 9.1.2 Trust Model with Demographic Controls
#----------------------------------------------------------------------------------------------
m_trust_demographics <- lm(trust_mean ~ familiarity_with_ai + age + education_final + gender + occupation, data = survey_data)

summary(m_trust_demographics)
vif(m_trust_demographics)

#----------------------------------------------------------------------------------------------
# 9.1.3 Hierarchical Trust Model (Demographics + Predictors)
#----------------------------------------------------------------------------------------------
m_trust_hierarchical <- lm(trust_mean ~ familiarity_with_ai + age + education_final + gender + occupation + anxiety + positive_affect_mean +
                     comfort_confidence + clarity_diff_ai_human + control_reverse + privacy_safety_mean + trust_error_concern_reverse,
                   data = survey_data)

summary(m_trust_hierarchical)
vif(m_trust_hierarchical)

# Block comparison (ΔR² / model improvement)
anova(m_trust_demographics, m_trust_hierarchical)

# To export regression table to Word
# Tidy model
tbl_trust <- tidy(m_trust_hierarchical, conf.int = FALSE)

# Add significance stars
tbl_trust$stars <- cut(tbl_trust$p.value, breaks = c(-Inf, .001, .01, .05, .1, Inf),
                 labels = c("***", "**", "*", ".", "")
)

# Combine estimate + stars
tbl_trust$estimate_star <- paste0(sprintf("%.3f", as.numeric(tbl_trust$estimate)),tbl_trust$stars)

tbl_trust$std.error <- sprintf("%.3f", as.numeric(tbl_trust$std.error))
tbl_trust$p.value   <- sprintf("%.3f", as.numeric(tbl_trust$p.value))

# Create Word table
ft_trust <- autofit(flextable(tbl_trust[, c("term", "estimate_star", "std.error", "p.value")]))
print(body_add_flextable(read_docx(), ft_trust),
  target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table.docx"
)

#==============================================================================================
# 9.2 Multiple Linear Regression Models - Engagement
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 9.2.1 Engagement Base Model
#----------------------------------------------------------------------------------------------
m_engage_base <- lm(engagement_mean ~ anxiety + positive_affect_mean + comfort_confidence + clarity_diff_ai_human + 
                      control_reverse + privacy_safety_mean + trust_error_concern_reverse, data = survey_data)

summary(m_engage_base)
vif(m_engage_base)

#----------------------------------------------------------------------------------------------
# 9.2.2 Engagement Models with Demographic Controls
#----------------------------------------------------------------------------------------------
m_engage_demographics <- lm(engagement_mean ~ familiarity_with_ai + age + education_final + gender + occupation, data = survey_data)

summary(m_engage_demographics)
vif(m_engage_demographics)

#----------------------------------------------------------------------------------------------
# 9.2.3 Hierarchical Engagement Models (Demographics + Predictors)
#----------------------------------------------------------------------------------------------
m_engage_hierarchical <- lm(engagement_mean ~ familiarity_with_ai + age + education_final + gender + occupation + anxiety + positive_affect_mean + 
                       comfort_confidence + privacy_safety_mean + clarity_diff_ai_human + control_reverse + trust_error_concern_reverse, 
                     data = survey_data)

summary(m_engage_hierarchical)
vif(m_engage_hierarchical)

anova(m_engage_demographics, m_engage_hierarchical)

#----------------------------------------------------------------------------------------------
# 9.2.4 Full Engagement Model with Trust Added
#----------------------------------------------------------------------------------------------
m_engage_full_regression <- lm(engagement_mean ~ familiarity_with_ai + age + education_final + gender + occupation + anxiety + positive_affect_mean +
                       comfort_confidence + privacy_safety_mean + clarity_diff_ai_human + control_reverse + trust_error_concern_reverse +
                       trust_mean, data = survey_data)

summary(m_engage_full_regression)
vif(m_engage_full_regression)

# Compare Step 2 (Model 2C) vs Step 3 (Model 2D) to test added value of Trust
anova(m_engage_hierarchical, m_engage_full_regression)

# To export regression table to Word
# Tidy model
tbl_engage <- tidy(m_engage_full_regression, conf.int = FALSE)

# Add significance stars
tbl_engage$stars <- cut(tbl_engage$p.value, breaks = c(-Inf, .001, .01, .05, .1, Inf),
                        labels = c("***", "**", "*", ".", "")
)

# Combine estimate + stars
tbl_engage$estimate_star <- paste0(sprintf("%.3f", as.numeric(tbl_engage$estimate)),tbl_engage$stars)

tbl_engage$std.error <- sprintf("%.3f", as.numeric(tbl_engage$std.error))
tbl_engage$p.value   <- sprintf("%.3f", as.numeric(tbl_engage$p.value))

# Create Word table
ft_engage <- autofit(flextable(tbl_engage[, c("term", "estimate_star", "std.error", "p.value")]))

print(body_add_flextable(read_docx(), ft_engage),
      target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table_engage.docx"
)

stargazer(
  m_engage_full_regression,
  type = "html",
  out = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table_engage.html",
  star.cutoffs = c(.1, .05, .01, .001),
  digits = 3
)

#==============================================================================================
# 9.3 Mediation Analysis
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 9.3.1 Positive Affect -> Trust -> Engagement
#----------------------------------------------------------------------------------------------
# a-path: mediator model
m_med_positive_affect <- lm(trust_mean ~ positive_affect_mean, data = survey_data)

# b & c'-paths: outcome model
m_out_positive_affect <- lm(engagement_mean ~ trust_mean + positive_affect_mean, data = survey_data)

# Mediation with bootstrapping
med_postive_affect <- mediate(
  model.m = m_med_positive_affect,
  model.y = m_out_positive_affect,
  treat = "positive_affect_mean",
  mediator = "trust_mean",
  boot = TRUE,
  sims = 5000
)

summary(med_postive_affect)

#----------------------------------------------------------------------------------------------
# 9.3.2 Privacy Safety -> Trust -> Engagement
#----------------------------------------------------------------------------------------------
m_med_privacy <- lm(trust_mean ~ privacy_safety_mean, data = survey_data)
m_out_privacy <- lm(engagement_mean ~ trust_mean + privacy_safety_mean, data = survey_data)

med_privacy <- mediate(
  model.m = m_med_privacy,
  model.y = m_out_privacy,
  treat = "privacy_safety_mean",
  mediator = "trust_mean",
  boot = TRUE,
  sims = 5000
)

summary(med_privacy)

# To export mediation results to Word
med_tbl_privacy <- tibble::tibble(Effect = c("ACME (Indirect effect)", "ADE (Direct effect)", "Total effect", "Proportion mediated"),
                               Estimate = c(med_privacy$d0, med_privacy$z0, med_privacy$tau.coef, med_privacy$n0),
                               CI_lower = c(med_privacy$d0.ci[1], med_privacy$z0.ci[1], med_privacy$tau.ci[1], med_privacy$n0.ci[1]),
                               CI_upper = c(med_privacy$d0.ci[2], med_privacy$z0.ci[2], med_privacy$tau.ci[2], med_privacy$n0.ci[2]),
                               p_value = c(med_privacy$d0.p, med_privacy$z0.p, med_privacy$tau.p, med_privacy$n0.p)) %>%
  mutate(
    across(c(Estimate, CI_lower, CI_upper), ~ round(.x, 3)),
    p_value = ifelse(p_value < .001, "< .001", round(p_value, 3))
  )

med_ft_privacy <- flextable(med_tbl_privacy) %>%
  autofit() %>%
  set_caption(
    caption = "Mediation results: Privacy safety → Trust → Engagement (bootstrap, 5,000 simulations)"
  )

doc_med_privacy <- read_docx() %>%
  body_add_par(
    "Table 4.X: Mediation results for Privacy Safety, Trust, and Engagement",
    style = "heading 2"
  ) %>%
  body_add_flextable(med_ft_privacy)

print(doc_med_privacy, target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Mediation_Privacy_Trust_Engagement.docx")

#----------------------------------------------------------------------------------------------
# 9.3.3 Positive Affect -> Trust -> Engagement with covariates
#----------------------------------------------------------------------------------------------
m_med_pa_covariates <- lm(
  trust_mean ~ positive_affect_mean + clarity_diff_ai_human + control_reverse + trust_error_concern_reverse,
  data = survey_data
)

m_out_pa_covariates <- lm(
  engagement_mean ~ trust_mean + positive_affect_mean + clarity_diff_ai_human + control_reverse +
    privacy_safety_mean + comfort_confidence + trust_error_concern_reverse,
  data = survey_data
)

med_pa_covariates <- mediate(
  model.m = m_med_pa_covariates,
  model.y = m_out_pa_covariates,
  treat = "positive_affect_mean",
  mediator = "trust_mean",
  boot = TRUE,
  sims = 5000
)

summary(med_pa_covariates)

# To export mediation results to Word
med_tbl_positive <- tibble::tibble(Effect = c("ACME (Indirect effect)", "ADE (Direct effect)", "Total effect", "Proportion mediated"),
                                   Estimate = c(med_pa_covariates$d0, med_pa_covariates$z0, med_pa_covariates$tau.coef, med_pa_covariates$n0),
                                   CI_lower = c(med_pa_covariates$d0.ci[1], med_pa_covariates$z0.ci[1], med_pa_covariates$tau.ci[1], med_pa_covariates$n0.ci[1]),
                                   CI_upper = c(med_pa_covariates$d0.ci[2], med_pa_covariates$z0.ci[2], med_pa_covariates$tau.ci[2], med_pa_covariates$n0.ci[2]),
                                   p_value = c(med_pa_covariates$d0.p, med_pa_covariates$z0.p, med_pa_covariates$tau.p, med_pa_covariates$n0.p)) %>%
  mutate(
    across(c(Estimate, CI_lower, CI_upper), ~ round(.x, 3)),
    p_value = ifelse(p_value < .001, "< .001", round(p_value, 3))
  )

med_tbl_positive <- flextable(med_tbl_positive) %>%
  autofit() %>%
  set_caption(
    caption = "Mediation results: Positive Affect -> Trust -> Engagement with covariates (bootstrap, 5,000 simulations)"
  )

doc_pa_covariates <- read_docx() %>%
  body_add_flextable(med_tbl_positive)

print(doc_pa_covariates, target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Mediation_Positive_Trust_Engagement.docx")

# GGPlot for Mediation Effects with Covariates
med_df <- data.frame(
  effect = factor(
    c("ACME", "ADE", "Total Effect"),
    levels = c("Total Effect", "ADE", "ACME")),
  estimate = c(med_postive_affect$d0, med_postive_affect$z0, med_postive_affect$tau.coef),
  lower = c(med_postive_affect$d0.ci[1], med_postive_affect$z0.ci[1], med_postive_affect$tau.ci[1]),
  upper = c(med_postive_affect$d0.ci[2], med_postive_affect$z0.ci[2], med_postive_affect$tau.ci[2])
)

# GGPlot for Mediation Effects
ggplot(med_df, aes(x = estimate, y = effect)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey60") +
  geom_point(size = 3, color = "coral") +
  geom_errorbarh(
    aes(xmin = lower, xmax = upper),
    width = 0.2,
    linewidth = 0.8,
    color = "grey25",
    orientation = "y"
  ) +
  labs(
    title = "Mediation Analysis: Positive Affect → Trust → Engagement",
    x = "Effect size",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(size = 13,face = "bold", hjust = 0.5),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold", angle = 25, hjust = 1),
    axis.text.y = element_text(face = "bold", hjust = 0.5),
    axis.line.x = element_line(color = "grey50", linewidth = 0.6)
  )

#==============================================================================================
# 9.4 Moderation Analysis
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 9.4.1 Moderation: Privacy moderates Trust → Engagement
#----------------------------------------------------------------------------------------------
survey_data <- survey_data %>%
  mutate(
    trust_c = scale(trust_mean, center = TRUE, scale = FALSE),
    privacy_c = scale(privacy_safety_mean, center = TRUE, scale = FALSE),
    trust_x_privacy = trust_c * privacy_c
  )

m_mod_privacy <- lm(
  engagement_mean ~ trust_c + privacy_c + trust_x_privacy,
  data = survey_data
)

summary(m_mod_privacy)
vif(m_mod_privacy)

# To export regression table to Word
# Tidy model
tbl_moderation <- tidy(m_mod_privacy, conf.int = FALSE)

# Add significance stars
tbl_moderation$stars <- cut(tbl_moderation$p.value, breaks = c(-Inf, .001, .01, .05, .1, Inf),
                            labels = c("***", "**", "*", ".", "")
)

# Combine estimate + stars
tbl_moderation$estimate_star <- paste0(sprintf("%.3f", as.numeric(tbl_moderation$estimate)),tbl_moderation$stars)

tbl_moderation$std.error <- sprintf("%.3f", as.numeric(tbl_moderation$std.error))
tbl_moderation$p.value   <- sprintf("%.3f", as.numeric(tbl_moderation$p.value))

# Create Word table
ft_moderation <- autofit(flextable(tbl_moderation[, c("term", "estimate_star", "std.error", "p.value")]))

print(body_add_flextable(read_docx(), ft_moderation),
      target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table_moderation.docx"
)

stargazer(
  m_mod_privacy,
  type = "html",
  out = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table_moderation.html",
  star.cutoffs = c(.1, .05, .01, .001),
  digits = 3
)

#==============================================================================================
# 9.5 Additional Analyses and Robustness Checks
#==============================================================================================

#----------------------------------------------------------------------------------------------
# 9.5.1 Engagement Model Robustness Check
#----------------------------------------------------------------------------------------------
robust_engage <- coeftest(m_engage_full_regression, vcov = vcovHC(m_engage_full_regression, type = "HC1"))
robust_table <- tidy(robust_engage)

# To export robustness table to Word
ft_robust <- autofit(flextable(robust_table))
doc_robust <- body_add_flextable(body_add_par(read_docx(), "Robust Regression Results (HC1)", style = "heading 1"), ft_robust)
print(doc_robust, target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/Robust_Engagement_Regression.docx")
#----------------------------------------------------------------------------------------------
# 9.5.2 Simplified Engagement Model
#----------------------------------------------------------------------------------------------
m_engage_simplified <- lm(engagement_mean ~ trust_mean + positive_affect_mean + comfort_confidence + privacy_safety_mean,
                          data = survey_data)

summary(m_engage_simplified)
vif(m_engage_simplified)

# To export regression table to Word
# Tidy model
tbl_simplified <- tidy(m_engage_simplified, conf.int = FALSE)

# Add significance stars
tbl_simplified$stars <- cut(tbl_simplified$p.value, breaks = c(-Inf, .001, .01, .05, .1, Inf),
                            labels = c("***", "**", "*", ".", ""))
tbl_simplified$estimate_star <- paste0(sprintf("%.3f", as.numeric(tbl_simplified$estimate)),tbl_simplified$stars)

tbl_simplified$std.error <- sprintf("%.3f", as.numeric(tbl_simplified$std.error))
tbl_simplified$p.value   <- sprintf("%.3f", as.numeric(tbl_simplified$p.value))

# Create Word table
ft_simplified <- autofit(flextable(tbl_simplified[, c("term", "estimate_star", "std.error", "p.value")]))

print(body_add_flextable(read_docx(), ft_simplified),
      target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table_simplified.docx"
)

stargazer(
  m_engage_simplified,
  type = "html",
  out = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/regression_table_simplified.html",
  star.cutoffs = c(.1, .05, .01, .001),
  digits = 3
)

# Exporting regression as tables
ft_combined <- modelsummary(
  list(
    "Trust (baseline)" = m_trust_base,
    "Engagement (baseline)" = m_engage_base,
    "Engagement (hier step3)" = m_engage_full_regression
  ),
  statistic = "({std.error})",
  stars = TRUE,
  output = "flextable"
)
read_docx() |>
  body_add_flextable(ft_combined) |>
  print(target = "C:/Users/balaj/Documents/MSc Business Analytics - Balaji Sekar/Dissertation/Survey_Data/combined_regression_models.docx")

#==============================================================================================
# End of Main Script
#==============================================================================================

#==============================================================================================
# Appendix: Additional Code Snippets
#==============================================================================================

# Check levels and counts
table(survey_data$location_final)

# Check model aliasing
alias(m_trust_demographics)

# Check correlations between key variables

# Select variables for correlation analysis
correlation_vars <- survey_data[, c(
  "trust_mean",             # 2-item trust composite
  "trust_error_concern_reverse", # distrust / error concern (reversed)
  "privacy_safety_mean",    # 4-item privacy safety composite
  "privacy_misuse_worry",   # single-item worry
  "engagement_mean",        # 5-item engagement composite
  "positive_affect_mean",   # 2-item positive affect composite
  "comfort_confidence",     # comfort / confidence
  "anxiety",                # anxiety
  "control_reverse",        # perceived control (reversed)
  "clarity_diff_ai_human"   # clarity in distinguishing AI vs human
)]

# Correlation matrix
correlation_matrix <- cor(correlation_vars, use = "pairwise.complete.obs")

# Print rounded correlation matrix
print(round(correlation_matrix, 3))

# visual correlation panel
pairs.panels(
  correlation_vars,
  method   = "pearson",
  hist.col = "#69b3a2",
  density  = TRUE,
  ellipses = TRUE
)

# --------------------------------------------------------------

# EDA: Summary statistics for key variables
summary(survey_data[, c(
  "trust_mean",
  "trust_error_concern_reverse",
  "privacy_safety_mean",
  "privacy_misuse_worry",
  "engagement_mean",
  "positive_affect_mean",
  "comfort_confidence",
  "anxiety",
  "control_reverse",
  "clarity_diff_ai_human"
)])

# Total number of rows in cleaned dataset
n_valid <- nrow(survey_data)
n_valid

# Count missing values for each variable
colSums(is.na(survey_data))

# Total missing values as a percentage of all cells
total_cells <- prod(dim(survey_data))
missing_pct <- sum(is.na(survey_data)) / total_cells * 100
missing_pct

n_valid <- nrow(survey_data)

missing_summary <- survey_data %>%
  summarise_all(~ sum(is.na(.))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_count") %>%
  mutate(missing_pct = round(missing_count / n_valid * 100, 2))
print(missing_summary)

# Demographic summaries

table(survey_data$gender)
prop.table(table(survey_data$gender)) * 100   # percentages

table(survey_data$age)
prop.table(table(survey_data$age)) * 100

summary(survey_data$age)

table(survey_data$education_final)
prop.table(table(survey_data$education_final)) * 100

table(survey_data$income_level)
prop.table(table(survey_data$income_level)) * 100

table(survey_data$location_final)
prop.table(table(survey_data$location_final)) * 100

table(survey_data$occupation_status)
prop.table(table(survey_data$occupation_status)) * 100

table(survey_data$marital_status)
prop.table(table(survey_data$marital_status)) * 100

#--------------------------------------------------------------

str(survey_data[, c("trust_best_interest", "trust_understanding")])
sum(is.na(survey_data$trust_best_interest))
sum(is.na(survey_data$trust_understanding))
sum(is.infinite(survey_data$trust_best_interest))
sum(is.infinite(survey_data$trust_understanding))
summary(survey_data$trust_best_interest)
summary(survey_data$trust_understanding)
charToRaw(as.character(survey_data$trust_best_interest[1:10]))
charToRaw(as.character(survey_data$trust_understanding[1:10]))
?alpha

#----------------------------------------------------------------------------------------------
core_desc <- psych::describe(core_df) %>%
  as.data.frame() %>%
  select(n, mean, sd, min, max, skew, kurtosis)

print(round(core_desc, 3))

#----------------------------------------------------------------------------------------------
par(mfrow = c(1, 2))  # side-by-side
plot(med_postive_affect, main = "Mediation: Positive Affect → Trust → Engagement")
plot(med_postive_affect, plot.type = "sens", main = "Sensitivity Analysis (ρ)")
par(mfrow = c(1, 1))

# Mediation Plots
plot(med_postive_affect)
plot(med_privacy)
plot(med_pa_covariates)
#==============================================================================================
# End of Appendix
#==============================================================================================