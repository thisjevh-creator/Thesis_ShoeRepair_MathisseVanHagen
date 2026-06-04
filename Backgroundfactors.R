# =============================================================================
# Background Factors Regression Analysis
# Examines whether demographic characteristics predict shoe repair behavior
# Replicates Table 14, 15 and 16 structure from Jolan Delbarre (2023-2024)
# =============================================================================

library(tidyverse)
library(broom)
library(lmtest)
library(sandwich)
library(knitr)
library(kableExtra)
library(writexl)
library(car)


# =============================================================================
# SECTION 1: LOAD DATA
# =============================================================================
# Primary data (BEH constructs + demographics) comes from professor's cleaned Excel.
# PersonalStyle, DifficultFeet, ShoesBought are pulled from the original raw CSV
# for the same 184 respondents, matched by timestamp.

library(readxl)

prof_df <- read_excel("Data/Owaisdatafileexcel.xlsx")

# Rename demographic columns to drop the "c. " prefix
df <- prof_df %>%
  rename(
    Age       = `c. Age`,
    Gender    = `c. Gender`,
    Education = `c. Education`,
    Income    = `c. Income`
  ) %>%
  select(Age, Gender, Education, Income,
         ATT1:ATT4, SN1:SN4, PBC1:PBC4, INT1:INT4,
         BEH1:BEH4, EI1:EI3, SA1:SA3, PCV1:PCV3) %>%
  as.data.frame()

# Load raw values CSV to pull the extra background variables
raw <- read.csv(
  "Data/Data_values/Shoe Repair Behavior_April 17, 2026_14.35.csv",
  header = TRUE, na.strings = c("", "NA")
)
raw <- raw[-c(1, 2), ]
rownames(raw) <- NULL

# Match Excel rows to raw CSV rows via RecordedDate.
# The Excel stores UTC; the raw CSV stores UTC+7 (rows 1-149) or UTC+8 (rows 150+).
t_prof <- as.numeric(trunc(as.POSIXct(prof_df$Date, tz = "UTC")))
t_raw  <- as.numeric(as.POSIXct(raw$RecordedDate,
                                 format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))
row_map <- sapply(t_prof, function(t) {
  for (offset in c(7L * 3600L, 8L * 3600L)) {
    diffs <- abs(t_raw - (t + offset))
    if (min(diffs, na.rm = TRUE) <= 1L) return(which.min(diffs))
  }
  NA_integer_
})

df$PersonalStyle <- as.numeric(raw$Q52[row_map])
df$DifficultFeet <- ifelse(raw$Q53[row_map] == "6" | is.na(raw$Q53[row_map]), 0, 1)
df$ShoesBought   <- as.numeric(raw$Q74[row_map])

cat("Data loaded:", nrow(df), "rows x", ncol(df), "columns\n")
cat("Personal style distribution:\n"); print(table(df$PersonalStyle))
cat("\nDifficult feet (1=yes, 0=no):\n"); print(table(df$DifficultFeet))
cat("\nShoes bought distribution:\n"); print(table(df$ShoesBought))


# =============================================================================
# SECTION 2: VARIABLE SETUP
# =============================================================================
# Composite BEH score = mean of BEH1–BEH4 (1–5 scale)
# Age, Gender, Education, Income are Qualtrics-coded numeric values
# Adjust factor levels/labels below to match your Qualtrics coding

df <- df %>%
  mutate(
    BEH_score  = rowMeans(select(., BEH1, BEH2, BEH3, BEH4), na.rm = TRUE),
    BEH_binary = ifelse(BEH_score > 1, 1, 0),
    Age       = as.numeric(Age),
    Gender    = as.numeric(Gender),
    Education = as.numeric(Education),
    Income    = as.numeric(Income)
  )


# =============================================================================
# SECTION 3: DATA OVERVIEW
# =============================================================================

cat("\n========== DATA OVERVIEW ==========\n")
cat("Total respondents:", nrow(df), "\n")
cat("Never repaired (BEH_score = 1):", sum(df$BEH_score == 1, na.rm = TRUE), "\n")
cat("Has repaired (BEH_score > 1):", sum(df$BEH_score > 1, na.rm = TRUE), "\n\n")

cat("--- Summary of BEH score ---\n")
print(summary(df$BEH_score))

cat("\nMean BEH score:", round(mean(df$BEH_score, na.rm = TRUE), 2), "\n")
cat("Median BEH score:", round(median(df$BEH_score, na.rm = TRUE), 2), "\n")

cat("\n--- Gender distribution ---\n")
print(table(df$Gender))
cat("\n--- Education distribution ---\n")
print(table(df$Education))
cat("\n--- Income distribution ---\n")
print(table(df$Income))
cat("\n--- Age summary ---\n")
print(summary(df$Age))


# =============================================================================
# SECTION 4: TABLE 14 — LINEAR REGRESSION (ALL RESPONDENTS)
# =============================================================================
# Dependent variable: BEH_score (all respondents including those who never repaired)

cat("\n\n========== TABLE 14: LINEAR REGRESSION (ALL RESPONDENTS) ==========\n")

model_full <- lm(BEH_score ~ Age + Gender + Education + Income + PersonalStyle + DifficultFeet + ShoesBought,
                 data = df)

summary(model_full)

table14 <- tidy(model_full) %>%
  mutate(
    `Unstandardized β` = round(estimate, 3),
    `Std. Error`        = round(std.error, 3),
    `t-value`           = round(statistic, 3),
    `p-value`           = round(p.value, 3)
  ) %>%
  select(term, `Unstandardized β`, `Std. Error`, `t-value`, `p-value`)

std_model <- lm(scale(BEH_score) ~ scale(Age) + Gender + Education + scale(Income) + scale(PersonalStyle) + DifficultFeet + scale(ShoesBought), data = df)
std_betas <- tidy(std_model)$estimate
table14$`Standardized β` <- round(std_betas, 3)

table14 <- table14 %>%
  select(term, `Unstandardized β`, `Std. Error`, `Standardized β`, `t-value`, `p-value`)

cat("\n--- Table 14 Output ---\n")
print(table14)

cat("\nR-squared:", round(summary(model_full)$r.squared, 3))
cat("\nAdjusted R-squared:", round(summary(model_full)$adj.r.squared, 3), "\n")

cat("\n--- VIF (Variance Inflation Factors) ---\n")
print(vif(model_full))


# =============================================================================
# SECTION 5: IDENTIFY AND REMOVE OUTLIERS
# =============================================================================
# Outliers via Cook's Distance (threshold: 4/n)
# Non-repairers (BEH_score = 1) are also excluded for Table 15

cat("\n\n========== OUTLIER DETECTION ==========\n")

cooks_d     <- cooks.distance(model_full)
cook_thresh <- 4 / nrow(df)
outlier_idx <- which(cooks_d > cook_thresh)

cat("Cook's Distance threshold (4/n):", round(cook_thresh, 5), "\n")
cat("Number of outliers detected:", length(outlier_idx), "\n")
cat("Outlier row indices:", outlier_idx, "\n")

df_repairers <- df %>% filter(BEH_score > 1)
valid_outliers <- outlier_idx[outlier_idx <= nrow(df_repairers)]
df_clean <- df_repairers %>% slice(-valid_outliers)

cat("\nRows after removing non-repairers and outliers:", nrow(df_clean), "\n")


# =============================================================================
# SECTION 6: TABLE 15 — LINEAR REGRESSION (REPAIRERS ONLY, NO OUTLIERS)
# =============================================================================
# Dependent variable: BEH_score among those who have repaired

cat("\n\n========== TABLE 15: LINEAR REGRESSION (REPAIRERS ONLY, NO OUTLIERS) ==========\n")

model_clean <- lm(BEH_score ~ Age + Gender + Education + Income + PersonalStyle + DifficultFeet + ShoesBought,
                  data = df_clean)

summary(model_clean)

table15 <- tidy(model_clean) %>%
  mutate(
    `Unstandardized β` = round(estimate, 3),
    `Std. Error`        = round(std.error, 3),
    `t-value`           = round(statistic, 3),
    `p-value`           = round(p.value, 3)
  ) %>%
  select(term, `Unstandardized β`, `Std. Error`, `t-value`, `p-value`)

std_model_clean <- lm(scale(BEH_score) ~ scale(Age) + Gender + Education + scale(Income) + scale(PersonalStyle) + DifficultFeet + scale(ShoesBought), data = df_clean)
std_betas_clean <- tidy(std_model_clean)$estimate
table15$`Standardized β` <- round(std_betas_clean, 3)

table15 <- table15 %>%
  select(term, `Unstandardized β`, `Std. Error`, `Standardized β`, `t-value`, `p-value`)

cat("\n--- Table 15 Output ---\n")
print(table15)

cat("\nR-squared:", round(summary(model_clean)$r.squared, 3))
cat("\nAdjusted R-squared:", round(summary(model_clean)$adj.r.squared, 3), "\n")


# =============================================================================
# SECTION 7: TABLE 16 — BINARY LOGISTIC REGRESSION
# =============================================================================
# Dependent variable: BEH_binary (1 = has repaired, 0 = never repaired)
# Uses full dataset. 20 iterations as in Jolan's paper.

cat("\n\n========== TABLE 16: BINARY LOGISTIC REGRESSION ==========\n")

cat("Respondents who repaired (1):", sum(df$BEH_binary, na.rm = TRUE), "\n")
cat("Respondents who never repaired (0):", sum(df$BEH_binary == 0, na.rm = TRUE), "\n")

logit_model <- glm(BEH_binary ~ Age + Gender + Education + Income + PersonalStyle + DifficultFeet + ShoesBought,
                   data    = df,
                   family  = binomial(link = "logit"),
                   control = glm.control(maxit = 20))

summary(logit_model)

logit_tidy <- tidy(logit_model, conf.int = TRUE, exponentiate = FALSE)

table16 <- logit_tidy %>%
  mutate(
    B          = round(estimate, 3),
    S.E.       = round(std.error, 3),
    Wald       = round((estimate / std.error)^2, 3),
    df_col     = 1,
    `p-value`  = round(p.value, 3),
    `Exp(β)`   = round(exp(estimate), 3),
    `Lower CI` = round(exp(conf.low), 3),
    `Upper CI` = round(exp(conf.high), 3)
  ) %>%
  select(term, B, S.E., Wald, df_col, `p-value`, `Exp(β)`, `Lower CI`, `Upper CI`) %>%
  rename(df = df_col)

cat("\n--- Table 16 Output ---\n")
print(table16)

cat("\nLog-likelihood:", round(logLik(logit_model), 3))
cat("\nAIC:", round(AIC(logit_model), 3))
cat("\nNull deviance:", round(logit_model$null.deviance, 3))
cat("\nResidual deviance:", round(logit_model$deviance, 3))

null_model <- glm(BEH_binary ~ 1, data = df, family = binomial())
nagelkerke <- 1 - exp((logit_model$deviance - null_model$deviance) / nrow(df))
nagelkerke <- nagelkerke / (1 - exp(-null_model$deviance / nrow(df)))
cat("\nNagelkerke Pseudo R²:", round(nagelkerke, 3), "\n")


# =============================================================================
# SECTION 8: EXPORT TABLES TO EXCEL
# =============================================================================

write_xlsx(
  list(
    "Table14_AllRespondents"      = table14,
    "Table15_RepairersNoOutliers" = table15,
    "Table16_LogisticRegression"  = table16
  ),
  path = "Data/Backgroundfactors_tables.xlsx"
)

cat("\nAll tables exported to: Data/Backgroundfactors_tables.xlsx\n")


# =============================================================================
# SECTION 9: REPAIR BEHAVIOR BY PERSONAL STYLE
# =============================================================================

style_summary <- df %>%
  group_by(PersonalStyle) %>%
  summarise(
    N             = n(),
    Mean_BEH      = round(mean(BEH_score, na.rm = TRUE), 2),
    Pct_Repairers = round(mean(BEH_binary, na.rm = TRUE) * 100, 1)
  ) %>%
  arrange(desc(Mean_BEH))

cat("\n========== REPAIR BEHAVIOR BY PERSONAL STYLE ==========\n")
cat("(sorted by mean repair score, highest first)\n\n")
print(style_summary)


# =============================================================================
# SECTION 10: REPAIR BEHAVIOR BY SHOES BOUGHT
# =============================================================================
# Shows whether heavy shoe buyers are more likely to repair

shoes_summary <- df %>%
  filter(!is.na(ShoesBought)) %>%
  mutate(ShoesBought_label = case_when(
    ShoesBought == 1 ~ "0 pairs",
    ShoesBought == 2 ~ "1 pair",
    ShoesBought == 3 ~ "2–4 pairs",
    ShoesBought == 4 ~ "5–8 pairs",
    ShoesBought == 5 ~ "9+ pairs"
  )) %>%
  mutate(ShoesBought_label = factor(ShoesBought_label,
    levels = c("0 pairs", "1 pair", "2–4 pairs", "5–8 pairs", "9+ pairs"))) %>%
  group_by(ShoesBought_label) %>%
  summarise(
    N             = n(),
    Mean_BEH      = round(mean(BEH_score, na.rm = TRUE), 2),
    Pct_Repairers = round(mean(BEH_binary, na.rm = TRUE) * 100, 1)
  ) %>%
  arrange(ShoesBought_label)

cat("\n========== REPAIR BEHAVIOR BY SHOES BOUGHT (PAST 12 MONTHS) ==========\n")
cat("(ordered from fewest to most pairs bought)\n\n")
print(shoes_summary)


# =============================================================================
# SECTION 11: SIGNIFICANCE FLAGGING


# =============================================================================

add_stars <- function(p) {
  case_when(
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    TRUE      ~ ""
  )
}

cat("\n--- Table 14 with significance stars ---\n")
table14 %>% mutate(Sig = add_stars(`p-value`)) %>% print()

cat("\n--- Table 15 with significance stars ---\n")
table15 %>% mutate(Sig = add_stars(`p-value`)) %>% print()

cat("\n--- Table 16 with significance stars ---\n")
table16 %>% mutate(Sig = add_stars(`p-value`)) %>% print()


# =============================================================================
# END OF SCRIPT
# =============================================================================
