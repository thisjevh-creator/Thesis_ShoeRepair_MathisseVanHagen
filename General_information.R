# =============================================================================
# SAMPLE DESCRIPTION SCRIPT
# Produces a full description of your respondent group
# Similar to Table 7 & Table 9 in Jolan Delbarre (2023-2024)
# =============================================================================

library(tidyverse)
library(janitor)
library(writexl)
library(scales)
% ============================================================
  % NOTES ON COLOURS AND FIGURES
% ============================================================
  %
% The thesis currently uses red/green contrasts in several figures.
% These should be replaced with a colour-blind safe palette.
% Recommended palette (from VizPalette / OKabe & Ito 2008):
  %   Blue:   #0072B2
  %   Orange: #E69F00
  %   Teal:   #009E73    (avoid as main for green-blind readers; use sparingly)
  %   Yellow: #F0E442
  %   Sky:    #56B4E9
  %   Vermil: #D55E00
  %   Purple: #CC79A7
  %   Black:  #000000
  %
% For the SA/EI combined figure and WTP boxplots, use Blue (#0072B2) for
  % leather and Orange (#E69F00) for sneakers throughout.
    % For the correlation heatmaps, use a sequential single-hue blue palette
    % (e.g., from white to #0072B2) rather than a diverging red-green scale.
       % For the PSM curves, use Black for the "too cheap" line, #0072B2 for
       % "bargain", #E69F00 for "getting expensive", and #D55E00 for "too expensive".
       %
       % All axis tick labels and numbers should be rendered in bold black (font
                                                                            % weight = bold, colour = #000000) for readability.
                                                                              % ============================================================
                                                                              


# SECTION 1: LOAD DATA
# =============================================================================
# Use professor's cleaned Excel to determine which 184 respondents to keep,
# then pull the survey labels from the original raw CSV for those same rows.

library(readxl)

prof_df <- read_excel("Data/Owaisdatafileexcel.xlsx")

raw_labels <- read.csv(
  "Data/Data_labels/Shoe Repair Behavior_April 17, 2026_14.35.csv",
  header = TRUE, na.strings = c("", "NA")
)
raw_labels <- raw_labels[-c(1, 2), ]
rownames(raw_labels) <- NULL

# Match Excel rows to raw CSV rows via RecordedDate.
# The Excel stores UTC; the raw CSV stores UTC+7 (rows 1-149) or UTC+8 (rows 150+).
t_prof <- as.numeric(trunc(as.POSIXct(prof_df$Date, tz = "UTC")))
t_raw  <- as.numeric(as.POSIXct(raw_labels$RecordedDate,
                                 format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))
row_map <- sapply(t_prof, function(t) {
  for (offset in c(7L * 3600L, 8L * 3600L)) {
    diffs <- abs(t_raw - (t + offset))
    if (min(diffs, na.rm = TRUE) <= 1L) return(which.min(diffs))
  }
  NA_integer_
})

raw_labels <- raw_labels[row_map, ]
rownames(raw_labels) <- NULL

# Build the working dataframe from label columns (already readable text)
df <- tibble(
  Age           = raw_labels$Q58,
  Gender        = raw_labels$Q59,
  Education     = raw_labels$Q60,
  Income        = raw_labels$Q61,
  PersonalStyle = raw_labels$Q52,
  DifficultFeet = ifelse(
    is.na(raw_labels$Q53) | raw_labels$Q53 == "None of the above",
    "No difficulties", "Has shoe difficulties"
  ),
  ShoesBought   = raw_labels$Q74,
  RepairHistory = raw_labels$Q75,
  RepairTimes   = raw_labels$Q76
)

cat("=== DATA CHECK ===\n")
cat("Rows (respondents):", nrow(df), "\n")
cat("Columns (variables):", ncol(df), "\n\n")


# =============================================================================
# SECTION 2: HELPER FUNCTION
# =============================================================================

freq_table <- function(data, variable, label) {
  data %>%
    filter(!is.na({{ variable }})) %>%
    count({{ variable }}) %>%
    mutate(
      Percentage     = round(n / sum(n) * 100, 1),
      Characteristic = label
    ) %>%
    rename(Description = {{ variable }}, Frequency = n) %>%
    mutate(Description = as.character(Description)) %>%
    select(Characteristic, Description, Frequency, Percentage)
}


# =============================================================================
# SECTION 3: FREQUENCY TABLES PER VARIABLE
# =============================================================================

cat("\n========== AGE ==========\n")
age_tbl <- freq_table(df, Age, "Age")
print(age_tbl)

cat("\n========== GENDER ==========\n")
gender_tbl <- freq_table(df, Gender, "Gender")
print(gender_tbl)

cat("\n========== EDUCATION ==========\n")
edu_tbl <- freq_table(df, Education, "Education")
print(edu_tbl)

cat("\n========== INCOME ==========\n")
income_tbl <- freq_table(df, Income, "Income")
print(income_tbl)

cat("\n========== PERSONAL STYLE ==========\n")
style_tbl <- freq_table(df, PersonalStyle, "Personal Style")
print(style_tbl)

cat("\n========== DIFFICULT FEET ==========\n")
feet_tbl <- freq_table(df, DifficultFeet, "Difficult Feet")
print(feet_tbl)

cat("\n========== SHOES BOUGHT (PAST 12 MONTHS) ==========\n")
shoes_tbl <- freq_table(df, ShoesBought, "Shoes Bought Past 12 Months")
print(shoes_tbl)

cat("\n========== REPAIR HISTORY ==========\n")
repair_tbl <- freq_table(df, RepairHistory, "Ever Repaired Shoes")
print(repair_tbl)

cat("\n========== REPAIR TIMES (repairers only) ==========\n")
repair_times_tbl <- df %>%
  filter(RepairHistory != "No", !is.na(RepairTimes)) %>%
  freq_table(RepairTimes, "Number of Times Repaired")
print(repair_times_tbl)


# =============================================================================
# SECTION 4: COMBINED SUMMARY TABLE (thesis-ready)
# =============================================================================

summary_table <- bind_rows(
  age_tbl, gender_tbl, edu_tbl, income_tbl,
  style_tbl, feet_tbl, shoes_tbl, repair_tbl, repair_times_tbl
)

cat("\n\n========== FULL SAMPLE DESCRIPTION TABLE ==========\n")
print(summary_table, n = Inf)


# =============================================================================
# SECTION 5: KEY NUMBERS FOR THESIS TEXT
# =============================================================================

total <- nrow(df)
cat("\n\n========== KEY NUMBERS FOR YOUR THESIS TEXT ==========\n")
cat("Total respondents:", total, "\n\n")

gender_split <- df %>%
  filter(!is.na(Gender)) %>%
  count(Gender) %>%
  mutate(pct = round(n / total * 100, 1))
cat("--- Gender split ---\n"); print(gender_split)

repair_split <- df %>%
  filter(!is.na(RepairHistory)) %>%
  mutate(ever_repaired = ifelse(RepairHistory == "No", "No", "Yes")) %>%
  count(ever_repaired) %>%
  mutate(pct = round(n / total * 100, 1))
cat("\n--- Ever repaired ---\n"); print(repair_split)

higher_edu <- df %>%
  filter(Education %in% c("Bachelor's degree", "Master's degree", "Doctoral degree (PhD)")) %>%
  nrow()
cat("\n--- Higher education (Bachelor+):", higher_edu,
    "(", round(higher_edu / total * 100, 1), "%) ---\n")

top_style <- df %>%
  filter(!is.na(PersonalStyle)) %>%
  count(PersonalStyle, sort = TRUE) %>%
  slice(1)
cat("\n--- Most common personal style:", top_style$PersonalStyle,
    "(n =", top_style$n, ",", round(top_style$n / total * 100, 1), "%) ---\n")

top_age <- df %>%
  filter(!is.na(Age)) %>%
  count(Age, sort = TRUE) %>%
  slice(1)
cat("\n--- Most common age group:", top_age$Age,
    "(n =", top_age$n, ",", round(top_age$n / total * 100, 1), "%) ---\n")

difficult_pct <- round(sum(df$DifficultFeet == "Has shoe difficulties", na.rm = TRUE) / total * 100, 1)
cat("\n--- Respondents with difficult feet:", difficult_pct, "% ---\n")


# =============================================================================
# SECTION 6: BAR CHARTS
# =============================================================================

plot_bar <- function(data, variable, title, filename) {
  p <- data %>%
    filter(!is.na({{ variable }})) %>%
    count({{ variable }}) %>%
    mutate(pct = n / sum(n) * 100) %>%
    ggplot(aes(x = reorder({{ variable }}, -pct), y = pct)) +
    geom_col(fill = "#0072B2", width = 0.7) +
    geom_text(aes(label = paste0(round(pct, 1), "%")), vjust = -0.4, size = 3.5) +
    labs(title = title, x = "", y = "Percentage (%)") +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.x        = element_text(angle = 30, hjust = 1, face = "bold", color = "black"),
      axis.text.y        = element_text(face = "bold", color = "black"),
      plot.title         = element_text(face = "bold"),
      panel.grid.major.x = element_blank()
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))
  ggsave(filename, p, width = 7, height = 4.5, dpi = 150)
  print(p)
  cat("Saved:", filename, "\n")
}

plot_bar(df, Age,           "Age Distribution",              "Data/plot_age.png")
plot_bar(df, Gender,        "Gender Distribution",           "Data/plot_gender.png")
plot_bar(df, Education,     "Education Level",               "Data/plot_education.png")
plot_bar(df, Income,        "Income Distribution",           "Data/plot_income.png")
plot_bar(df, PersonalStyle, "Personal Style",                "Data/plot_style.png")
plot_bar(df, DifficultFeet, "Difficult Feet",                "Data/plot_feet.png")
plot_bar(df, ShoesBought,   "Shoes Bought (Past 12 Months)", "Data/plot_shoes.png")
plot_bar(df, RepairHistory, "Repair History",                "Data/plot_repair.png")


# =============================================================================
# SECTION 7: EXPORT TO EXCEL
# =============================================================================

write_xlsx(
  list(
    "Full_Summary"  = summary_table,
    "Age"           = age_tbl,
    "Gender"        = gender_tbl,
    "Education"     = edu_tbl,
    "Income"        = income_tbl,
    "PersonalStyle" = style_tbl,
    "DifficultFeet" = feet_tbl,
    "ShoesBought"   = shoes_tbl,
    "RepairHistory" = repair_tbl,
    "RepairTimes"   = repair_times_tbl
  ),
  path = "Data/General_information_tables.xlsx"
)

cat("\nAll tables exported to: Data/General_information_tables.xlsx\n")
cat("All charts saved to: Data/\n")


# =============================================================================
# SECTION 8: LIKERT DISTRIBUTION CHARTS (SA & EI ITEMS)
# =============================================================================

likert_levels <- c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree")
likert_colors <- c(
  "Strongly Disagree" = "#D55E00",
  "Disagree"          = "#E69F00",
  "Neutral"           = "#999999",
  "Agree"             = "#56B4E9",
  "Strongly Agree"    = "#0072B2"
)

build_likert_df <- function(item_map, source_df) {
  purrr::map_dfr(names(item_map), function(col) {
    tibble(
      Item  = item_map[[col]],
      Score = as.numeric(source_df[[col]])
    )
  }) %>%
    filter(!is.na(Score)) %>%
    mutate(Response = factor(likert_levels[Score], levels = likert_levels)) %>%
    count(Item, Response, .drop = FALSE) %>%
    group_by(Item) %>%
    mutate(Pct = round(n / sum(n) * 100, 1)) %>%
    ungroup()
}

plot_diverging_likert <- function(data, title, filename) {
  items <- unique(data$Item)

  plot_df <- purrr::map_dfr(items, function(item) {
    d   <- data %>% filter(Item == item)
    pct <- setNames(d$Pct, as.character(d$Response))

    n_pct  <- pct["Neutral"]
    sd_pct <- pct["Strongly Disagree"]
    dg_pct <- pct["Disagree"]
    a_pct  <- pct["Agree"]
    sa_pct <- pct["Strongly Agree"]

    tibble(
      Item     = item,
      Response = factor(likert_levels, levels = likert_levels),
      xmin     = c(
        -n_pct/2 - dg_pct - sd_pct,   # SD: leftmost
        -n_pct/2 - dg_pct,             # D
        -n_pct/2,                       # N left edge
         n_pct/2,                       # A left edge
         n_pct/2 + a_pct               # SA left edge
      ),
      xmax     = c(
        -n_pct/2 - dg_pct,             # SD right edge
        -n_pct/2,                       # D right edge
         n_pct/2,                       # N right edge
         n_pct/2 + a_pct,              # A right edge
         n_pct/2 + a_pct + sa_pct      # SA rightmost
      ),
      Pct = c(sd_pct, dg_pct, n_pct, a_pct, sa_pct)
    )
  }) %>%
    mutate(
      mid          = (xmin + xmax) / 2,
      Item_wrapped = factor(
        stringr::str_wrap(Item, width = 40),
        levels = rev(stringr::str_wrap(unique(Item), width = 40))
      )
    )

  p <- ggplot(plot_df, aes(fill = Response)) +
    geom_rect(aes(
      xmin = xmin, xmax = xmax,
      ymin = as.numeric(Item_wrapped) - 0.35,
      ymax = as.numeric(Item_wrapped) + 0.35
    )) +
    geom_text(
      aes(x     = mid,
          y     = as.numeric(Item_wrapped),
          label = ifelse((xmax - xmin) >= 5, paste0(round(Pct, 1), "%"), "")),
      color = "white", fontface = "bold", size = 3.5
    ) +
    geom_vline(xintercept = 0, color = "black", linewidth = 0.5) +
    scale_fill_manual(values = likert_colors, breaks = likert_levels) +
    scale_x_continuous(
      breaks = c(-75, -50, -25, 0, 25, 50, 75),
      labels = c("75%", "50%", "25%", "0%", "25%", "50%", "75%")
    ) +
    scale_y_continuous(
      breaks = seq_along(levels(plot_df$Item_wrapped)),
      labels = levels(plot_df$Item_wrapped)
    ) +
    labs(x = NULL, y = NULL, fill = NULL, title = title) +
    theme_classic(base_size = 12) +
    theme(
      plot.title         = element_text(face = "bold", size = 13, hjust = 0.5),
      axis.text.y        = element_text(face = "bold", color = "black", size = 10),
      axis.text.x        = element_text(face = "bold", color = "black", size = 10),
      legend.position    = "bottom",
      legend.text        = element_text(size = 9),
      panel.grid.major.x = element_line(color = "grey90"),
      panel.grid.major.y = element_blank(),
      plot.background    = element_rect(fill = "white", color = NA)
    ) +
    guides(fill = guide_legend(nrow = 1))

  ggsave(filename, p, width = 8, height = 4.5, dpi = 300)
  cat("Saved:", filename, "\n")
  print(p)
}

# Chart 1 — Service Accessibility
sa_items <- c(
  SA1 = "I don't know any reliable shoe repair places near me",
  SA2 = "The process of getting shoes repaired feels complicated and time-consuming"
)
sa_data <- build_likert_df(sa_items, prof_df)
cat("\n========== SA LIKERT DISTRIBUTION ==========\n")
print(sa_data)
if (!dir.exists("figures")) dir.create("figures")

plot_diverging_likert(
  sa_data,
  title    = "Service Accessibility items (n=184)",
  filename = "figures/sa_chart.png"
)

# Chart 2 — Economic Incentive
ei_items <- c(
  EI2 = "The main reason people don't repair shoes is that the cost feels too high",
  EI3 = "The idea of paying for repairs feels like paying twice for the same product"
)
ei_data <- build_likert_df(ei_items, prof_df)
cat("\n========== EI LIKERT DISTRIBUTION ==========\n")
print(ei_data)

plot_diverging_likert(
  ei_data,
  title    = "Economic Incentive items (n=184)",
  filename = "figures/ei_chart.png"
)


# =============================================================================
# SECTION 9: WTP FIGURES FOR THESIS
# Figures saved to figures/ — no titles, captions added in LaTeX
# =============================================================================

pct_to_num <- function(x) as.numeric(gsub("%", "", x))

shoe_colors <- c("Leather" = "#0072B2", "Sneaker" = "#E69F00")

# Build working dataframe with shoe type, income, education, WTP columns
wtp_df <- tibble(
  ShoeType  = raw_labels$Q54,
  PricePaid = raw_labels$Q83,
  Income    = raw_labels$Q61,
  Education = raw_labels$Q60,
  WTP_1     = pct_to_num(raw_labels$Q97_1),
  WTP_2     = pct_to_num(raw_labels$Q97_2),
  WTP_3     = pct_to_num(raw_labels$Q97_3),
  WTP_4     = pct_to_num(raw_labels$Q97_4),
  WTP_5     = pct_to_num(raw_labels$Q97_5)
) %>%
  mutate(
    WTP_mean = rowMeans(select(., WTP_1:WTP_5), na.rm = TRUE),
    ShoeType = case_when(
      ShoeType == "Leather shoes or boots"  ~ "Leather",
      ShoeType == "Sneakers / sports shoes" ~ "Sneaker",
      TRUE ~ NA_character_
    ),
    Income = factor(Income, levels = c(
      "Less than €10,000", "€10,000 – €20,000",
      "€20,000 – €40,000", "€40,000 – €60,000", "More than €60,000"
    )),
    EduGroup = case_when(
      Education %in% c("Primary school", "Secondary school") ~ "Secondary or lower",
      Education == "Vocational/technical training"            ~ "Vocational",
      Education == "Bachelor's degree"                        ~ "Bachelor's",
      Education %in% c("Master's degree", "Doctoral degree (PhD)") ~ "Postgraduate",
      TRUE ~ NA_character_
    ),
    EduGroup = factor(EduGroup,
                      levels = c("Secondary or lower", "Vocational",
                                 "Bachelor's", "Postgraduate"))
  ) %>%
  filter(!is.na(ShoeType))

thesis_theme <- theme_classic(base_size = 12) +
  theme(
    axis.text.x     = element_text(angle = 20, hjust = 1, size = 11, face = "bold", color = "black"),
    axis.text.y     = element_text(size = 11, face = "bold", color = "black"),
    axis.title      = element_text(size = 12, face = "bold", color = "black"),
    legend.position = "bottom",
    legend.title    = element_blank(),
    plot.background = element_rect(fill = "white", color = NA)
  )

if (!dir.exists("figures")) dir.create("figures")

# Figure 1 — WTP % distribution by income bracket, split by shoe type
fig1 <- wtp_df %>%
  filter(!is.na(Income), !is.na(WTP_mean)) %>%
  ggplot(aes(x = Income, y = WTP_mean, fill = ShoeType)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.6) +
  scale_fill_manual(values = shoe_colors,
                    labels = c("Leather" = "Leather shoes", "Sneaker" = "Sneakers")) +
  scale_y_continuous(limits = c(10, NA), expand = expansion(mult = c(0, 0.05)),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Annual income bracket", y = "WTP (% of shoe price)") +
  thesis_theme
ggsave("figures/wtp_by_income.png", fig1, width = 7, height = 4.5, dpi = 300)
cat("Saved: figures/wtp_by_income.png\n")

# Figure 2 — WTP % distribution by education level, split by shoe type
edu_order_keywords <- c("Secondary", "Vocational", "Bachelor", "Master", "Doctor")

fig2 <- wtp_df %>%
  filter(!is.na(Education), !is.na(WTP_mean)) %>%
  filter(!grepl("Primary", Education, ignore.case = TRUE)) %>%
  mutate(
    edu_rank  = sapply(Education, function(x) {
      idx <- which(sapply(edu_order_keywords, function(k) grepl(k, x, ignore.case = TRUE)))
      if (length(idx)) idx[1] else NA_integer_
    }),
    Education = reorder(Education, edu_rank)
  ) %>%
  ggplot(aes(x = Education, y = WTP_mean, fill = ShoeType)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.6) +
  scale_fill_manual(values = shoe_colors,
                    labels = c("Leather" = "Leather shoes", "Sneaker" = "Sneakers")) +
  scale_y_continuous(limits = c(10, NA), expand = expansion(mult = c(0, 0.05)),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Education level", y = "WTP (% of shoe price)") +
  thesis_theme
ggsave("figures/wtp_by_education.png", fig2, width = 7, height = 4.5, dpi = 300)
cat("Saved: figures/wtp_by_education.png\n")

# Figure 3 — Shoe price anchor distribution, split by shoe type
price_levels <- c("Less than €50", "€50 – €99", "€100 – €149", "€150 or more")
fig3 <- wtp_df %>%
  filter(!is.na(PricePaid)) %>%
  mutate(PricePaid = factor(PricePaid, levels = price_levels)) %>%
  count(ShoeType, PricePaid) %>%
  group_by(ShoeType) %>%
  mutate(Pct = round(n / sum(n) * 100, 1)) %>%
  ungroup() %>%
  ggplot(aes(x = PricePaid, y = Pct, fill = ShoeType)) +
  geom_col(position = position_dodge(0.7), width = 0.6) +
  geom_text(aes(label = paste0(Pct, "%")),
            position = position_dodge(0.7), vjust = -0.4, size = 3) +
  scale_fill_manual(values = shoe_colors) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18)),
                     labels = function(x) paste0(x, "%")) +
  labs(x = "Shoe purchase price bracket", y = "Percentage of respondents (%)") +
  thesis_theme
ggsave("figures/shoe_price_anchor.png", fig3, width = 7, height = 5, dpi = 300)
cat("Saved: figures/shoe_price_anchor.png\n")

cat("\nWTP figures saved to: figures/\n")


# =============================================================================
# SECTION 10: PSM THRESHOLD CORRELATION & KRUSKAL-WALLIS ANALYSIS
# =============================================================================
# Per-respondent PSM threshold proxies (from raw bracket responses):
#   PMC ≈ "too cheap" price       (_1 column)
#   PME ≈ "too expensive" price   (_4 column)
#   IDP ≈ mean("cheap", "expensive")        = (_2 + _3) / 2
#   OPP ≈ mean("too cheap", "too expensive") = (_1 + _4) / 2
#
# Repair strategies:
#   R1 = Functional Restoration   (Leather: Q93, Sneaker: Q90)
#   R2 = Structural Maintenance   (Leather: Q92, Sneaker: Q95)
#   R3 = Aesthetic Intervention   (Leather: Q91, Sneaker: Q94)
# =============================================================================

# Price bracket → numeric midpoint (same mapping as Vanwestendorpfile.R)
range_to_mid_s10 <- function(x) {
  dplyr::case_when(
    x == "€0–9"        ~ 5,
    x == "€10–19"      ~ 15,
    x == "€20–29"      ~ 25,
    x == "€30–39"      ~ 35,
    x == "€40–49"      ~ 45,
    x == "€50–59"      ~ 55,
    x == "€60 or more"      ~ 65,
    TRUE                         ~ NA_real_
  )
}

repair_labels <- c(
  "Functional Restoration",
  "Structural Maintenance",
  "Aesthetic Intervention"
)

thresholds <- c("PMC", "IDP", "OPP", "PME")

# Build per-respondent threshold dataframe
psm_indiv <- tibble(
  ShoeType = raw_labels$Q54,

  # Leather R1 (Q93)
  L1_PMC = range_to_mid_s10(raw_labels$Q93_1),
  L1_PME = range_to_mid_s10(raw_labels$Q93_4),
  L1_IDP = (range_to_mid_s10(raw_labels$Q93_2) + range_to_mid_s10(raw_labels$Q93_3)) / 2,
  L1_OPP = (range_to_mid_s10(raw_labels$Q93_1) + range_to_mid_s10(raw_labels$Q93_4)) / 2,

  # Leather R2 (Q92)
  L2_PMC = range_to_mid_s10(raw_labels$Q92_1),
  L2_PME = range_to_mid_s10(raw_labels$Q92_4),
  L2_IDP = (range_to_mid_s10(raw_labels$Q92_2) + range_to_mid_s10(raw_labels$Q92_3)) / 2,
  L2_OPP = (range_to_mid_s10(raw_labels$Q92_1) + range_to_mid_s10(raw_labels$Q92_4)) / 2,

  # Leather R3 (Q91)
  L3_PMC = range_to_mid_s10(raw_labels$Q91_1),
  L3_PME = range_to_mid_s10(raw_labels$Q91_4),
  L3_IDP = (range_to_mid_s10(raw_labels$Q91_2) + range_to_mid_s10(raw_labels$Q91_3)) / 2,
  L3_OPP = (range_to_mid_s10(raw_labels$Q91_1) + range_to_mid_s10(raw_labels$Q91_4)) / 2,

  # Sneaker R1 (Q90)
  S1_PMC = range_to_mid_s10(raw_labels$Q90_1),
  S1_PME = range_to_mid_s10(raw_labels$Q90_4),
  S1_IDP = (range_to_mid_s10(raw_labels$Q90_2) + range_to_mid_s10(raw_labels$Q90_3)) / 2,
  S1_OPP = (range_to_mid_s10(raw_labels$Q90_1) + range_to_mid_s10(raw_labels$Q90_4)) / 2,

  # Sneaker R2 (Q95)
  S2_PMC = range_to_mid_s10(raw_labels$Q95_1),
  S2_PME = range_to_mid_s10(raw_labels$Q95_4),
  S2_IDP = (range_to_mid_s10(raw_labels$Q95_2) + range_to_mid_s10(raw_labels$Q95_3)) / 2,
  S2_OPP = (range_to_mid_s10(raw_labels$Q95_1) + range_to_mid_s10(raw_labels$Q95_4)) / 2,

  # Sneaker R3 (Q94)
  S3_PMC = range_to_mid_s10(raw_labels$Q94_1),
  S3_PME = range_to_mid_s10(raw_labels$Q94_4),
  S3_IDP = (range_to_mid_s10(raw_labels$Q94_2) + range_to_mid_s10(raw_labels$Q94_3)) / 2,
  S3_OPP = (range_to_mid_s10(raw_labels$Q94_1) + range_to_mid_s10(raw_labels$Q94_4)) / 2
)

psm_leather <- psm_indiv %>% filter(ShoeType == "Leather shoes or boots")
psm_sneaker <- psm_indiv %>% filter(ShoeType == "Sneakers / sports shoes")

# Helper: 3×3 Spearman correlation matrix across the three repair strategies
spearman_3x3 <- function(data, prefix, threshold) {
  cols <- paste0(prefix, 1:3, "_", threshold)
  m    <- cor(data[, cols], method = "spearman", use = "pairwise.complete.obs")
  rownames(m) <- colnames(m) <- repair_labels
  round(m, 3)
}

# Print all correlation matrices
cat("\n====== SPEARMAN CORRELATIONS — LEATHER ======\n")
for (th in thresholds) {
  cat("\n---", th, "---\n")
  print(spearman_3x3(psm_leather, "L", th))
}

cat("\n====== SPEARMAN CORRELATIONS — SNEAKER ======\n")
for (th in thresholds) {
  cat("\n---", th, "---\n")
  print(spearman_3x3(psm_sneaker, "S", th))
}

# Heatmap: 4 facets (one per threshold), colourblind-safe diverging scale
plot_corr_heatmap <- function(data, prefix, filename) {
  hm_data <- purrr::map_dfr(thresholds, function(th) {
    m <- spearman_3x3(data, prefix, th)
    expand.grid(Row = repair_labels, Col = repair_labels,
                stringsAsFactors = FALSE) %>%
      as_tibble() %>%
      mutate(
        rho       = as.vector(m),
        label     = sprintf("%.2f", rho),
        Threshold = th
      )
  }) %>%
    mutate(Threshold = factor(Threshold, levels = thresholds))

  p <- ggplot(hm_data, aes(x = Col, y = Row, fill = rho)) +
    geom_tile(color = "white", linewidth = 0.8) +
    geom_text(aes(label = label), fontface = "bold",
              color = ifelse(abs(hm_data$rho) > 0.6, "white", "black"),
              size = 3.8) +
    facet_wrap(~ Threshold, nrow = 2) +
    scale_fill_gradient(
      low    = "white",
      high   = "#0072B2",
      limits = c(-1, 1),
      name   = "Spearman ρ"
    ) +
    scale_x_discrete(labels = function(x) stringr::str_wrap(x, 14)) +
    scale_y_discrete(labels = function(x) stringr::str_wrap(x, 14)) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      strip.text      = element_text(face = "bold", size = 11),
      axis.text       = element_text(face = "bold", color = "black", size = 9),
      axis.text.x     = element_text(angle = 25, hjust = 1),
      panel.grid      = element_blank(),
      legend.position = "right",
      plot.background = element_rect(fill = "white", color = NA)
    )

  ggsave(filename, p, width = 9, height = 7, dpi = 300)
  cat("Saved:", filename, "\n")
  print(p)
}

plot_corr_heatmap(psm_leather, "L", "figures/corr_leather.png")
plot_corr_heatmap(psm_sneaker, "S", "figures/corr_sneaker.png")

# Kruskal-Wallis: do thresholds differ across repair strategy types?
cat("\n====== KRUSKAL-WALLIS TESTS ======\n")
cat("H0: threshold values are identically distributed across the 3 repair strategies\n")
cat("* = p < .05\n\n")

run_kruskal <- function(data, prefix, shoe_label) {
  cat("---", shoe_label, "---\n")
  for (th in thresholds) {
    cols      <- paste0(prefix, 1:3, "_", th)
    long_data <- data %>%
      select(all_of(cols)) %>%
      pivot_longer(everything(), names_to = "Repair", values_to = "Price") %>%
      filter(!is.na(Price)) %>%
      mutate(Repair = factor(Repair,
               labels = c("Functional", "Structural", "Aesthetic")))
    kw <- kruskal.test(Price ~ Repair, data = long_data)
    cat(sprintf("  %-4s  χ²(2) = %6.3f,  p = %.4f%s\n",
                th, kw$statistic, kw$p.value,
                ifelse(kw$p.value < 0.05, " *", "")))
  }
  cat("\n")
}

run_kruskal(psm_leather, "L", "Leather shoes")
run_kruskal(psm_sneaker, "S", "Sneakers")


# =============================================================================
# SECTION 11: SUBGROUP CROSSTABS — SHOE TYPE × INCOME & EDUCATION
# =============================================================================
# Saves two Excel files to Data/plotsexcels/:
#   crosstab_shoe_education.xlsx  — shoe type × education (n + % within shoe type)
#   crosstab_shoe_income.xlsx     — shoe type × income    (n + % within shoe type)
# =============================================================================

# Add shoe type to df (raw_labels is already row-matched to df)
crosstab_df <- df %>%
  mutate(
    Shoe_type = case_when(
      raw_labels$Q54 == "Leather shoes or boots"  ~ "Leather",
      raw_labels$Q54 == "Sneakers / sports shoes" ~ "Sneaker",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Shoe_type))

# Table 1: Shoe type × Education
tbl_education <- crosstab_df %>%
  filter(!is.na(Education)) %>%
  count(Shoe_type, Education_level = Education) %>%
  tidyr::complete(Shoe_type, Education_level, fill = list(n = 0)) %>%
  group_by(Shoe_type) %>%
  mutate(Pct_within_shoe_type = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  rename(N = n)

cat("\n====== SHOE TYPE × EDUCATION ======\n")
print(tbl_education, n = Inf)

# Table 2: Shoe type × Income
tbl_income <- crosstab_df %>%
  filter(!is.na(Income)) %>%
  count(Shoe_type, Income_bracket = Income) %>%
  tidyr::complete(Shoe_type, Income_bracket, fill = list(n = 0)) %>%
  group_by(Shoe_type) %>%
  mutate(Pct_within_shoe_type = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  rename(N = n)

cat("\n====== SHOE TYPE × INCOME ======\n")
print(tbl_income, n = Inf)

# Save to Excel
if (!dir.exists("Data/plotsexcels")) dir.create("Data/plotsexcels", recursive = TRUE)
writexl::write_xlsx(tbl_education, "Data/plotsexcels/crosstab_shoe_education.xlsx")
writexl::write_xlsx(tbl_income,    "Data/plotsexcels/crosstab_shoe_income.xlsx")
cat("\nSaved: Data/plotsexcels/crosstab_shoe_education.xlsx\n")
cat("Saved: Data/plotsexcels/crosstab_shoe_income.xlsx\n")


# =============================================================================
# END OF SCRIPT
# =============================================================================
