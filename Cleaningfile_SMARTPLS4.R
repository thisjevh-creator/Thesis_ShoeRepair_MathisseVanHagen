# ============================================================
# Shoe Repair Behavior Survey - SmartPLS Data Preparation
# ============================================================

library(tidyverse)


# ---- 1. Load raw Qualtrics CSV (data_values for numeric responses) ----
# Qualtrics exports 3 header rows: row 1 = variable codes, rows 2-3 = metadata
# header=TRUE keeps row 1 as column names; we then drop rows 2-3 from the data

raw_data <- read.csv(
  "Data/Data_values/Shoe Repair Behavior_April 17, 2026_14.35.csv",
  header = TRUE,
  skip = 0,
  na.strings = c("", "NA")
)

raw_data <- raw_data[-c(1, 2), ]
rownames(raw_data) <- NULL

cat("Raw data dimensions:", nrow(raw_data), "rows x", ncol(raw_data), "columns\n")


# ---- 2. Remove Qualtrics metadata columns ----

metadata_cols <- c(
  "StartDate", "EndDate", "Status", "IPAddress", "Progress",
  "Duration..in.seconds.", "Finished", "RecordedDate", "ResponseId",
  "RecipientLastName", "RecipientFirstName", "RecipientEmail",
  "ExternalReference", "LocationLatitude", "LocationLongitude",
  "DistributionChannel", "UserLanguage", "Q63"
)

raw_data <- raw_data %>%
  select(-any_of(metadata_cols))

cat("After removing metadata:", nrow(raw_data), "rows x", ncol(raw_data), "columns\n")


# ---- 3. Select and rename columns to construct indicators ----

df <- raw_data %>%
  rename(
    # Attitude (ATT)
    ATT1 = Q3_1,   # Repairing instead of buying new is correct
    ATT2 = Q3_2,   # Repairing is a smart and worthwhile decision
    ATT3 = Q3_3,   # Repairing gives me satisfaction
    ATT4 = Q3_4,   # I usually don't think about the environment (REVERSE CODED)

    # Subjective Norm (SN)
    SN1  = Q9_1,   # Repairing is normal in my social circle
    SN2  = Q9_2,   # Important people think I should repair my shoes
    SN3  = Q9_3,   # People I value tend to repair/reuse their products
    SN4  = Q9_4,   # Friends and family would approve if I repaired my shoes

    # Perceived Behavioral Control (PBC)
    PBC1 = Q11_1,  # I know how to evaluate whether a repair will be successful
    PBC2 = Q11_2,  # I have a clear idea of how much shoe repair costs
    PBC3 = Q11_3,  # Repair would be affordable for me
    PBC4 = Q11_4,  # I am familiar with how repair services work

    # Intention (INT)
    INT1 = Q50_1,  # I intend to choose repair over replacement whenever possible
    INT2 = Q50_2,  # I will try to repair my shoes even if it takes effort
    INT3 = Q50_3,  # I will make repairing my default choice
    INT4 = Q50_4,  # I intend to repair instead of buying new ones

    # Repair Behavior (BEH)
    BEH1 = Q54_1,  # I repaired a pair of shoes
    BEH2 = Q54_2,  # I fixed minor issues myself (gluing, stitching)
    BEH3 = Q54_3,  # I replaced major shoe parts (soles or heels)
    BEH4 = Q54_4,  # I took my shoes to a professional repair service

    # Perceived Product Care Value (PCV)
    PCV1 = Q47_1,  # Maintaining my items adds value to their lifespan
    PCV2 = Q47_2,  # Product care is a meaningful use of my time
    PCV3 = Q47_3,  # Taking good care of my products is important to me

    # Service Accessibility (SA)
    SA1  = Q21_1,  # I don't know any reliable shoe repair places near me (REVERSE CODED)
    SA2  = Q21_2,  # Getting shoes repaired feels complicated and time-consuming (REVERSE CODED)
    SA3  = Q21_3,  # It would be easier if the store offered repair on-site

    # Economic Incentive (EI)
    EI1  = Q18_1,  # More likely to repair if cost covered by voucher/discount
    EI2  = Q18_2,  # Main reason people don't repair is cost feels too high (REVERSE CODED)
    EI3  = Q18_3,  # Paying for repairs feels like paying twice (REVERSE CODED)

    # Demographics (not used in SmartPLS path model)
    Age       = Q58,
    Gender    = Q59,
    Education = Q60,
    Income    = Q61
  ) %>%
  select(
    ATT1, ATT2, ATT3, ATT4,
    SN1, SN2, SN3, SN4,
    PBC1, PBC2, PBC3, PBC4,
    INT1, INT2, INT3, INT4,
    BEH1, BEH2, BEH3, BEH4,
    PCV1, PCV2, PCV3,
    SA1, SA2, SA3,
    EI1, EI2, EI3,
    Age, Gender, Education, Income
  )

cat("Selected columns:", ncol(df), "\n")


# ---- 4. Convert indicators to numeric ----

indicator_cols <- c(
  "ATT1","ATT2","ATT3","ATT4",
  "SN1","SN2","SN3","SN4",
  "PBC1","PBC2","PBC3","PBC4",
  "INT1","INT2","INT3","INT4",
  "BEH1","BEH2","BEH3","BEH4",
  "PCV1","PCV2","PCV3",
  "SA1","SA2","SA3",
  "EI1","EI2","EI3"
)

df[indicator_cols] <- lapply(df[indicator_cols], as.numeric)


# ---- 5. Reverse code ATT4 (5-point scale: 6 - original) ----

df <- df %>%
  mutate(ATT4 = 6 - ATT4)

cat("ATT4 range after reverse coding:", min(df$ATT4, na.rm = TRUE), "to", max(df$ATT4, na.rm = TRUE), "\n")


# ---- 6. Rescale BEH (Qualtrics exported 45-49 instead of 1-5) ----

df <- df %>%
  mutate(
    across(c(BEH1, BEH2, BEH3, BEH4), ~ . - 44),
    across(c(SA1, SA2, EI2, EI3), ~ 6 - .)
  )

cat("BEH1 range:", min(df$BEH1, na.rm = TRUE), "to", max(df$BEH1, na.rm = TRUE), "\n")

# Save before imputation for comparison
write.csv(df, "Data/SmartPLS_ready_1.csv", row.names = FALSE)
cat("Saved: Data/SmartPLS_ready_1.csv\n")


# ---- 7. Handle missing values ----

missing_per_row <- rowSums(is.na(df[indicator_cols]))

cat("Missing values distribution:\n")
print(table(missing_per_row))
cat("Total respondents before cleaning:", nrow(df), "\n")

threshold <- round(length(indicator_cols) * 0.50)
df <- df[missing_per_row <= threshold, ]
cat("Respondents removed:", sum(missing_per_row > threshold), "\n")
cat("Respondents remaining:", nrow(df), "\n")

df[indicator_cols] <- lapply(df[indicator_cols], function(x) {
  x[is.na(x)] <- round(mean(x, na.rm = TRUE), 1)
  return(x)
})

cat("Remaining missing after imputation:", sum(is.na(df[indicator_cols])), "\n")


# ---- 8. Descriptive statistics ----

df %>%
  select(all_of(indicator_cols)) %>%
  summary() %>%
  print()


# ---- 9. Export for SmartPLS 4 ----

write.csv(df, "Data/SmartPLS_ready_2.csv", row.names = FALSE)
cat("Saved: Data/SmartPLS_ready_2.csv\n")
