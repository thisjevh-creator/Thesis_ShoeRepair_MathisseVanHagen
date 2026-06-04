# =============================================================================
# VAN WESTENDORP PRICE SENSITIVITY ANALYSIS — SHOE REPAIR SURVEY
# =============================================================================
# STRUCTURE:
#   PART 0 — Load data + completeness check
#   PART 1 — General: shoe price paid + WTP percentage (both groups)
#   PART 2 — Split into leather vs sneaker
#   PART 3 — LEATHER: VW analysis per repair type (3 repairs)
#   PART 4 — SNEAKER: VW analysis per repair type (3 repairs)
#   PART 5 — Summary table + export
#
# COLUMN MAPPING (actual Qualtrics export names):
#   Shoe type:      Q54        Shoe price paid: Q83    WTP %: Q97_1 to Q97_5
#   Leather R1:     Q93_1-4    Intent: Q80_1-2
#   Leather R2:     Q92_1-4    Intent: Q79_1-2
#   Leather R3:     Q91_1-4    Intent: Q41_1-2
#   Sneaker R1:     Q90_1-4    Intent: Q78_1-2
#   Sneaker R2:     Q95_1-4    Intent: Q82_1-2
#   Sneaker R3:     Q94_1-4    Intent: Q81_1-2
# =============================================================================

packages <- c("tidyverse", "writexl")
installed <- packages %in% rownames(installed.packages())
if (any(!installed)) install.packages(packages[!installed])

library(tidyverse)
library(writexl)


# =============================================================================
# PART 0A — LOAD DATA
# =============================================================================
# Use professor's cleaned Excel to determine which 184 respondents to keep,
# then pull survey labels/values from the original raw CSVs for those same rows.

library(readxl)

prof_df <- read_excel("Data/Owaisdatafileexcel.xlsx")

raw_l <- read.csv(
  "Data/Data_labels/Shoe Repair Behavior_April 17, 2026_14.35.csv",
  header = TRUE, na.strings = c("", "NA")
)
raw_l <- raw_l[-c(1, 2), ]
rownames(raw_l) <- NULL

raw_v <- read.csv(
  "Data/Data_values/Shoe Repair Behavior_April 17, 2026_14.35.csv",
  header = TRUE, na.strings = c("", "NA")
)
raw_v <- raw_v[-c(1, 2), ]
rownames(raw_v) <- NULL

# Match Excel rows to raw CSV rows via RecordedDate.
# The Excel stores UTC; the raw CSV stores UTC+7 (rows 1-149) or UTC+8 (rows 150+).
t_prof <- as.numeric(trunc(as.POSIXct(prof_df$Date, tz = "UTC")))
t_raw  <- as.numeric(as.POSIXct(raw_l$RecordedDate,
                                 format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))
row_map <- sapply(t_prof, function(t) {
  for (offset in c(7L * 3600L, 8L * 3600L)) {
    diffs <- abs(t_raw - (t + offset))
    if (min(diffs, na.rm = TRUE) <= 1L) return(which.min(diffs))
  }
  NA_integer_
})

raw_l <- raw_l[row_map, ]
raw_v <- raw_v[row_map, ]
rownames(raw_l) <- NULL; rownames(raw_v) <- NULL

cat("Total respondents after cleaning:", nrow(raw_l), "\n")


# =============================================================================
# PART 0B — BUILD WORKING DATAFRAME
# =============================================================================

# Price midpoint converter (text ranges → numeric midpoints)
range_to_mid <- function(x) {
  case_when(
    x == "€0–9"        ~ 5,
    x == "€10–19"      ~ 15,
    x == "€20–29"      ~ 25,
    x == "€30–39"      ~ 35,
    x == "€40–49"      ~ 45,
    x == "€50–59"      ~ 55,
    x == "€60 or more" ~ 65,
    TRUE               ~ NA_real_
  )
}

# WTP percentage converter (e.g. "20%" → 20)
pct_to_num <- function(x) as.numeric(gsub("%", "", x))

df <- tibble(
  ShoeType     = raw_l$Q54,
  ShoePricePaid = raw_l$Q83,

  # WTP percentage (Q97: acceptable % of shoe price for repair)
  Pct_0to60    = pct_to_num(raw_l$Q97_1),
  Pct_60to100  = pct_to_num(raw_l$Q97_2),
  Pct_100to150 = pct_to_num(raw_l$Q97_3),
  Pct_150to200 = pct_to_num(raw_l$Q97_4),
  Pct_200plus  = pct_to_num(raw_l$Q97_5),

  # Leather Repair 1 (Q93) + intent (Q80)
  L1_toocheap     = range_to_mid(raw_l$Q93_1),
  L1_cheap        = range_to_mid(raw_l$Q93_2),
  L1_expensive    = range_to_mid(raw_l$Q93_3),
  L1_tooexpensive = range_to_mid(raw_l$Q93_4),
  L1_intent_cheap = as.numeric(raw_v$Q80_1),
  L1_intent_exp   = as.numeric(raw_v$Q80_2),

  # Leather Repair 2 (Q92) + intent (Q79)
  L2_toocheap     = range_to_mid(raw_l$Q92_1),
  L2_cheap        = range_to_mid(raw_l$Q92_2),
  L2_expensive    = range_to_mid(raw_l$Q92_3),
  L2_tooexpensive = range_to_mid(raw_l$Q92_4),
  L2_intent_cheap = as.numeric(raw_v$Q79_1),
  L2_intent_exp   = as.numeric(raw_v$Q79_2),

  # Leather Repair 3 (Q91) + intent (Q41)
  L3_toocheap     = range_to_mid(raw_l$Q91_1),
  L3_cheap        = range_to_mid(raw_l$Q91_2),
  L3_expensive    = range_to_mid(raw_l$Q91_3),
  L3_tooexpensive = range_to_mid(raw_l$Q91_4),
  L3_intent_cheap = as.numeric(raw_v$Q41_1),
  L3_intent_exp   = as.numeric(raw_v$Q41_2),

  # Sneaker Repair 1 (Q90) + intent (Q78)
  S1_toocheap     = range_to_mid(raw_l$Q90_1),
  S1_cheap        = range_to_mid(raw_l$Q90_2),
  S1_expensive    = range_to_mid(raw_l$Q90_3),
  S1_tooexpensive = range_to_mid(raw_l$Q90_4),
  S1_intent_cheap = as.numeric(raw_v$Q78_1),
  S1_intent_exp   = as.numeric(raw_v$Q78_2),

  # Sneaker Repair 2 (Q95) + intent (Q82)
  S2_toocheap     = range_to_mid(raw_l$Q95_1),
  S2_cheap        = range_to_mid(raw_l$Q95_2),
  S2_expensive    = range_to_mid(raw_l$Q95_3),
  S2_tooexpensive = range_to_mid(raw_l$Q95_4),
  S2_intent_cheap = as.numeric(raw_v$Q82_1),
  S2_intent_exp   = as.numeric(raw_v$Q82_2),

  # Sneaker Repair 3 (Q94) + intent (Q81)
  S3_toocheap     = range_to_mid(raw_l$Q94_1),
  S3_cheap        = range_to_mid(raw_l$Q94_2),
  S3_expensive    = range_to_mid(raw_l$Q94_3),
  S3_tooexpensive = range_to_mid(raw_l$Q94_4),
  S3_intent_cheap = as.numeric(raw_v$Q81_1),
  S3_intent_exp   = as.numeric(raw_v$Q81_2)
)


# =============================================================================
# PART 0C — COMPLETENESS CHECK
# =============================================================================

cat("\n========== COMPLETENESS CHECK ==========\n")
cat("Total respondents:", nrow(df), "\n\n")

cat("Shoe type split:\n")
print(table(df$ShoeType, useNA = "always"))

df_leather <- df %>% filter(ShoeType == "Leather shoes or boots")
df_sneaker <- df %>% filter(ShoeType == "Sneakers / sports shoes")

cat("\nLeather respondents:", nrow(df_leather), "\n")
cat("  Repair 1 complete:", sum(complete.cases(df_leather[, c("L1_toocheap","L1_cheap","L1_expensive","L1_tooexpensive")])), "\n")
cat("  Repair 2 complete:", sum(complete.cases(df_leather[, c("L2_toocheap","L2_cheap","L2_expensive","L2_tooexpensive")])), "\n")
cat("  Repair 3 complete:", sum(complete.cases(df_leather[, c("L3_toocheap","L3_cheap","L3_expensive","L3_tooexpensive")])), "\n")

cat("\nSneaker respondents:", nrow(df_sneaker), "\n")
cat("  Repair 1 complete:", sum(complete.cases(df_sneaker[, c("S1_toocheap","S1_cheap","S1_expensive","S1_tooexpensive")])), "\n")
cat("  Repair 2 complete:", sum(complete.cases(df_sneaker[, c("S2_toocheap","S2_cheap","S2_expensive","S2_tooexpensive")])), "\n")
cat("  Repair 3 complete:", sum(complete.cases(df_sneaker[, c("S3_toocheap","S3_cheap","S3_expensive","S3_tooexpensive")])), "\n")


# =============================================================================
# PART 1 — GENERAL: SHOE PRICE PAID + WTP PERCENTAGE (both groups)
# =============================================================================

cat("\n\n========== SHOE PRICE PAID ==========\n")
price_tbl <- df %>%
  filter(!is.na(ShoePricePaid)) %>%
  count(ShoeType, ShoePricePaid) %>%
  group_by(ShoeType) %>%
  mutate(Pct = round(n / sum(n) * 100, 1))
print(price_tbl, n = Inf)

cat("\n========== WTP PERCENTAGE BY SHOE PRICE RANGE ==========\n")
wtp_ranges <- c("€0–60","€60–100","€100–150","€150–200","€200+")
wtp_summary <- df %>%
  filter(!is.na(ShoeType)) %>%
  group_by(ShoeType) %>%
  summarise(
    `€0–60`    = round(mean(Pct_0to60,    na.rm=TRUE), 1),
    `€60–100`  = round(mean(Pct_60to100,  na.rm=TRUE), 1),
    `€100–150` = round(mean(Pct_100to150, na.rm=TRUE), 1),
    `€150–200` = round(mean(Pct_150to200, na.rm=TRUE), 1),
    `€200+`    = round(mean(Pct_200plus,  na.rm=TRUE), 1)
  )
print(wtp_summary)

# WTP boxplot
wtp_plot <- df %>%
  filter(!is.na(ShoeType)) %>%
  pivot_longer(cols = starts_with("Pct_"), names_to = "Range", values_to = "Pct") %>%
  mutate(Range = case_when(
    Range == "Pct_0to60"    ~ "€0–60",
    Range == "Pct_60to100"  ~ "€60–100",
    Range == "Pct_100to150" ~ "€100–150",
    Range == "Pct_150to200" ~ "€150–200",
    Range == "Pct_200plus"  ~ "€200+",
    TRUE ~ Range
  )) %>%
  mutate(Range = factor(Range, levels = wtp_ranges)) %>%
  filter(!is.na(Pct)) %>%
  ggplot(aes(x = Range, y = Pct, fill = ShoeType)) +
  geom_boxplot(position = position_dodge(0.8), width = 0.6) +
  scale_fill_manual(
    values = c("Leather shoes or boots" = "#0072B2", "Sneakers / sports shoes" = "#E69F00"),
    labels = c("Leather shoes or boots" = "Leather shoes", "Sneakers / sports shoes" = "Sneakers")
  ) +
  labs(x = "Original shoe price range", y = "Acceptable repair cost (%)", fill = NULL) +
  theme_classic(base_size = 12) +
  theme(
    axis.text   = element_text(face = "bold", color = "black", size = 11),
    axis.title  = element_text(face = "bold", color = "black", size = 12),
    axis.text.x = element_text(face = "bold", color = "black", size = 11, angle = 20, hjust = 1),
    legend.position = "bottom"
  ) +
  scale_y_continuous(limits = c(10, NA), expand = expansion(mult = c(0, 0.05)),
                     labels = function(x) paste0(x, "%"))
ggsave("Data/vw_wtp_percentage.png", wtp_plot, width=7, height=4.5, dpi=300)
cat("Saved: Data/vw_wtp_percentage.png\n")


# =============================================================================
# PART 2 — PSM HELPER FUNCTIONS
# =============================================================================

find_intersection <- function(y1, y2, price_seq) {
  diff_vec <- y1 - y2
  for (i in seq_len(length(diff_vec) - 1)) {
    if (!is.na(diff_vec[i]) && !is.na(diff_vec[i+1]) && diff_vec[i] * diff_vec[i+1] <= 0) {
      slope <- diff_vec[i+1] - diff_vec[i]
      if (slope == 0) return(price_seq[i])
      return(round(price_seq[i] - diff_vec[i] / slope, 1))
    }
  }
  return(NA)
}

psm_run <- function(too_cheap, cheap, expensive, too_expensive,
                    intent_cheap = NULL, intent_exp = NULL,
                    price_seq = seq(0, 75, by = 0.5)) {
  pct_tc <- sapply(price_seq, function(p) mean(too_cheap     >= p, na.rm=TRUE) * 100)
  pct_c  <- sapply(price_seq, function(p) mean(cheap         >= p, na.rm=TRUE) * 100)
  pct_e  <- sapply(price_seq, function(p) mean(expensive     <= p, na.rm=TRUE) * 100)
  pct_te <- sapply(price_seq, function(p) mean(too_expensive <= p, na.rm=TRUE) * 100)

  # Newton-Miller-Smith purchase probability curve
  # P(buy at p) = P(not too cheap) x P(not too expensive) x intent_scale
  # intent_scale interpolates between mean intent at cheap and expensive price
  prob_curve <- NULL
  prob_peak  <- NA
  if (!is.null(intent_cheap) && !is.null(intent_exp)) {
    max_scale      <- 5  # intent questions are 1–5
    mean_ic        <- mean(intent_cheap, na.rm = TRUE) / max_scale
    mean_ie        <- mean(intent_exp,   na.rm = TRUE) / max_scale
    idp_val        <- find_intersection(pct_c, pct_e, price_seq)
    p_range        <- range(price_seq)
    intent_scale   <- sapply(price_seq, function(p) {
      w <- if (!is.na(idp_val) && idp_val > p_range[1]) {
        min(max((p - p_range[1]) / (idp_val - p_range[1]), 0), 1)
      } else 0.5
      mean_ic * (1 - w) + mean_ie * w
    })
    prob_curve <- (1 - pct_tc/100) * (1 - pct_te/100) * intent_scale * 100
    prob_peak  <- round(price_seq[which.max(prob_curve)], 1)
  }

  list(
    price_seq  = price_seq,
    pct_tc = pct_tc, pct_c = pct_c, pct_e = pct_e, pct_te = pct_te,
    prob_curve = prob_curve, prob_peak = prob_peak,
    n   = sum(!is.na(too_cheap)),
    PMC = find_intersection(pct_tc, pct_e,  price_seq),
    OPP = find_intersection(pct_tc, pct_te, price_seq),
    IDP = find_intersection(pct_c,  pct_e,  price_seq),
    PME = find_intersection(pct_c,  pct_te, price_seq)
  )
}

psm_plot <- function(psm, title, filename) {
  df_plot <- tibble(
    Price = rep(psm$price_seq, 4),
    Pct   = c(psm$pct_tc, psm$pct_c, psm$pct_e, psm$pct_te),
    Curve = rep(c("Too cheap","Cheap / Bargain","Getting expensive","Too expensive"),
                each = length(psm$price_seq))
  ) %>%
    mutate(Curve = factor(Curve, levels=c("Too cheap","Cheap / Bargain",
                                          "Getting expensive","Too expensive")))

  p <- ggplot(df_plot, aes(x=Price, y=Pct, color=Curve)) +
    annotate("rect", xmin=psm$PMC, xmax=psm$PME, ymin=0, ymax=100,
             fill="#B2EAE4", alpha=0.15) +
    geom_line(linewidth=1.2) +
    geom_vline(xintercept=psm$PMC, linetype="dashed", color="#0072B2", linewidth=0.9) +
    geom_vline(xintercept=psm$OPP, linetype="dashed", color="#333333", linewidth=0.9) +
    geom_vline(xintercept=psm$IDP, linetype="dotted", color="#333333", linewidth=0.9) +
    geom_vline(xintercept=psm$PME, linetype="dashed", color="#D55E00", linewidth=0.9) +
    annotate("label", x=psm$PMC, y=78,
             label=paste0("PMC\n(lower bound)\n€", psm$PMC),
             hjust=1.05, size=2.7, color="#0072B2",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    annotate("label", x=psm$OPP, y=93,
             label=paste0("OPP\n(optimal price)\n€", psm$OPP),
             hjust=-0.05, size=2.7, color="#333333",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    annotate("label", x=psm$IDP, y=62,
             label=paste0("IDP\n(indifference)\n€", psm$IDP),
             hjust=-0.05, size=2.7, color="#555555",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    annotate("label", x=psm$PME, y=78,
             label=paste0("PME\n(upper bound)\n€", psm$PME),
             hjust=-0.05, size=2.7, color="#D55E00",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    scale_color_manual(values=c("Too cheap"="#000000","Cheap / Bargain"="#0072B2",
                                "Getting expensive"="#E69F00","Too expensive"="#D55E00")) +
    scale_x_continuous(breaks=c(5,15,25,35,45,55,65),
                       labels=c("€0–9","€10–19","€20–29","€30–39","€40–49","€50–59","€60+"),
                       expand=expansion(mult=c(0.01,0.01))) +
    scale_y_continuous(limits=c(0,100), expand=expansion(mult=c(0,0.02))) +
    labs(
      title    = title,
      subtitle = paste0("Acceptable range: €", psm$PMC, " – €", psm$PME,
                        "   |   OPP: €", psm$OPP, "   |   n = ", psm$n),
      x="Repair price", y="Cumulative % of respondents", color=NULL,
      caption  = paste0(
        "PMC = Point of Marginal Cheapness (lower bound of acceptable range)  |  ",
        "PME = Point of Marginal Expensiveness (upper bound)\n",
        "OPP = Optimal Price Point (equal % find it too cheap vs too expensive)  |  ",
        "IDP = Indifference Price Point (equal % find it cheap vs expensive)\n",
        "Shaded area = acceptable price range (PMC to PME)"
      )
    ) +
    theme_minimal(base_size=12) +
    theme(plot.title=element_text(face="bold", size=13),
          plot.subtitle=element_text(size=9.5, color="grey30"),
          plot.caption=element_text(size=7.5, color="grey50", hjust=0, lineheight=1.4),
          legend.position="bottom", legend.text=element_text(size=10),
          axis.text.x=element_text(angle=30, hjust=1, face="bold", color="black"),
          axis.text.y=element_text(face="bold", color="black"),
          panel.grid.minor=element_blank())

  ggsave(filename, p, width=10, height=6.5, dpi=150)
  cat("Saved:", filename, "\n")
}

prob_plot <- function(psm, title, filename) {
  if (is.null(psm$prob_curve)) { cat("No probability data for:", title, "\n"); return() }

  prob_df <- tibble(Price = psm$price_seq, Probability = psm$prob_curve)

  p <- ggplot(prob_df, aes(x=Price, y=Probability)) +
    annotate("rect", xmin=psm$PMC, xmax=psm$PME, ymin=0, ymax=max(psm$prob_curve)*1.15,
             fill="#B2EAE4", alpha=0.15) +
    geom_area(fill="#9C27B0", alpha=0.15) +
    geom_line(color="#9C27B0", linewidth=1.4) +
    geom_vline(xintercept=psm$prob_peak, linetype="dashed", color="#9C27B0", linewidth=0.9) +
    annotate("label", x=psm$prob_peak, y=max(psm$prob_curve) * 0.85,
             label=paste0("Peak\n€", psm$prob_peak),
             hjust=-0.1, size=3, color="#9C27B0",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    annotate("label", x=psm$PMC, y=max(psm$prob_curve) * 0.5,
             label=paste0("PMC\n€", psm$PMC),
             hjust=1.05, size=2.7, color="#0072B2",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    annotate("label", x=psm$PME, y=max(psm$prob_curve) * 0.5,
             label=paste0("PME\n€", psm$PME),
             hjust=-0.05, size=2.7, color="#D55E00",
             fill="white", label.size=0.3, label.padding=unit(0.3,"lines")) +
    geom_vline(xintercept=psm$PMC, linetype="dashed", color="#0072B2", linewidth=0.8) +
    geom_vline(xintercept=psm$PME, linetype="dashed", color="#D55E00", linewidth=0.8) +
    scale_x_continuous(breaks=c(5,15,25,35,45,55,65),
                       labels=c("€0–9","€10–19","€20–29","€30–39","€40–49","€50–59","€60+"),
                       expand=expansion(mult=c(0.01,0.01))) +
    scale_y_continuous(expand=expansion(mult=c(0,0.15))) +
    labs(
      title    = title,
      subtitle = paste0("Peak purchase probability at: €", psm$prob_peak,
                        "   |   Acceptable range: €", psm$PMC, " – €", psm$PME,
                        "   |   n = ", psm$n),
      x="Repair price", y="Purchase probability (%)",
      caption  = paste0(
        "Purchase probability curve (Newton-Miller-Smith extension):\n",
        "Combines price sensitivity (Van Westendorp) with stated purchase intent ",
        "at the cheap and expensive price points.\n",
        "Shaded area = acceptable price range (PMC to PME). ",
        "Peak = price with highest estimated purchase likelihood."
      )
    ) +
    theme_minimal(base_size=12) +
    theme(plot.title=element_text(face="bold", size=13),
          plot.subtitle=element_text(size=9.5, color="grey30"),
          plot.caption=element_text(size=7.5, color="grey50", hjust=0, lineheight=1.4),
          axis.text.x=element_text(angle=30, hjust=1, face="bold", color="black"),
          axis.text.y=element_text(face="bold", color="black"),
          panel.grid.minor=element_blank())

  ggsave(filename, p, width=10, height=6, dpi=150)
  cat("Saved:", filename, "\n")
}

psm_print <- function(psm, label) {
  cat(sprintf("%-35s | n=%-3d | PMC €%-4s | OPP €%-4s | IDP €%-4s | PME €%-4s\n",
              label, psm$n, psm$PMC, psm$OPP, psm$IDP, psm$PME))
}


# =============================================================================
# PART 3 — LEATHER: VW ANALYSIS PER REPAIR TYPE
# =============================================================================

cat("\n\n========== LEATHER — VW RESULTS ==========\n")

psm_L1 <- psm_run(df_leather$L1_toocheap, df_leather$L1_cheap,
                  df_leather$L1_expensive, df_leather$L1_tooexpensive,
                  df_leather$L1_intent_cheap, df_leather$L1_intent_exp)
psm_L2 <- psm_run(df_leather$L2_toocheap, df_leather$L2_cheap,
                  df_leather$L2_expensive, df_leather$L2_tooexpensive,
                  df_leather$L2_intent_cheap, df_leather$L2_intent_exp)
psm_L3 <- psm_run(df_leather$L3_toocheap, df_leather$L3_cheap,
                  df_leather$L3_expensive, df_leather$L3_tooexpensive,
                  df_leather$L3_intent_cheap, df_leather$L3_intent_exp)

psm_print(psm_L1, "Leather — Repair 1")
psm_print(psm_L2, "Leather — Repair 2")
psm_print(psm_L3, "Leather — Repair 3")

psm_plot(psm_L1, "PSM — Leather Repair 1", "Data/psm_leather_R1.png")
psm_plot(psm_L2, "PSM — Leather Repair 2", "Data/psm_leather_R2.png")
psm_plot(psm_L3, "PSM — Leather Repair 3", "Data/psm_leather_R3.png")

# Purchase intent for leather
cat("\n--- Leather purchase intent (1=very unlikely, 5=very likely) ---\n")
intent_leather <- df_leather %>%
  summarise(
    R1_at_cheap_price = round(mean(L1_intent_cheap, na.rm=TRUE), 2),
    R1_at_exp_price   = round(mean(L1_intent_exp,   na.rm=TRUE), 2),
    R2_at_cheap_price = round(mean(L2_intent_cheap, na.rm=TRUE), 2),
    R2_at_exp_price   = round(mean(L2_intent_exp,   na.rm=TRUE), 2),
    R3_at_cheap_price = round(mean(L3_intent_cheap, na.rm=TRUE), 2),
    R3_at_exp_price   = round(mean(L3_intent_exp,   na.rm=TRUE), 2)
  )
print(intent_leather)


# =============================================================================
# PART 4 — SNEAKER: VW ANALYSIS PER REPAIR TYPE
# =============================================================================

cat("\n\n========== SNEAKER — VW RESULTS ==========\n")

psm_S1 <- psm_run(df_sneaker$S1_toocheap, df_sneaker$S1_cheap,
                  df_sneaker$S1_expensive, df_sneaker$S1_tooexpensive,
                  df_sneaker$S1_intent_cheap, df_sneaker$S1_intent_exp)
psm_S2 <- psm_run(df_sneaker$S2_toocheap, df_sneaker$S2_cheap,
                  df_sneaker$S2_expensive, df_sneaker$S2_tooexpensive,
                  df_sneaker$S2_intent_cheap, df_sneaker$S2_intent_exp)
psm_S3 <- psm_run(df_sneaker$S3_toocheap, df_sneaker$S3_cheap,
                  df_sneaker$S3_expensive, df_sneaker$S3_tooexpensive,
                  df_sneaker$S3_intent_cheap, df_sneaker$S3_intent_exp)

psm_print(psm_S1, "Sneaker — Repair 1")
psm_print(psm_S2, "Sneaker — Repair 2")
psm_print(psm_S3, "Sneaker — Repair 3")

psm_plot(psm_S1, "PSM — Sneaker Repair 1", "Data/psm_sneaker_R1.png")
psm_plot(psm_S2, "PSM — Sneaker Repair 2", "Data/psm_sneaker_R2.png")
psm_plot(psm_S3, "PSM — Sneaker Repair 3", "Data/psm_sneaker_R3.png")

cat("\n--- Sneaker purchase intent (1=very unlikely, 5=very likely) ---\n")
intent_sneaker <- df_sneaker %>%
  summarise(
    R1_at_cheap_price = round(mean(S1_intent_cheap, na.rm=TRUE), 2),
    R1_at_exp_price   = round(mean(S1_intent_exp,   na.rm=TRUE), 2),
    R2_at_cheap_price = round(mean(S2_intent_cheap, na.rm=TRUE), 2),
    R2_at_exp_price   = round(mean(S2_intent_exp,   na.rm=TRUE), 2),
    R3_at_cheap_price = round(mean(S3_intent_cheap, na.rm=TRUE), 2),
    R3_at_exp_price   = round(mean(S3_intent_exp,   na.rm=TRUE), 2)
  )
print(intent_sneaker)


# =============================================================================
# PART 5 — SUMMARY TABLE + EXPORT
# =============================================================================

summary_table <- tibble(
  Group      = c(rep("Leather", 3), rep("Sneaker", 3)),
  Repair     = rep(c("Repair 1","Repair 2","Repair 3"), 2),
  n          = c(psm_L1$n, psm_L2$n, psm_L3$n, psm_S1$n, psm_S2$n, psm_S3$n),
  PMC        = c(psm_L1$PMC, psm_L2$PMC, psm_L3$PMC, psm_S1$PMC, psm_S2$PMC, psm_S3$PMC),
  OPP        = c(psm_L1$OPP, psm_L2$OPP, psm_L3$OPP, psm_S1$OPP, psm_S2$OPP, psm_S3$OPP),
  IDP        = c(psm_L1$IDP, psm_L2$IDP, psm_L3$IDP, psm_S1$IDP, psm_S2$IDP, psm_S3$IDP),
  PME        = c(psm_L1$PME, psm_L2$PME, psm_L3$PME, psm_S1$PME, psm_S2$PME, psm_S3$PME),
  Range      = paste0("€", c(psm_L1$PMC, psm_L2$PMC, psm_L3$PMC,
                              psm_S1$PMC, psm_S2$PMC, psm_S3$PMC),
                      " – €", c(psm_L1$PME, psm_L2$PME, psm_L3$PME,
                                 psm_S1$PME, psm_S2$PME, psm_S3$PME))
)

cat("\n\n========== FULL SUMMARY TABLE ==========\n")
print(summary_table)

write_xlsx(
  list(
    "PSM_Summary"    = summary_table,
    "WTP_Percentage" = wtp_summary,
    "Intent_Leather" = intent_leather,
    "Intent_Sneaker" = intent_sneaker
  ),
  path = "Data/Vanwestendorp_tables.xlsx"
)
cat("\nAll tables exported to: Data/Vanwestendorp_tables.xlsx\n")
cat("All PSM plots saved to: Data/\n")

# =============================================================================
# PART 6 — PSM REPAIR COMPARISON FIGURE (NEW)
# =============================================================================

psm_data <- data.frame(
  shoe_type   = c("Leather","Leather","Leather","Sneaker","Sneaker","Sneaker"),
  repair_type = c("Functional restoration","Structural maintenance",
                  "Aesthetic intervention","Functional restoration",
                  "Structural maintenance","Aesthetic intervention"),
  PMC = c(24.9, 24.7, 25.0, 25.1, 15.6, 15.5),
  PME = c(34.6, 26.0, 34.6, 35.3, 25.4, 25.8),
  OPP = c(34.5, 34.6, 25.5, 34.8, 24.7, 24.6)
)

psm_data$repair_type <- factor(psm_data$repair_type,
                               levels = c("Aesthetic intervention",
                                          "Structural maintenance",
                                          "Functional restoration"))

p_comp <- ggplot(psm_data) +
  geom_segment(
    aes(x = PMC, xend = PME, y = repair_type, yend = repair_type,
        color = shoe_type, linetype = "Acceptable range (PMC–PME)"),
    linewidth = 4, alpha = 0.6
  ) +
  geom_point(
    aes(x = PMC, y = repair_type, color = shoe_type),
    shape = 1, size = 2.5, stroke = 1.2, show.legend = FALSE
  ) +
  geom_point(
    aes(x = PME, y = repair_type, color = shoe_type),
    shape = 1, size = 2.5, stroke = 1.2, show.legend = FALSE
  ) +
  geom_point(
    aes(x = OPP, y = repair_type, color = shoe_type,
        shape = "Optimal Price Point (OPP)"),
    size = 4
  ) +
  facet_grid(shoe_type ~ ., scales = "free_y", space = "free_y") +
  scale_color_manual(values = c("Leather" = "#0072B2", "Sneaker" = "#E69F00"), guide = "none") +
  scale_linetype_manual(name = NULL, values = c("Acceptable range (PMC–PME)" = "solid")) +
  scale_shape_manual(name = NULL, values = c("Optimal Price Point (OPP)" = 16)) +
  scale_x_continuous(limits = c(0, 40), breaks = c(0, 10, 20, 30, 40),
                     labels = function(x) paste0("€", x)) +
  labs(x = "Acceptable price range (€)", y = NULL) +
  theme_classic(base_size = 12) +
  theme(
    axis.text       = element_text(face = "bold", color = "black", size = 11),
    axis.title      = element_text(face = "bold", color = "black", size = 12),
    strip.text      = element_text(face = "bold", size = 11),
    legend.position = "bottom"
  ) +
  guides(
    linetype = guide_legend(
      override.aes = list(linewidth = 4, alpha = 0.6, color = "grey40"), order = 1
    ),
    shape = guide_legend(
      override.aes = list(size = 4, color = "grey40"), order = 2
    )
  )

if (!dir.exists("Images")) dir.create("Images")
ggsave("Images/psm_repair_comparison.png", p_comp, width = 7, height = 5, dpi = 300)
cat("Saved: Images/psm_repair_comparison.png\n")


# =============================================================================
# END OF SCRIPT
# =============================================================================
