# ============================================================
# COMPLETE PIPELINE — AUC FIX + FULL DESCRIPTIVE ANALYSIS
# Run this entire block from top to bottom
# ============================================================

library(dplyr)
library(ggplot2)
library(tidyr)
library(stringr)
library(haven)
library(scales)

# ============================================================
# PART 1 — LOAD DATASET AND FIX AUC
# ============================================================

master_all <- readRDS(
  "D:/Thesis/Data/output/master_all_final_corrected.rds"
)

cat("Loaded dimensions:", dim(master_all), "\n")
cat("auc_12m before fix:", 
    sum(!is.na(master_all$auc_12m)), "\n")

# Load AUC lookup table
auc_lookup <- read.csv(
  "D:/Thesis/Data/output/auc_lookup_table.csv",
  stringsAsFactors = FALSE
)

cat("AUC lookup rows:", nrow(auc_lookup), "\n")

# Remove broken AUC columns
master_all <- master_all %>%
  select(-any_of(c(
    "auc_12m", "auc_3m",
    "price_12m_mean_v2", "price_12m_median_v2",
    "price_12m_sd_v2", "price_12m_min_v2",
    "price_12m_max_v2", "price_12m_range",
    "price_3m_mean_v2", "price_3m_sd_v2",
    "n_months_available"
  )))

# Merge AUC back in
master_all <- master_all %>%
  left_join(
    auc_lookup,
    by = c("interview_year", "interview_month")
  )

# Verify fix
cat("\nauc_12m after fix:",
    sum(!is.na(master_all$auc_12m)), "\n")
cat("Mean AUC 2013:",
    round(mean(master_all$auc_12m[
      master_all$year == 2013], na.rm=TRUE), 4), "\n")
cat("Mean AUC 2017:",
    round(mean(master_all$auc_12m[
      master_all$year == 2017], na.rm=TRUE), 4), "\n")

# Save updated file
saveRDS(master_all,
        "D:/Thesis/Data/output/master_all_final_corrected.rds")

message("AUC fix complete.")

# ============================================================
# PART 2 — INCOME SHARES AND HOUSEHOLD TYPES
# ============================================================

master_all <- master_all %>%
  mutate(
    ag_income_pos = ifelse(
      is.na(ag_income_net) | ag_income_net < 0,
      0, ag_income_net),
    nonfarm_income_pos = ifelse(
      is.na(nonfarm_income_net) | nonfarm_income_net < 0,
      0, nonfarm_income_net),
    wage_income_pos = ifelse(
      is.na(wage_income) | wage_income < 0,
      0, wage_income),
    other_ag_income = ag_income_pos -
      ifelse(is.na(cocoa_income), 0, cocoa_income),
    other_ag_income = ifelse(
      is.na(other_ag_income) | other_ag_income < 0,
      0, other_ag_income),
    total_income_new = cocoa_income + other_ag_income +
      nonfarm_income_pos + wage_income_pos,
    total_income_new = ifelse(
      total_income_new <= 0, NA, total_income_new),
    cocoa_share_sup    = cocoa_income / total_income_new,
    other_ag_share_sup = other_ag_income / total_income_new,
    nonfarm_share_sup  = nonfarm_income_pos / total_income_new,
    wage_share_sup     = wage_income_pos / total_income_new,
    dominant_noncocoa = case_when(
      is.na(total_income_new) ~ NA_character_,
      other_ag_share_sup >= nonfarm_share_sup &
        other_ag_share_sup >= wage_share_sup ~ "Non-cocoa agriculture",
      nonfarm_share_sup >= other_ag_share_sup &
        nonfarm_share_sup >= wage_share_sup ~ "Nonfarm",
      wage_share_sup >= other_ag_share_sup &
        wage_share_sup >= nonfarm_share_sup ~ "Wage",
      TRUE ~ NA_character_
    ),
    hh_type_new = case_when(
      cocoa_hh_v2 == 1 ~ "Cocoa household",
      cocoa_hh_v2 == 0 ~ dominant_noncocoa,
      TRUE ~ NA_character_
    ),
    pc_consumption = total_consumption_real / hhsize,
    pc_consumption = ifelse(
      pc_consumption <= 0, NA, pc_consumption),
    ln_pc_consumption = log(pc_consumption)
  )

cat("\nHousehold type distribution:\n")
print(table(master_all$hh_type_new, useNA = "ifany"))

# ============================================================
# PART 3 — COCOA INCOME PROFILE
# ============================================================

cocoa_profile <- master_all %>%
  filter(cocoa_hh_v2 == 1) %>%
  summarise(
    n                   = n(),
    mean_cocoa_share    = round(mean(cocoa_share_sup,
                                     na.rm=TRUE), 3),
    median_cocoa_share  = round(median(cocoa_share_sup,
                                       na.rm=TRUE), 3),
    mean_other_ag_share = round(mean(other_ag_share_sup,
                                     na.rm=TRUE), 3),
    mean_nonfarm_share  = round(mean(nonfarm_share_sup,
                                     na.rm=TRUE), 3),
    mean_wage_share     = round(mean(wage_share_sup,
                                     na.rm=TRUE), 3)
  )

cat("\n=== COCOA INCOME PROFILE ===\n")
print(cocoa_profile)

# ============================================================
# PART 4 — TABLE 2: BY YEAR AND COCOA STATUS
# ============================================================

desc_by_year_cocoa <- master_all %>%
  group_by(year, cocoa_hh_v2) %>%
  summarise(
    N              = n(),
    mean_ln_cons   = round(mean(ln_pc_consumption,
                                na.rm=TRUE), 3),
    sd_ln_cons     = round(sd(ln_pc_consumption,
                              na.rm=TRUE), 3),
    mean_pc_cons   = round(mean(pc_consumption,
                                na.rm=TRUE), 1),
    pct_poor       = round(mean(
      haven::zap_labels(poor) == 1,
      na.rm=TRUE)*100, 1),
    pct_mobile     = round(mean(mobile_hh,
                                na.rm=TRUE)*100, 1),
    mean_qos       = round(mean(qos_index,
                                na.rm=TRUE), 4),
    mean_auc       = round(mean(auc_12m,
                                na.rm=TRUE), 4),
    mean_price_3m  = round(mean(price_mean_3m,
                                na.rm=TRUE), 1),
    pct_rural      = round(mean(rururb == 1,
                                na.rm=TRUE)*100, 1),
    mean_hhsize    = round(mean(hhsize, na.rm=TRUE), 2),
    mean_head_age  = round(mean(
      as.numeric(haven::zap_labels(head_age)),
      na.rm=TRUE), 1),
    mean_head_educ = round(mean(
      as.numeric(haven::zap_labels(head_educ)),
      na.rm=TRUE), 2),
    .groups = "drop"
  )

cat("\n=== TABLE 2: BY YEAR AND COCOA STATUS ===\n")
print(desc_by_year_cocoa, width = Inf)

# ============================================================
# PART 5 — TABLE 1: FOUR GROUPS (Cocoa x Mobile)
# ============================================================

desc_four_groups <- master_all %>%
  filter(!is.na(cocoa_hh_v2), !is.na(mobile_hh)) %>%
  mutate(
    group = case_when(
      cocoa_hh_v2 == 1 & mobile_hh == 1 ~ "Cocoa + Mobile",
      cocoa_hh_v2 == 1 & mobile_hh == 0 ~ "Cocoa, No Mobile",
      cocoa_hh_v2 == 0 & mobile_hh == 1 ~ "Non-Cocoa + Mobile",
      TRUE                               ~ "Non-Cocoa, No Mobile"
    )
  ) %>%
  group_by(group) %>%
  summarise(
    N               = n(),
    mean_pc_cons    = round(mean(pc_consumption,
                                 na.rm=TRUE), 1),
    mean_ln_cons    = round(mean(ln_pc_consumption,
                                 na.rm=TRUE), 3),
    pct_poor        = round(mean(
      haven::zap_labels(poor) == 1,
      na.rm=TRUE)*100, 1),
    mean_hhsize     = round(mean(hhsize, na.rm=TRUE), 2),
    mean_head_age   = round(mean(
      as.numeric(haven::zap_labels(head_age)),
      na.rm=TRUE), 1),
    mean_head_educ  = round(mean(
      as.numeric(haven::zap_labels(head_educ)),
      na.rm=TRUE), 2),
    pct_rural       = round(mean(rururb == 1,
                                 na.rm=TRUE)*100, 1),
    pct_female_head = round(mean(
      haven::zap_labels(head_sex) == 0,
      na.rm=TRUE)*100, 1),
    mean_auc_12m    = round(mean(auc_12m,
                                 na.rm=TRUE), 4),
    mean_price_3m   = round(mean(price_mean_3m,
                                 na.rm=TRUE), 1),
    .groups = "drop"
  )

cat("\n=== TABLE 1: FOUR GROUPS ===\n")
print(desc_four_groups, width = Inf)

# ============================================================
# PART 6 — HOUSEHOLD TYPE AND TRENDS
# ============================================================

group_summary <- master_all %>%
  filter(!is.na(hh_type_new)) %>%
  group_by(hh_type_new) %>%
  summarise(
    N                     = n(),
    mean_pc_consumption   = round(mean(pc_consumption,
                                       na.rm=TRUE), 1),
    median_pc_consumption = round(median(pc_consumption,
                                         na.rm=TRUE), 1),
    mean_total_income     = round(mean(total_income_new,
                                       na.rm=TRUE), 1),
    .groups = "drop"
  )

cat("\n=== HOUSEHOLD TYPE WELFARE SUMMARY ===\n")
print(group_summary)

trend_change <- master_all %>%
  filter(!is.na(hh_type_new)) %>%
  group_by(year, hh_type_new) %>%
  summarise(
    mean_pc = round(mean(pc_consumption, na.rm=TRUE), 1),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = year,
              values_from = mean_pc) %>%
  mutate(change_2013_2017 = `2017` - `2013`)

cat("\n=== CONSUMPTION CHANGE 2013-2017 ===\n")
print(trend_change)

# ============================================================
# PART 7 — REGIONAL ANALYSIS
# ============================================================

region_cocoa <- master_all %>%
  group_by(region_name) %>%
  summarise(
    total_hh    = n(),
    cocoa_hh    = sum(cocoa_hh_v2 == 1, na.rm=TRUE),
    cocoa_share = round(cocoa_hh / total_hh * 100, 1),
    .groups = "drop"
  ) %>%
  arrange(desc(cocoa_share))

cat("\n=== REGIONAL COCOA CONCENTRATION ===\n")
print(region_cocoa)

qos_summary <- master_all %>%
  filter(!is.na(qos_index)) %>%
  group_by(year, region_name) %>%
  summarise(
    n          = n(),
    qos_index  = round(first(qos_index), 4),
    qos_source = first(qos_source),
    .groups    = "drop"
  ) %>%
  arrange(year, region_name)

cat("\n=== QoS BY REGION AND WAVE ===\n")
print(qos_summary, width = Inf)

qos_change <- qos_summary %>%
  select(region_name, year, qos_index) %>%
  pivot_wider(names_from = year,
              values_from = qos_index) %>%
  mutate(delta_qos = round(`2017` - `2013`, 4)) %>%
  arrange(desc(delta_qos))

cat("\n=== QoS CHANGE BETWEEN WAVES ===\n")
print(qos_change)

# ============================================================
# PART 8 — PLOTS
# ============================================================

# Plot 1: Cocoa income share
p1 <- ggplot(
  master_all %>%
    filter(cocoa_hh_v2 == 1, !is.na(cocoa_share_sup)),
  aes(x = cocoa_share_sup)
) +
  geom_histogram(bins = 30,
                 fill = "#4575b4", colour = "white") +
  scale_x_continuous(labels = percent) +
  labs(
    title    = "Distribution of cocoa income share",
    subtitle = "Among cocoa farming households only",
    x = "Cocoa share of household income",
    y = "Number of households"
  ) +
  theme_minimal(base_size = 12)

print(p1)
ggsave("D:/Thesis/Results/cocoa_income_share.png",
       p1, width = 8, height = 5, dpi = 300)

# Plot 2: Per capita consumption by type
p2 <- ggplot(
  master_all %>%
    filter(!is.na(hh_type_new),
           !is.na(pc_consumption),
           pc_consumption < quantile(
             pc_consumption, 0.99, na.rm=TRUE)),
  aes(x = pc_consumption)
) +
  geom_histogram(bins = 40,
                 fill = "#2166ac", colour = "white") +
  facet_wrap(~ hh_type_new, scales = "free_y") +
  labs(
    title = "Per capita consumption by household type",
    x = "Per capita real consumption (GHS, 2013 prices)",
    y = "Number of households"
  ) +
  theme_minimal(base_size = 11)

print(p2)
ggsave("D:/Thesis/Results/pc_consumption_by_type.png",
       p2, width = 10, height = 6, dpi = 300)

# Plot 3: Regional cocoa concentration
p3 <- ggplot(
  region_cocoa,
  aes(x = reorder(region_name, cocoa_share),
      y = cocoa_share)
) +
  geom_col(fill = "#4dac26") +
  coord_flip() +
  labs(
    title    = "Cocoa household share by region",
    subtitle = "Share of all households that are cocoa farmers (%)",
    x = "Region",
    y = "Cocoa household share (%)"
  ) +
  theme_minimal(base_size = 12)

print(p3)
ggsave("D:/Thesis/Results/regional_cocoa_share.png",
       p3, width = 8, height = 5, dpi = 300)

# Plot 4: QoS by region and wave
p4 <- ggplot(
  qos_summary,
  aes(x = reorder(region_name, qos_index),
      y = qos_index,
      fill = factor(year))
) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(
    values = c("2013" = "#fc8d59",
               "2017" = "#2166ac"),
    name = "Survey wave"
  ) +
  labs(
    title    = "NCA QoS index by region and survey wave",
    subtitle = paste0("Higher = better mobile network quality.",
                      "\nSource: NCA monitoring reports 2012-2016"),
    x = "Region",
    y = "QoS composite index (0-1)"
  ) +
  theme_minimal(base_size = 12)

print(p4)
ggsave("D:/Thesis/Results/qos_by_region.png",
       p4, width = 9, height = 5, dpi = 300)

# Plot 5: Consumption by wave and cocoa status
p5 <- master_all %>%
  group_by(year, cocoa_hh_v2) %>%
  summarise(
    mean_ln_cons = mean(ln_pc_consumption, na.rm=TRUE),
    se = sd(ln_pc_consumption, na.rm=TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(
    group = ifelse(cocoa_hh_v2 == 1,
                   "Cocoa households",
                   "Non-cocoa households")
  ) %>%
  ggplot(aes(x = factor(year), y = mean_ln_cons,
             colour = group, group = group)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 4) +
  geom_errorbar(
    aes(ymin = mean_ln_cons - 1.96 * se,
        ymax = mean_ln_cons + 1.96 * se),
    width = 0.1
  ) +
  scale_colour_manual(
    values = c("Cocoa households"     = "#d73027",
               "Non-cocoa households" = "#4575b4"),
    name = ""
  ) +
  labs(
    title    = "Mean log per capita consumption by survey wave",
    subtitle = "Cocoa households overtake non-cocoa households by 2017",
    x        = "Survey wave",
    y        = "Mean log per capita consumption"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p5)
ggsave("D:/Thesis/Results/consumption_by_wave_cocoa.png",
       p5, width = 8, height = 5, dpi = 300)

# ============================================================
# PART 9 — SAVE ALL OUTPUTS
# ============================================================

write.csv(desc_by_year_cocoa,
          "D:/Thesis/Results/table2_by_year_cocoa.csv",
          row.names = FALSE)
write.csv(desc_four_groups,
          "D:/Thesis/Results/table1_four_groups.csv",
          row.names = FALSE)
write.csv(region_cocoa,
          "D:/Thesis/Results/regional_cocoa_concentration.csv",
          row.names = FALSE)
write.csv(qos_change,
          "D:/Thesis/Results/qos_change_by_region.csv",
          row.names = FALSE)

saveRDS(master_all,
        "D:/Thesis/Data/output/master_all_final_corrected.rds")

message("Complete pipeline done.")
message("AUC fixed, all tables and plots saved.")
message("master_all_final_corrected.rds updated.")















# ============================================================
# MODEL ESTIMATION — SIMPLE MODEL + TRANSLOG
# ============================================================

library(dplyr)
library(fixest)
library(modelsummary)
library(haven)

# Load the corrected final dataset
master_all <- readRDS(
  "D:/Thesis/Data/output/master_all_final_corrected.rds"
)

# ============================================================
# STEP 1 — BUILD ANALYSIS SAMPLE
# ============================================================

# Rebuild consumption and controls
master_all <- master_all %>%
  mutate(
    pc_consumption    = total_consumption_real / hhsize,
    pc_consumption    = ifelse(pc_consumption <= 0,
                               NA, pc_consumption),
    ln_pc_consumption = log(pc_consumption),
    head_age_c        = as.numeric(
      haven::zap_labels(head_age)),
    head_educ_c       = as.numeric(
      haven::zap_labels(head_educ)),
    hhsize_c          = as.numeric(hhsize),
    rural             = as.integer(rururb == 1),
    post              = as.integer(year == 2017)
  )

# ============================================================
# STEP 2 — BUILD PRICE NORMALISATION
# ============================================================
# Supervisor's formula: P_tilde = P_mt / P_bar
# P_bar = overall mean price across all interview months
# Then take log for the translog specification

P_bar <- mean(master_all$price_mean_3m, na.rm = TRUE)
cat("Overall mean price (P_bar):", round(P_bar, 1), "\n")

master_all <- master_all %>%
  mutate(
    # Normalised price (ratio form) — for simple model
    P_norm     = price_mean_3m / P_bar,
    
    # Log normalised price — for translog
    # This is your P_tilde in log form
    ln_P_norm  = log(P_norm),
    
    # Log QoS — for translog
    # Add small constant to avoid log(0) for any zeros
    ln_qos     = log(qos_index + 0.001)
  )

cat("P_norm summary:\n")
print(summary(master_all$P_norm))
cat("\nln_P_norm summary:\n")
print(summary(master_all$ln_P_norm))
cat("\nln_qos summary:\n")
print(summary(master_all$ln_qos))

# ============================================================
# STEP 3 — BUILD ANALYSIS SAMPLE
# ============================================================
# Filter to complete cases for all variables needed

analysis_sample <- master_all %>%
  filter(
    !is.na(ln_pc_consumption),
    !is.na(cocoa_hh_v2),
    !is.na(P_norm),
    !is.na(ln_P_norm),
    !is.na(qos_index),
    !is.na(mobile_hh),
    !is.na(region_name),
    !is.na(hhsize_c),
    !is.na(head_age_c),
    !is.na(head_educ_c)
  )

cat("\nAnalysis sample size:", nrow(analysis_sample), "\n")
cat("By year:\n")
table(analysis_sample$year)
cat("\nCocoa households:\n")
table(analysis_sample$cocoa_hh_v2,
      analysis_sample$year)

# ============================================================
# STEP 4 — SIMPLE MODEL
# ============================================================
# ln(Y_ht) = alpha + beta1*P_tilde + beta2*(Cocoa*P_tilde)
# This is the baseline pure price effect model
# No controls first — then add controls — then add FE

# Model S1: Bare minimum — just price and cocoa interaction
mS1 <- feols(
  ln_pc_consumption ~ ln_P_norm +
    cocoa_hh_v2 : ln_P_norm,
  data    = analysis_sample,
  cluster = ~region_name
)


cat("\n=== SIMPLE MODEL RESULTS ===\n")
cat("\nModel S1 (bare):\n")
summary(mS1)


# ============================================================
# STEP 5 — TRANSLOG MODEL
# ============================================================
# ln(Y_ht) = alpha
#           + beta1 * ln(P_tilde)
#           + beta2 * ln(QoS)
#           + beta3 * ln(P_tilde) * ln(QoS)          [price-QoS interaction]
#           + beta4 * Cocoa * ln(P_tilde)             [pure price effect]
#           + beta5 * Cocoa * ln(QoS)                 [cocoa-QoS level effect]
#           + beta6 * Cocoa * ln(P_tilde) * ln(QoS)   [KEY: triple elasticity]
#           + controls + region FE

# Simple translog — bare minimum, no controls, no FE
# Direct parallel to mS1 but in log-log form

mT_bare <- feols(
  ln_pc_consumption ~ ln_P_norm + ln_qos +
    ln_P_norm : ln_qos +
    cocoa_hh_v2 : ln_P_norm +
    cocoa_hh_v2 : ln_qos +
    cocoa_hh_v2 : ln_P_norm : ln_qos,
  data    = analysis_sample,
  cluster = ~region_name
)

cat("\n=== SIMPLE TRANSLOG — BARE MINIMUM ===\n")
summary(mT_bare)

# ============================================================
# ELASTICITY FROM SIMPLE TRANSLOG (mT_bare)
# Complete corrected version — no print width errors
# ============================================================

library(dplyr)
library(ggplot2)
library(tidyr)

# ============================================================
# STEP 1 — EXTRACT KEY COEFFICIENTS
# ============================================================

coefs <- coef(mT_bare)

cat("=== ALL COEFFICIENTS FROM SIMPLE TRANSLOG ===\n")
for (nm in names(coefs)) {
  cat(nm, ":", round(coefs[nm], 6), "\n")
}

# Extract the four coefficients needed for elasticity
beta1 <- coefs["ln_P_norm"]
beta3 <- coefs["ln_P_norm:ln_qos"]
beta4 <- coefs["ln_P_norm:cocoa_hh_v2"]
beta6 <- coefs["ln_P_norm:ln_qos:cocoa_hh_v2"]

cat("\n=== FOUR KEY COEFFICIENTS ===\n")
cat("beta1 (ln_P_norm):              ", round(beta1, 4), "\n")
cat("beta3 (ln_P_norm:ln_qos):       ", round(beta3, 4), "\n")
cat("beta4 (ln_P_norm:cocoa_hh_v2):  ", round(beta4, 4), "\n")
cat("beta6 (triple interaction):      ", round(beta6, 4), "\n")

# ============================================================
# STEP 2 — DEFINE QoS EVALUATION POINTS
# ============================================================

qos_points <- c(
  "Western 2013 — worst network (0.338)"  = 0.338,
  "Mean QoS in 2013 (0.631)"              = 0.631,
  "Overall mean QoS (0.720)"              = 0.720,
  "Mean QoS in 2017 (0.821)"              = 0.821,
  "Central 2017 — best network (0.913)"   = 0.913
)

# ============================================================
# STEP 3 — COMPUTE ELASTICITY AT EACH POINT
# ============================================================
# Price elasticity = d(ln Y) / d(ln P)
#
# For NON-COCOA households:
#   epsilon = beta1 + beta3 * ln(QoS)
#
# For COCOA households:
#   epsilon = (beta1 + beta4) + (beta3 + beta6) * ln(QoS)

cat("\n=== PRICE ELASTICITY OF CONSUMPTION ===\n")
cat("Interpretation: for a 1% fall in price,\n")
cat("consumption changes by epsilon percent\n\n")

for (label in names(qos_points)) {
  
  qos_val    <- qos_points[label]
  ln_qos_val <- log(qos_val + 0.001)
  
  e_noncocoa <- beta1 + beta3 * ln_qos_val
  e_cocoa    <- (beta1 + beta4) + (beta3 + beta6) * ln_qos_val
  diff       <- e_cocoa - e_noncocoa
  
  cat("---", label, "---\n")
  cat("  ln(QoS):                   ",
      round(ln_qos_val, 4), "\n")
  cat("  Non-cocoa elasticity:      ",
      round(e_noncocoa, 4), "\n")
  cat("  Cocoa elasticity:          ",
      round(e_cocoa, 4), "\n")
  cat("  Difference (pure cocoa):   ",
      round(diff, 4), "\n\n")
}

# ============================================================
# STEP 4 — BUILD RESULTS TABLE AND SAVE
# ============================================================

elasticity_table <- data.frame(
  QoS_label           = names(qos_points),
  QoS_value           = as.numeric(qos_points),
  ln_QoS              = round(log(as.numeric(qos_points)
                                  + 0.001), 4),
  elasticity_noncocoa = round(
    beta1 + beta3 * log(as.numeric(qos_points) + 0.001),
    4),
  elasticity_cocoa    = round(
    (beta1 + beta4) +
      (beta3 + beta6) * log(as.numeric(qos_points) + 0.001),
    4),
  stringsAsFactors = FALSE
)

elasticity_table$difference <- round(
  elasticity_table$elasticity_cocoa -
    elasticity_table$elasticity_noncocoa,
  4)

cat("=== ELASTICITY TABLE ===\n")
cat("QoS_label | QoS | ln_QoS | e_noncocoa | e_cocoa | diff\n")
cat(paste(rep("-", 70), collapse=""), "\n")
for (i in seq_len(nrow(elasticity_table))) {
  cat(sprintf("%-42s | %5.3f | %6.4f | %8.4f | %7.4f | %6.4f\n",
              substr(elasticity_table$QoS_label[i], 1, 42),
              elasticity_table$QoS_value[i],
              elasticity_table$ln_QoS[i],
              elasticity_table$elasticity_noncocoa[i],
              elasticity_table$elasticity_cocoa[i],
              elasticity_table$difference[i]
  ))
}

write.csv(elasticity_table,
          "D:/Thesis/Results/elasticity_table_simple_translog.csv",
          row.names = FALSE)

cat("\nElasticity table saved to:\n")
cat("D:/Thesis/Results/elasticity_table_simple_translog.csv\n")

# ============================================================
# STEP 5 — PLOT ELASTICITY CURVE
# ============================================================

qos_seq    <- seq(0.30, 0.95, by = 0.005)
ln_qos_seq <- log(qos_seq + 0.001)

plot_df <- data.frame(
  qos      = qos_seq,
  noncocoa = beta1 + beta3 * ln_qos_seq,
  cocoa    = (beta1 + beta4) + (beta3 + beta6) * ln_qos_seq
) %>%
  tidyr::pivot_longer(
    cols      = c(noncocoa, cocoa),
    names_to  = "group",
    values_to = "elasticity"
  ) %>%
  mutate(
    group = ifelse(group == "cocoa",
                   "Cocoa households",
                   "Non-cocoa households")
  )

p_elast <- ggplot(
  plot_df,
  aes(x = qos, y = elasticity, colour = group)
) +
  geom_line(linewidth = 1.2) +
  geom_hline(yintercept = 0,
             linetype = "dashed",
             colour   = "grey50",
             linewidth = 0.8) +
  scale_colour_manual(
    values = c("Cocoa households"     = "#d73027",
               "Non-cocoa households" = "#4575b4"),
    name = ""
  ) +
  scale_x_continuous(
    breaks = seq(0.3, 0.9, by = 0.1)
  ) +
  annotate("vline",
           xintercept = 0.338,
           linetype = "dotted",
           colour = "grey60") +
  annotate("text",
           x = 0.338, y = min(plot_df$elasticity) * 0.95,
           label = "Western\n2013",
           size = 3, colour = "grey40", hjust = 0) +
  annotate("vline",
           xintercept = 0.913,
           linetype = "dotted",
           colour = "grey60") +
  annotate("text",
           x = 0.913, y = min(plot_df$elasticity) * 0.95,
           label = "Central\n2017",
           size = 3, colour = "grey40", hjust = 1) +
  labs(
    title    = "Price elasticity of consumption by QoS level",
    subtitle = paste0(
      "More negative = larger welfare loss per 1% price fall"
    ),
    x = "NCA QoS index (higher = better network quality)",
    y = "Price elasticity of consumption"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

print(p_elast)

ggsave("D:/Thesis/Results/elasticity_by_qos_simple.png",
       p_elast, width = 9, height = 6, dpi = 300)

cat("\nPlot saved to:\n")
cat("D:/Thesis/Results/elasticity_by_qos_simple.png\n")

message("Elasticity analysis complete.")








# Step 1 — Restart R session first
# In RStudio: Session menu → Restart R
# Then run everything below fresh

# Step 2 — Force reinstall systemfonts
install.packages("systemfonts", type = "binary")

# Step 3 — Reinstall flextable
install.packages("flextable", type = "binary")

# Step 4 — Load libraries
library(officer)
library(flextable)

# Step 5 — Verify both loaded correctly
cat("officer version:", as.character(packageVersion("officer")), "\n")
cat("flextable version:", as.character(packageVersion("flextable")), "\n")
cat("systemfonts version:", as.character(packageVersion("systemfonts")), "\n")
































# ============================================================
# CORRECTED TABLE BUILDING — EXACT COEFFICIENT NAMES
# ============================================================

# Helper function for significance stars
stars <- function(p) {
  if (is.na(p)) return("")
  if (p < 0.01) return("***")
  if (p < 0.05) return("**")
  if (p < 0.10) return("*")
  return("")
}

# Simple model table
simple_coef_names <- c(
  "(Intercept)",
  "ln_P_norm",
  "ln_P_norm:cocoa_hh_v2"
)
simple_labels <- c(
  "Intercept",
  "ln(Price/mean)  [beta1]",
  "ln(Price/mean) x Cocoa HH  [beta2 — pure price effect]"
)

simple_model_table <- data.frame(
  Term      = simple_labels,
  Estimate  = round(coef(mS1)[simple_coef_names], 4),
  Std_Error = round(se(mS1)[simple_coef_names], 4),
  t_value   = round(
    coef(mS1)[simple_coef_names] /
      se(mS1)[simple_coef_names], 3),
  p_value   = round(pvalue(mS1)[simple_coef_names], 4),
  Sig       = sapply(pvalue(mS1)[simple_coef_names], stars),
  stringsAsFactors = FALSE
)
rownames(simple_model_table) <- NULL

cat("Simple model table built — rows:", nrow(simple_model_table), "\n")

# Translog model table — CORRECTED coefficient names
# fixest stores: "ln_qos:cocoa_hh_v2" NOT "cocoa_hh_v2:ln_qos"
tlog_coef_names <- c(
  "(Intercept)",
  "ln_P_norm",
  "ln_qos",
  "ln_P_norm:ln_qos",
  "ln_P_norm:cocoa_hh_v2",
  "ln_qos:cocoa_hh_v2",             # CORRECTED
  "ln_P_norm:ln_qos:cocoa_hh_v2"
)

tlog_labels <- c(
  "Intercept",
  "ln(Price/mean)  [beta1]",
  "ln(QoS)  [beta2]",
  "ln(Price) x ln(QoS)  [beta3]",
  "ln(Price) x Cocoa  [beta4]",
  "Cocoa x ln(QoS)  [beta5]",
  "ln(Price) x ln(QoS) x Cocoa  [beta6 — KEY COEFFICIENT]"
)

translog_model_table <- data.frame(
  Term      = tlog_labels,
  Estimate  = round(coef(mT_bare)[tlog_coef_names], 4),
  Std_Error = round(se(mT_bare)[tlog_coef_names], 4),
  t_value   = round(
    coef(mT_bare)[tlog_coef_names] /
      se(mT_bare)[tlog_coef_names], 3),
  p_value   = round(pvalue(mT_bare)[tlog_coef_names], 4),
  Sig       = sapply(pvalue(mT_bare)[tlog_coef_names], stars),
  stringsAsFactors = FALSE
)
rownames(translog_model_table) <- NULL

cat("Translog model table built — rows:", nrow(translog_model_table), "\n")

# Elasticity table for Word
elast_doc <- data.frame(
  Scenario            = elasticity_table$QoS_label,
  QoS_Index           = elasticity_table$QoS_value,
  NonCocoa_Elasticity = elasticity_table$elasticity_noncocoa,
  Cocoa_Elasticity    = elasticity_table$elasticity_cocoa,
  Difference          = elasticity_table$difference,
  stringsAsFactors = FALSE
)

cat("Elasticity table built — rows:", nrow(elast_doc), "\n")
cat("\nAll three tables ready. Proceeding to Word document.\n")

# ============================================================
# CREATE WORD DOCUMENT
# ============================================================

doc <- read_docx()

# Title
doc <- doc %>%
  body_add_par(
    "Regression Results: Price Shocks, Digital Infrastructure and Welfare Resilience",
    style = "heading 1"
  ) %>%
  body_add_par(
    "Author: Md Sabbir Hossen | Supervisor: Prof. Thomas Barre | Universite Gustave Eiffel",
    style = "Normal"
  ) %>%
  body_add_par(
    paste0("Date: ", format(Sys.Date(), "%d %B %Y")),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

# Section 1: Simple Model
doc <- doc %>%
  body_add_par(
    "1. Simple Price Effect Model",
    style = "heading 1"
  ) %>%
  body_add_par(
    "Equation estimated:",
    style = "Normal"
  ) %>%
  body_add_par(
    "ln(Y_ht) = alpha + beta1 * ln(P_tilde) + beta2 * (Cocoa_ht x ln(P_tilde))",
    style = "Normal"
  ) %>%
  body_add_par(
    paste0(
      "Where P_tilde = P_mt / P_bar is the normalised international ",
      "cocoa price. P_bar = USD ", round(P_bar, 0), " per tonne ",
      "(overall mean across all interview months). ",
      "Standard errors clustered at region level (9 clusters). ",
      "Significance codes: *** p<0.01, ** p<0.05, * p<0.10."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

ft_s <- flextable(simple_model_table) %>%
  set_header_labels(
    Term      = "Variable",
    Estimate  = "Estimate",
    Std_Error = "Std. Error",
    t_value   = "t-value",
    p_value   = "p-value",
    Sig       = ""
  ) %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2E75B6") %>%
  color(part = "header", color = "white") %>%
  bg(i = 3, bg = "#FFF2CC") %>%
  align(j = 2:6, align = "center", part = "all") %>%
  autofit()

doc <- doc %>%
  body_add_par(
    paste0("Table 1: Simple price effect model. ",
           "Dependent variable: log per capita real consumption. ",
           "N = ", nobs(mS1), ". ",
           "Adj. R2 = ", round(r2(mS1)["adj.r2"], 4), ". ",
           "Yellow row = key coefficient."),
    style = "Normal"
  ) %>%
  body_add_flextable(ft_s) %>%
  body_add_par("", style = "Normal") %>%
  body_add_par(
    paste0(
      "Key result: beta1 = ",
      round(coef(mS1)["ln_P_norm"], 4),
      " — a 1% fall in normalised price is associated with a ",
      abs(round(coef(mS1)["ln_P_norm"], 4)),
      "% change in per capita consumption for all households. ",
      "beta2 = ",
      round(coef(mS1)["ln_P_norm:cocoa_hh_v2"], 4),
      " — the additional price sensitivity of cocoa farming ",
      "households (the pure cocoa price effect)."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

# Section 2: Translog Model
doc <- doc %>%
  body_add_par(
    "2. Translog Model — Price-QoS Elasticity",
    style = "heading 1"
  ) %>%
  body_add_par(
    "Equation estimated:",
    style = "Normal"
  ) %>%
  body_add_par(
    paste0(
      "ln(Y_ht) = alpha + beta1*ln(P) + beta2*ln(QoS) + ",
      "beta3*ln(P)*ln(QoS) + beta4*Cocoa*ln(P) + ",
      "beta5*Cocoa*ln(QoS) + beta6*Cocoa*ln(P)*ln(QoS)"
    ),
    style = "Normal"
  ) %>%
  body_add_par(
    paste0(
      "The translog allows the price elasticity of consumption to vary ",
      "with QoS. The key coefficient is beta6 — it measures how the ",
      "price sensitivity of cocoa farmers changes as network quality improves. ",
      "Bare minimum specification: no controls, no fixed effects. ",
      "Standard errors clustered at region level (9 clusters). ",
      "Significance codes: *** p<0.01, ** p<0.05, * p<0.10."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

ft_t <- flextable(translog_model_table) %>%
  set_header_labels(
    Term      = "Variable",
    Estimate  = "Estimate",
    Std_Error = "Std. Error",
    t_value   = "t-value",
    p_value   = "p-value",
    Sig       = ""
  ) %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2E75B6") %>%
  color(part = "header", color = "white") %>%
  bg(i = 7, bg = "#FFF2CC") %>%
  align(j = 2:6, align = "center", part = "all") %>%
  autofit()

doc <- doc %>%
  body_add_par(
    paste0("Table 2: Translog price-QoS elasticity model. ",
           "Dependent variable: log per capita real consumption. ",
           "N = ", nobs(mT_bare), ". ",
           "Adj. R2 = ", round(r2(mT_bare)["adj.r2"], 4), ". ",
           "Yellow row = key coefficient [beta6]."),
    style = "Normal"
  ) %>%
  body_add_flextable(ft_t) %>%
  body_add_par("", style = "Normal") %>%
  body_add_par(
    paste0(
      "Key result: beta6 = ",
      round(coefs["ln_P_norm:ln_qos:cocoa_hh_v2"], 4),
      " (triple interaction). ",
      "A negative value means better network quality buffers the ",
      "price shock for cocoa farmers. ",
      "A positive value means amplification."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

# Section 3: Elasticity Table
doc <- doc %>%
  body_add_par(
    "3. Price Elasticity of Consumption at Key QoS Levels",
    style = "heading 1"
  ) %>%
  body_add_par(
    paste0(
      "Non-cocoa elasticity = beta1 + beta3 * ln(QoS). ",
      "Cocoa elasticity = (beta1 + beta4) + (beta3 + beta6) * ln(QoS). ",
      "Difference = pure cocoa price effect at each QoS level."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

ft_e <- flextable(elast_doc) %>%
  set_header_labels(
    Scenario            = "QoS Scenario",
    QoS_Index           = "QoS Index",
    NonCocoa_Elasticity = "Non-Cocoa Elasticity",
    Cocoa_Elasticity    = "Cocoa Elasticity",
    Difference          = "Difference"
  ) %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#2E75B6") %>%
  color(part = "header", color = "white") %>%
  bg(i = 1, bg = "#FCE4D6") %>%
  bg(i = 5, bg = "#E2EFDA") %>%
  align(j = 2:5, align = "center", part = "all") %>%
  autofit()

doc <- doc %>%
  body_add_par(
    paste0(
      "Table 3: Price elasticity at key QoS levels. ",
      "Red row = worst network (Western 2013, QoS = 0.338). ",
      "Green row = best network (Central 2017, QoS = 0.913)."
    ),
    style = "Normal"
  ) %>%
  body_add_flextable(ft_e) %>%
  body_add_par("", style = "Normal")

# Section 4: Elasticity Curve
doc <- doc %>%
  body_add_par(
    "4. Elasticity Curve by QoS Level",
    style = "heading 1"
  ) %>%
  body_add_par(
    paste0(
      "Figure 1 shows the price elasticity of consumption as a ",
      "continuous function of QoS for cocoa and non-cocoa households. ",
      "The gap between the two lines is the pure cocoa price effect."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal") %>%
  body_add_img(
    src    = temp_plot,
    width  = 6,
    height = 4
  ) %>%
  body_add_par(
    paste0(
      "Figure 1: Price elasticity of consumption by QoS level. ",
      "Simple translog — bare minimum specification. ",
      "Source: Author's estimation based on GLSS 6 and 7 ",
      "and NCA QoS monitoring reports 2010-2016."
    ),
    style = "Normal"
  ) %>%
  body_add_par("", style = "Normal")

# Section 5: Notes for Supervisor
doc <- doc %>%
  body_add_par(
    "5. Notes for Supervisor Meeting",
    style = "heading 1"
  ) %>%
  body_add_par(
    "Current specification",
    style = "heading 2"
  ) %>%
  body_add_par(
    paste0(
      "Both models are bare minimum specifications with no controls ",
      "and no fixed effects. This establishes the baseline before ",
      "adding complexity following supervisor approval."
    ),
    style = "Normal"
  ) %>%
  body_add_par(
    "Price normalisation",
    style = "heading 2"
  ) %>%
  body_add_par(
    paste0(
      "Price is normalised as P_tilde = P_mt / P_bar where P_bar = USD ",
      round(P_bar, 0),
      " per tonne (overall mean). ",
      "Question for supervisor: should P_bar be overall mean, ",
      "group mean (cocoa vs non-cocoa), or region mean?"
    ),
    style = "Normal"
  ) %>%
  body_add_par(
    "Questions pending supervisor approval",
    style = "heading 2"
  ) %>%
  body_add_par(
    paste0(
      "1. Which controls to add: household size, head age, education, rural? ",
      "2. Which fixed effects level: region or district? ",
      "3. Should QoS enter as continuous index or high/low dummy? ",
      "4. Price normalisation denominator: overall, group, or region mean?"
    ),
    style = "Normal"
  )

# Save document
output_path <- "D:/Thesis/Results/regression_results_supervisor.docx"
print(doc, target = output_path)

cat("\n=== WORD DOCUMENT SAVED ===\n")
cat("Location:", output_path, "\n")
cat("Contents:\n")
cat("  Table 1: Simple model results\n")
cat("  Table 2: Translog model results (corrected names)\n")
cat("  Table 3: Elasticity at 5 QoS levels\n")
cat("  Figure 1: Elasticity curve\n")
cat("  Section 5: Notes for supervisor\n")
cat("Fully editable in Microsoft Word.\n")

message("Done. Open: D:/Thesis/Results/regression_results_supervisor.docx")