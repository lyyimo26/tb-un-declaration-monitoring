# Statistical analyses for main-text results
# Manuscript: UN Declaration on TB monitoring indicators

library(readxl)
library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(ggplot2)
library(scales)
library(patchwork)

# -------------------------------------------------------------------------
# 0. Paths and helper functions
# -------------------------------------------------------------------------

data_path <- "/Users/yili/Desktop/4/项目&课题/结核病/数据/associations.xlsx"
output_dir <- "/Users/yili/Documents/New project/tb_statistical_outputs"
figure_dir <- "/Users/yili/Documents/New project/analysis_outputs"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(figure_dir, showWarnings = FALSE, recursive = TRUE)

years_funding <- 2017:2024
analysis_year <- 2024

to_num <- function(x) {
  suppressWarnings(as.numeric(na_if(as.character(x), "")))
}

clean_country <- function(x) {
  x <- as.character(x)
  x[x == "C么te d'Ivoire"] <- "Côte d'Ivoire"
  x[x == "T眉rkiye"] <- "Türkiye"
  x[x == "Curaao"] <- "Curaçao"
  x
}

is_reported <- function(x) {
  !is.na(to_num(x))
}

median_iqr <- function(x) {
  x <- to_num(x)
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(tibble(n = 0, median = NA_real_, q1 = NA_real_, q3 = NA_real_))
  }
  tibble(
    n = length(x),
    median = median(x),
    q1 = as.numeric(quantile(x, 0.25, type = 7, names = FALSE)),
    q3 = as.numeric(quantile(x, 0.75, type = 7, names = FALSE))
  )
}

fmt_num <- function(x, digits = 2) {
  round(as.numeric(x), digits)
}

# -------------------------------------------------------------------------
# 1. Read data
# -------------------------------------------------------------------------

income <- read_excel(data_path, sheet = "收入分类") %>%
  mutate(country = clean_country(country)) %>%
  select(country, income_2024 = `2024`) %>%
  mutate(income_2024 = factor(income_2024, levels = c("L", "LM", "UM", "H"), ordered = TRUE))

treatment <- read_excel(data_path, sheet = "治疗覆盖率") %>%
  mutate(country = clean_country(country)) %>%
  filter(year == analysis_year) %>%
  transmute(country, iso2, iso3, iso_numeric, WHO_region = g_whoregion,
            treatment_coverage = to_num(c_cdr))

tpt <- read_excel(data_path, sheet = "预防性治疗覆盖率") %>%
  mutate(country = clean_country(country)) %>%
  filter(year == analysis_year) %>%
  transmute(country, tpt_coverage = to_num(coverageoftpt))

rapid <- read_excel(data_path, sheet = "快速诊断覆盖率") %>%
  mutate(country = clean_country(country)) %>%
  filter(year == analysis_year) %>%
  transmute(country, rapid_diagnostic_coverage = to_num(presumptive_ratio))

support_vars <- c(
  "min_agg_collab", "min_def_collab", "min_edu_collab", "min_fin_collab",
  "min_jus_collab", "min_lab_collab", "min_dev_collab", "min_tra_collab"
)

support <- read_excel(data_path, sheet = "提供防治支持和服务") %>%
  mutate(country = clean_country(country)) %>%
  filter(year == analysis_year) %>%
  mutate(across(all_of(support_vars), to_num),
         support_score = to_num(total)) %>%
  select(country, iso2, iso3, iso_numeric, WHO_region = g_whoregion,
         all_of(support_vars), support_score)

funding_long <- read_excel(data_path, sheet = "投入资金") %>%
  mutate(country = clean_country(country)) %>%
  filter(year %in% years_funding) %>%
  transmute(country, iso2, iso3, iso_numeric, WHO_region = g_whoregion, year,
            funding_all_budget_items = to_num(rcvd_tot),
            funding_operational_research_surveys = to_num(rcvd_orsrvy))

base_countries <- support %>%
  select(country, iso2, iso3, iso_numeric, WHO_region) %>%
  distinct()

analysis_2024 <- base_countries %>%
  left_join(treatment %>% select(country, treatment_coverage), by = "country") %>%
  left_join(tpt, by = "country") %>%
  left_join(rapid, by = "country") %>%
  left_join(support %>% select(country, support_score, all_of(support_vars)), by = "country") %>%
  left_join(funding_long %>% filter(year == analysis_year) %>%
              select(country, funding_all_budget_items, funding_operational_research_surveys),
            by = "country") %>%
  left_join(income, by = "country")

# -------------------------------------------------------------------------
# 2. Reporting coverage
# -------------------------------------------------------------------------

reporting_2024 <- tibble(
  indicator = c(
    "TB treatment coverage",
    "TB preventive treatment coverage",
    "rapid diagnostic testing coverage for TB",
    "TB prevention and care support and services"
  ),
  reported_n = c(
    sum(is_reported(analysis_2024$treatment_coverage)),
    sum(is_reported(analysis_2024$tpt_coverage)),
    sum(is_reported(analysis_2024$rapid_diagnostic_coverage)),
    sum(is_reported(analysis_2024$support_score))
  ),
  total_n = nrow(analysis_2024)
) %>%
  mutate(reported_pct = reported_n / total_n * 100)

funding_reporting_by_year <- funding_long %>%
  group_by(year) %>%
  summarise(
    total_countries = n_distinct(country),
    funding_all_budget_items_reported_n = sum(!is.na(funding_all_budget_items)),
    funding_all_budget_items_reported_pct = funding_all_budget_items_reported_n / nrow(base_countries) * 100,
    funding_operational_research_surveys_reported_n = sum(!is.na(funding_operational_research_surveys)),
    funding_operational_research_surveys_reported_pct = funding_operational_research_surveys_reported_n / nrow(base_countries) * 100,
    .groups = "drop"
  )

write_csv(reporting_2024, file.path(output_dir, "01_reporting_coverage_2024.csv"))
write_csv(funding_reporting_by_year, file.path(output_dir, "02_funding_reporting_by_year.csv"))

# -------------------------------------------------------------------------
# 3. Public reporting gaps by country or territory
# -------------------------------------------------------------------------

funding_missing_counts <- funding_long %>%
  group_by(country) %>%
  summarise(
    missing_funding_all_budget_items_n = sum(is.na(funding_all_budget_items)),
    missing_funding_operational_research_surveys_n = sum(is.na(funding_operational_research_surveys)),
    .groups = "drop"
  )

support_gap <- support %>%
  mutate(
    support_missing_public_reporting = if_else(
      if_any(all_of(support_vars), ~ .x %in% c(5, 6) | is.na(.x)) | is.na(support_score),
      1L, 0L
    )
  ) %>%
  select(country, support_missing_public_reporting)

public_reporting_gaps <- analysis_2024 %>%
  transmute(
    country, WHO_region,
    missing_treatment_coverage = as.integer(is.na(treatment_coverage)),
    missing_tpt_coverage = as.integer(is.na(tpt_coverage)),
    missing_rapid_diagnostic_coverage = as.integer(is.na(rapid_diagnostic_coverage))
  ) %>%
  left_join(support_gap, by = "country") %>%
  left_join(funding_missing_counts, by = "country") %>%
  mutate(
    across(starts_with("missing_"), ~ replace_na(.x, 0L)),
    missing_n = missing_treatment_coverage +
      missing_tpt_coverage +
      missing_rapid_diagnostic_coverage +
      support_missing_public_reporting +
      missing_funding_all_budget_items_n +
      missing_funding_operational_research_surveys_n,
    total_applicable_n = 4 + length(years_funding) * 2,
    missing_prop = missing_n / total_applicable_n
  ) %>%
  arrange(desc(missing_n), country)

write_csv(public_reporting_gaps, file.path(output_dir, "03_public_reporting_gaps_by_country.csv"))
write_csv(slice_head(public_reporting_gaps, n = 20), file.path(output_dir, "04_public_reporting_gaps_top20.csv"))

# -------------------------------------------------------------------------
# 4. Target achievement and funding gaps
# -------------------------------------------------------------------------

target_achievement <- tibble(
  indicator = c(
    "TB treatment coverage",
    "TB preventive treatment coverage",
    "rapid diagnostic testing coverage for TB",
    "TB prevention and care support and services"
  ),
  reported_n = c(
    sum(!is.na(analysis_2024$treatment_coverage)),
    sum(!is.na(analysis_2024$tpt_coverage)),
    sum(!is.na(analysis_2024$rapid_diagnostic_coverage)),
    sum(!is.na(analysis_2024$support_score))
  ),
  target_definition = c(">=90%", ">=90%", ">=100%", "all eight non-health sectors engaged"),
  achieved_n = c(
    sum(analysis_2024$treatment_coverage >= 90, na.rm = TRUE),
    sum(analysis_2024$tpt_coverage >= 90, na.rm = TRUE),
    sum(analysis_2024$rapid_diagnostic_coverage >= 100, na.rm = TRUE),
    sum(analysis_2024$support_score == 8, na.rm = TRUE)
  )
) %>%
  mutate(achieved_among_reported_pct = achieved_n / reported_n * 100)

target_achievement_by_region <- analysis_2024 %>%
  group_by(WHO_region) %>%
  summarise(
    treatment_reported_n = sum(!is.na(treatment_coverage)),
    treatment_target_n = sum(treatment_coverage >= 90, na.rm = TRUE),
    tpt_reported_n = sum(!is.na(tpt_coverage)),
    tpt_target_n = sum(tpt_coverage >= 90, na.rm = TRUE),
    rapid_reported_n = sum(!is.na(rapid_diagnostic_coverage)),
    rapid_target_n = sum(rapid_diagnostic_coverage >= 100, na.rm = TRUE),
    support_reported_n = sum(!is.na(support_score)),
    support_all_8_sectors_n = sum(support_score == 8, na.rm = TRUE),
    .groups = "drop"
  )

funding_2024 <- funding_long %>% filter(year == analysis_year)

funding_gap <- tibble(
  indicator = c(
    "funding received for all budget line items",
    "funding received for all budget line items",
    "funding received for operational research and surveys"
  ),
  target_year = c(2027, 2030, 2027),
  target_usd = c(22e9, 35e9, 5e9),
  funding_2024_usd = c(
    sum(funding_2024$funding_all_budget_items, na.rm = TRUE),
    sum(funding_2024$funding_all_budget_items, na.rm = TRUE),
    sum(funding_2024$funding_operational_research_surveys, na.rm = TRUE)
  )
) %>%
  mutate(
    gap_usd = target_usd - funding_2024_usd,
    target_covered_pct = funding_2024_usd / target_usd * 100
  )

research_funding_by_region <- funding_2024 %>%
  group_by(WHO_region) %>%
  summarise(
    funding_operational_research_surveys_usd = sum(funding_operational_research_surveys, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(pct_global = funding_operational_research_surveys_usd /
           sum(funding_operational_research_surveys_usd) * 100)

write_csv(target_achievement, file.path(output_dir, "05_target_achievement_overall.csv"))
write_csv(target_achievement_by_region, file.path(output_dir, "06_target_achievement_by_region.csv"))
write_csv(funding_gap, file.path(output_dir, "07_funding_gaps.csv"))
write_csv(research_funding_by_region, file.path(output_dir, "08_research_funding_by_region_2024.csv"))

# -------------------------------------------------------------------------
# 5. Income classification analyses
# -------------------------------------------------------------------------

income_analysis <- analysis_2024 %>%
  filter(!is.na(income_2024)) %>%
  mutate(
    income_rank = as.integer(income_2024),
    income_label = recode(as.character(income_2024),
                          "L" = "low-income",
                          "LM" = "lower-middle-income",
                          "UM" = "upper-middle-income",
                          "H" = "high-income")
  )

indicator_map <- tibble(
  indicator = c(
    "TB treatment coverage",
    "TB preventive treatment coverage",
    "rapid diagnostic testing coverage for TB",
    "TB prevention and care support and services",
    "total funding received for all budget line items",
    "funding received for operational research and surveys"
  ),
  variable = c(
    "treatment_coverage",
    "tpt_coverage",
    "rapid_diagnostic_coverage",
    "support_score",
    "funding_all_budget_items",
    "funding_operational_research_surveys"
  )
)

income_median_iqr <- map2_dfr(indicator_map$indicator, indicator_map$variable, function(ind, v) {
  income_analysis %>%
    transmute(income_2024, income_label, value = .[[v]]) %>%
    group_by(income_2024, income_label) %>%
    summarise(median_iqr(value), .groups = "drop") %>%
    mutate(indicator = ind, variable = v, .before = 1)
})

kruskal_results <- map2_dfr(indicator_map$indicator, indicator_map$variable, function(ind, v) {
  dat <- income_analysis %>%
    transmute(income_2024, value = .[[v]]) %>%
    filter(!is.na(value), !is.na(income_2024))
  if (n_distinct(dat$income_2024) < 2) {
    return(tibble(indicator = ind, variable = v, H = NA_real_, df = NA_real_, p_value = NA_real_))
  }
  kt <- kruskal.test(value ~ income_2024, data = dat)
  tibble(indicator = ind, variable = v,
         H = unname(kt$statistic), df = unname(kt$parameter), p_value = kt$p.value)
})

spearman_results <- kruskal_results %>%
  filter(!is.na(p_value), p_value < 0.05) %>%
  select(indicator, variable) %>%
  pmap_dfr(function(indicator, variable) {
    dat <- income_analysis %>%
      transmute(income_rank, value = .[[variable]]) %>%
      filter(!is.na(value), !is.na(income_rank))
    ct <- suppressWarnings(cor.test(dat$income_rank, dat$value, method = "spearman", exact = FALSE))
    tibble(indicator = indicator, variable = variable,
           rho = unname(ct$estimate), p_value_spearman = ct$p.value, n = nrow(dat))
  })

write_csv(income_median_iqr, file.path(output_dir, "09_income_group_median_iqr.csv"))
write_csv(kruskal_results, file.path(output_dir, "10_kruskal_wallis_results.csv"))
write_csv(spearman_results, file.path(output_dir, "11_spearman_results_for_significant_kruskal.csv"))

# -------------------------------------------------------------------------
# 6. Composite TB target completion score
# -------------------------------------------------------------------------

composite_scores <- analysis_2024 %>%
  filter(
    !is.na(treatment_coverage),
    !is.na(tpt_coverage),
    !is.na(rapid_diagnostic_coverage),
    !is.na(support_score)
  ) %>%
  mutate(
    treatment_score = pmin(treatment_coverage / 90, 1),
    tpt_score = pmin(tpt_coverage / 90, 1),
    rapid_diagnostic_score = pmin(rapid_diagnostic_coverage / 100, 1),
    support_score_standardised = support_score / 8,
    composite_target_completion_score = rowMeans(
      pick(treatment_score, tpt_score, rapid_diagnostic_score, support_score_standardised),
      na.rm = FALSE
    )
  ) %>%
  select(
    country, WHO_region, income_2024,
    treatment_coverage, tpt_coverage, rapid_diagnostic_coverage, support_score,
    treatment_score, tpt_score, rapid_diagnostic_score, support_score_standardised,
    composite_target_completion_score
  ) %>%
  arrange(desc(composite_target_completion_score), country)

composite_summary <- composite_scores %>%
  summarise(
    complete_data_n = n(),
    mean_composite_score = mean(composite_target_completion_score),
    median_composite_score = median(composite_target_completion_score),
    min_composite_score = min(composite_target_completion_score),
    max_composite_score = max(composite_target_completion_score)
  )

write_csv(composite_scores, file.path(output_dir, "12_composite_target_completion_scores.csv"))
write_csv(composite_summary, file.path(output_dir, "13_composite_target_completion_summary.csv"))

# -------------------------------------------------------------------------
# 7. Figure 4: income classification analyses
# -------------------------------------------------------------------------

# Figure 4 uses the same 2024 cross-sectional data as the statistical analyses
# above. Funding panels are plotted on the original linear scale; no log
# transformation is applied.

income_cols <- c("L" = "#E69F00", "LM" = "#56B4E9", "UM" = "#009E73", "H" = "#F0E442")

figure4_kw_data <- analysis_2024 %>%
  filter(!is.na(income_2024)) %>%
  select(
    country,
    Income_Ordered = income_2024,
    c_cdr = treatment_coverage,
    coverageoftpt = tpt_coverage,
    presumptive_ratio = rapid_diagnostic_coverage,
    total = support_score,
    rcvd_tot = funding_all_budget_items,
    rcvd_orsrvy = funding_operational_research_surveys
  ) %>%
  pivot_longer(
    cols = c(c_cdr, presumptive_ratio, rcvd_tot, coverageoftpt, total, rcvd_orsrvy),
    names_to = "Variable",
    values_to = "Value"
  ) %>%
  filter(!is.na(Value)) %>%
  mutate(
    Variable = factor(
      Variable,
      levels = c("c_cdr", "presumptive_ratio", "rcvd_tot",
                 "coverageoftpt", "total", "rcvd_orsrvy"),
      labels = c(
        "a  TB Treatment Coverage",
        "b  Rapid Diagnostic Coverage",
        "c  Total TB Funding",
        "d  Preventive Treatment Coverage",
        "e  Support & Services Score",
        "f  TB Research Funding"
      )
    )
  )

figure4_kw_labels <- figure4_kw_data %>%
  group_by(Variable) %>%
  summarise(
    H = unname(kruskal.test(Value ~ Income_Ordered)$statistic),
    p_value = kruskal.test(Value ~ Income_Ordered)$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    p_text = if_else(p_value < 0.001, "< 0.001", sprintf("= %.3f", p_value)),
    label_text = sprintf("H = %.2f, p %s", H, p_text)
  )

figure4_corr_data <- analysis_2024 %>%
  filter(!is.na(income_2024)) %>%
  mutate(income_rank = as.integer(income_2024)) %>%
  select(
    country,
    Income_Ordered = income_2024,
    Income_num = income_rank,
    c_cdr = treatment_coverage,
    total = support_score,
    rcvd_tot = funding_all_budget_items
  ) %>%
  pivot_longer(cols = c(c_cdr, total, rcvd_tot), names_to = "Variable", values_to = "Value") %>%
  filter(!is.na(Value)) %>%
  mutate(
    Variable = factor(
      Variable,
      levels = c("c_cdr", "total", "rcvd_tot"),
      labels = c(
        "g  TB Treatment Coverage",
        "h  Support & Services Score",
        "i  Total TB Funding"
      )
    )
  )

figure4_spearman_labels <- figure4_corr_data %>%
  group_by(Variable) %>%
  summarise(
    rho = unname(cor.test(Income_num, Value, method = "spearman", exact = FALSE)$estimate),
    p_value = cor.test(Income_num, Value, method = "spearman", exact = FALSE)$p.value,
    .groups = "drop"
  ) %>%
  mutate(
    p_text = if_else(p_value < 0.001, "< 0.001", sprintf("= %.3f", p_value)),
    label_text = sprintf("\u03c1 = %.2f, p %s", rho, p_text)
  )

figure4_kw_plot <- ggplot(figure4_kw_data, aes(x = Income_Ordered, y = Value, fill = Income_Ordered)) +
  geom_boxplot(alpha = 0.82, outlier.shape = NA, linewidth = 0.45) +
  geom_jitter(width = 0.18, size = 1.15, alpha = 0.62, color = "black", stroke = 0) +
  facet_wrap(~ Variable, scales = "free", ncol = 3) +
  scale_fill_manual(values = income_cols) +
  scale_y_continuous(labels = label_comma()) +
  labs(x = "Income Classification", y = "Indicator Value", fill = "Income Group") +
  geom_text(
    data = figure4_kw_labels,
    aes(x = 0.55, y = Inf, label = label_text),
    inherit.aes = FALSE,
    hjust = 0,
    vjust = 1.65,
    size = 3.3,
    color = "black"
  ) +
  theme_classic(base_size = 11, base_family = "Helvetica") +
  theme(
    axis.text = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 10.5, face = "bold", margin = margin(t = 6)),
    axis.title.y = element_text(size = 11, face = "bold"),
    axis.line = element_line(color = "black", linewidth = 0.55),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    strip.background = element_blank(),
    strip.text = element_text(size = 11, face = "bold", hjust = 0),
    legend.position = "right",
    legend.title = element_text(size = 10.5, face = "bold"),
    legend.text = element_text(size = 10),
    panel.spacing.x = unit(7, "mm"),
    panel.spacing.y = unit(10, "mm")
  )

figure4_corr_plot <- ggplot(figure4_corr_data, aes(x = Income_num, y = Value)) +
  geom_jitter(
    aes(fill = Income_Ordered),
    width = 0.12,
    size = 1.25,
    alpha = 0.65,
    shape = 21,
    color = "black",
    stroke = 0.2
  ) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 0.55, color = "black", fill = "grey80") +
  facet_wrap(~ Variable, scales = "free", ncol = 3) +
  scale_x_continuous(breaks = 1:4, labels = c("L", "LM", "UM", "H")) +
  scale_y_continuous(labels = label_comma()) +
  scale_fill_manual(values = income_cols) +
  labs(x = "Income Classification", y = "Indicator Value", fill = "Income Group") +
  geom_text(
    data = figure4_spearman_labels,
    aes(x = 1, y = Inf, label = label_text),
    inherit.aes = FALSE,
    hjust = 0,
    vjust = 1.65,
    size = 3.3,
    color = "black"
  ) +
  theme_classic(base_size = 11, base_family = "Helvetica") +
  theme(
    axis.text = element_text(size = 10, color = "black"),
    axis.title.x = element_text(size = 10.5, face = "bold", margin = margin(t = 6)),
    axis.title.y = element_text(size = 11, face = "bold"),
    axis.line = element_line(color = "black", linewidth = 0.55),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    strip.background = element_blank(),
    strip.text = element_text(size = 11, face = "bold", hjust = 0),
    legend.position = "right",
    legend.title = element_text(size = 10.5, face = "bold"),
    legend.text = element_text(size = 10),
    panel.spacing.x = unit(7, "mm"),
    panel.spacing.y = unit(10, "mm")
  ) +
  guides(fill = "none")

figure4_plot <- figure4_kw_plot / figure4_corr_plot +
  plot_layout(heights = c(2.1, 1)) &
  theme(
    legend.position = "right",
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10)
  )

write_csv(figure4_kw_labels, file.path(output_dir, "14_figure4_kruskal_labels.csv"))
write_csv(figure4_spearman_labels, file.path(output_dir, "15_figure4_spearman_labels.csv"))
ggsave(
  file.path(figure_dir, "figure_income_association_2024_linear.tiff"),
  figure4_plot,
  width = 14,
  height = 12,
  dpi = 300,
  compression = "lzw"
)

# -------------------------------------------------------------------------
# 8. Console summary for manuscript checking
# -------------------------------------------------------------------------

cat("\nReporting coverage in 2024\n")
print(reporting_2024)

cat("\nFunding reporting by year\n")
print(funding_reporting_by_year)

cat("\nTarget achievement\n")
print(target_achievement)

cat("\nFunding gaps\n")
print(funding_gap %>% mutate(across(ends_with("_usd"), ~ .x / 1e9)))

cat("\nKruskal-Wallis results\n")
print(kruskal_results)

cat("\nSpearman results for indicators with significant Kruskal-Wallis tests\n")
print(spearman_results)

cat("\nComposite score summary\n")
print(composite_summary)

cat("\nOutputs written to: ", output_dir, "\n", sep = "")
