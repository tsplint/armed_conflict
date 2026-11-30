#### Bootstrap week 10 Assignment ####

# load libraries
library(boot)
library(tidyverse)

# Load data
finaldata <- read.csv(
  "../armed_conflict/data/processed/final_data.csv",
  header = TRUE
)
# filter data to 2017
data2017 <- finaldata %>%
  filter(year == 2017)


# FIRST check table/statsitics matches with slide 4
data2017 %>%
  filter(!is.na(matmor)) %>%
  group_by(armed_conflict_lag1) %>%
  summarise(
    n = n(),
    median.maternal_mortality = median(matmor)
  )

obs.med.diff <- 
  median(data2017$matmor[
    data2017$armed_conflict_lag1 == 1], na.rm = TRUE) -
  median(data2017$matmor[
    data2017$armed_conflict_lag1 == 0], na.rm = TRUE)

obs.med.diff
# match so move onto assignment-- bootstrap of other mortaliies for the same year


## general bootstrap function
get_median_diff <- function(data, indices, outcome) {

  sample_data <- data[indices, ]

  group_meds <- tapply(
    sample_data[[outcome]],
    sample_data$armed_conflict_lag1,
    FUN = median
  )

  meddiff <- group_meds[2] - group_meds[1]

  return(meddiff)
}


##infant mortality bootstrap

#subset data to remove missing values
data2017_inf <- data2017 %>%
  filter(!is.na(infmor))

set.seed(2024)

boot_inf <- boot(
  data2017_inf,
  statistic = get_median_diff,
  strata = data2017_inf$armed_conflict_lag1,
  R = 1000,
  outcome = "infmor"
)

boot_inf

# infant mortality confidence intervals
boot.ci(
  boot_inf,
  conf = 0.95,
  type = c("basic", "perc", "bca")
)

## under 5 mortality bootstrap
#subset data to remove missing values
data2017_un5 <- data2017 %>%
  filter(!is.na(un5mor))

set.seed(2024)

boot_un5 <- boot(
  data2017_un5,
  statistic = get_median_diff,
  strata = data2017_un5$armed_conflict_lag1,
  R = 1000,
  outcome = "un5mor"
)

boot_un5

# Under 5 mortality confidence intervals
boot.ci(
  boot_un5,
  conf = 0.95,
  type = c("basic", "perc", "bca")
)

## neonatal mortality bootstrap

#subset to remove missing values
data2017_neo <- data2017 %>%
  filter(!is.na(neomor))

set.seed(2024)

boot_neo <- boot(
  data2017_neo,
  statistic = get_median_diff,
  strata = data2017_neo$armed_conflict_lag1,
  R = 1000,
  outcome = "neomor"
)

boot_neo

# neonatal mortality confidence intervals
boot.ci(
  boot_neo,
  conf = 0.95,
  type = c("basic", "perc", "bca")
)

## final results together

get_results <- function(bootout, outcome_name) {

  ci <- boot.ci(
    bootout,
    conf = 0.95,
    type = c("basic", "perc", "bca")
  )

  tibble(
    Outcome = outcome_name,
    Median_difference = as.numeric(bootout$t0),
    Bootstrap_SE = sd(bootout$t),

    Basic_lower = ci$basic[4],
    Basic_upper = ci$basic[5],

    Percentile_lower = ci$percent[4],
    Percentile_upper = ci$percent[5],

    BCa_lower = ci$bca[4],
    BCa_upper = ci$bca[5]
  )
}

results <- bind_rows(
  get_results(boot_inf, "Infant mortality"),
  get_results(boot_un5, "Under-five mortality"),
  get_results(boot_neo, "Neonatal mortality")
)

results

## Results in a table
final_table <- results %>%
  mutate(
    Basic_CI = sprintf(
      "(%.2f, %.2f)", Basic_lower, Basic_upper
    ),
    Percentile_CI = sprintf(
      "(%.2f, %.2f)", Percentile_lower, Percentile_upper
    ),
    BCa_CI = sprintf(
      "(%.2f, %.2f)", BCa_lower, BCa_upper
    )
  ) %>%
  select(
    Outcome,
    Median_difference,
    Bootstrap_SE,
    Basic_CI,
    Percentile_CI,
    BCa_CI
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

knitr::kable(
  final_table,
  col.names = c(
    "Mortality outcome",
    "Difference in medians",
    "Bootstrap SE",
    "Basic 95% CI",
    "Percentile 95% CI",
    "BCa 95% CI"
  ),
  caption = "Bootstrap estimates of differences in median mortality by armed conflict exposure in 2017"
)

## save table as pdf
# codex used to improve final table appearance

install.packages("gridExtra")
dir.create("outputs", showWarnings = FALSE, recursive = TRUE)

# Prepare column headings
pdf_table <- as.data.frame(final_table)

names(pdf_table) <- c(
  "Mortality\noutcome",
  "Difference\nin medians",
  "Bootstrap\nSE",
  "Basic\n95% CI",
  "Percentile\n95% CI",
  "BCa\n95% CI"
)

# Create table
table_plot <- gridExtra::tableGrob(
  pdf_table,
  rows = NULL,
  theme = gridExtra::ttheme_minimal(
    base_size = 10,
    colhead = list(
      fg_params = list(fontface = "bold"),
      bg_params = list(fill = "#E8EEF4", col = NA)
    )
  )
)

# Save as PDF
pdf(
  "outputs/Bootstrap_results.pdf",
  width = 12,
  height = 4
)

gridExtra::grid.arrange(
  table_plot,
  top = grid::textGrob(
    paste(
      "Bootstrap estimates of differences in median mortality",
      "by previous years armed conflict exposure in 2017",
      sep = "\n"
    ),
    gp = grid::gpar(fontsize = 12, fontface = "bold")
  )
)

dev.off()
