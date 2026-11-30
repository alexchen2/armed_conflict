library(boot)
library(tidyverse)
library(readr)
library(xtable)
library(texreg)
library(here)

# Import preprocessed data from previous assignments
conflict <- read.csv(here("data", "processed", "final_data.csv"), header = TRUE)

# Quick check of summary statistics
conflict2017 <- conflict %>% filter(year == 2017, !is.na(matmor))
med_summary <- conflict2017 %>%
  group_by(had_conflict) %>%
  summarise(
    n = n(),
    median.matmor = median(matmor, na.rm = T),
    median.infmor = median(infmor, na.rm = T),
    median.neomor = median(neomor, na.rm = T),
    median.un5mor = median(un5mor, na.rm = T)
  )
med_summary

obs.med.diff <- med_summary %>%
  summarize(across(3:6, \(x) x[2] - x[1])) 
obs.med.diff

## Bootstrap implementation for all mortality variables
boot_ci_mortality <- list()

# Median difference function
get_median_diff <- function(data, indices, mortality_col) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data[[mortality_col]], sample_data$had_conflict, FUN = \(x) median(x, na.rm = T))
  meddiff <- group_meds[2] - group_meds[1]

  return(meddiff)
}

# For each mortality variable, perform bootstrap with B=1000 and calculate CIs; 
# then store CI return output in list "boot_ci_mortality"
for (col in c("matmor", "infmor", "neomor", "un5mor")) {
  set.seed(2024)
  bootout <- boot(
    conflict2017, 
    statistic = \(data, indices) get_median_diff(data, indices, col), 
    strata = conflict2017$had_conflict, 
    R = 1000
  ) 

  bootout_ci <- boot.ci(boot.out = bootout, conf = 0.95, type = c("basic", "perc", "bca"))
  boot_ci_mortality[[col]] <- bootout_ci
}

# Create dataframe from boot_ci list, to output to table later
boot_ci_df <- data.frame(
  mortality_type = c("Maternal Mortality", "Infant Mortality", "Neonatal Mortality", "Under-5 Mortality"),
  basic_ci = sapply(boot_ci_mortality, \(x) sprintf("(%.1f, %.1f)", x$basic[,4], x$basic[,5])),
  percentile_ci = sapply(boot_ci_mortality, \(x) sprintf("(%.1f, %.1f)", x$percent[,4], x$percent[,5])),
  bca_ci = sapply(boot_ci_mortality, \(x) sprintf("(%.1f, %.1f)", x$bca[,4], x$bca[,5]))
)
rownames(boot_ci_df) <- NULL
boot_ci_df

xt <- xtable(
  boot_ci_df,
  caption = "95% Bootstrap CIs for Difference in Medians between Armed Conflict Strata, Among Recorded Mortality in 2017",
  digits = 3
)
print(
  xt, 
  type="html", 
  file="reports/table06_median_diff_bootstrap.html",
  include.rownames = FALSE,
  caption.placement = "top",
  html.table.attributes = 'class="grayGridTable"'
)
