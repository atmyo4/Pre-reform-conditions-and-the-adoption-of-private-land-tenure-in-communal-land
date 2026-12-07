library(readxl)
library(dplyr)
library(tidyr)
library(writexl)
library(ggplot2)

# ---------------------------------------------------------------
# Distribution diagnostics for every numeric variable in
# MasterDataset.xlsx's DataRaw sheet: skewness, a normality test
# (Shapiro-Wilk), and whether a log transform would help.
#
# Decision rule:
#   - constant (1 unique value)   -> no transform (nothing to do)
#   - binary (2 unique values)    -> no transform (log of a 0/1 flag
#                                     is meaningless)
#   - any value <= 0              -> can't log directly; flagged as
#                                     "contains zeros" (log1p is an
#                                     option) or "contains negatives"
#                                     (can't log at all)
#   - otherwise: compute skewness and Shapiro-Wilk p-value on both
#     the raw variable and log(x), and recommend log only if it
#     cuts |skewness| by at least 30% (an arbitrary but standard
#     threshold - a small skewness reduction isn't worth the loss
#     of interpretability of a log scale)
#
# Shapiro-Wilk: p > .05 means "can't reject normal" (normal_* =
# TRUE); it's a formal test, skewness is the more informative
# number for deciding on a transform since Shapiro is sensitive to
# any departure from normality, not just skew (e.g. it'll flag a
# binary variable as non-normal too, which no transform fixes).
# ---------------------------------------------------------------

base_dir <- "~/Desktop/Duke/FALL 2026/ThePoliticalEconomyInst/Paper/Datasets"
data_raw <- read_excel(file.path(base_dir, "MasterDataset.xlsx"), sheet = "DataRaw")

num_vars <- data_raw %>% select(-mun_code, -municipio) %>% select(where(is.numeric))

skewness <- function(x) {
  n <- length(x)
  m <- mean(x)
  s <- sqrt(sum((x - m)^2) / n)
  (sum((x - m)^3) / n) / s^3
}

safe_shapiro_p <- function(x) {
  if (length(x) < 3 || length(x) > 5000 || length(unique(x)) < 3) return(NA_real_)
  tryCatch(shapiro.test(x)$p.value, error = function(e) NA_real_)
}

diagnose_var <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  n_unique <- length(unique(x))

  skew_raw <- if (n_unique > 2) skewness(x) else NA_real_
  shapiro_p_raw <- safe_shapiro_p(x)

  can_log <- n_unique > 2 && all(x > 0)
  skew_log <- NA_real_; shapiro_p_log <- NA_real_
  if (can_log) {
    xl <- log(x)
    skew_log <- skewness(xl)
    shapiro_p_log <- safe_shapiro_p(xl)
  }

  recommendation <- case_when(
    n_unique == 1 ~ "constant - no transform",
    n_unique == 2 ~ "binary - no transform",
    abs(skew_raw) <= 0.5 ~ "roughly symmetric - no transform needed",
    any(x < 0) ~ "contains negatives - cannot log",
    any(x == 0) ~ "contains zeros - log1p if needed",
    !is.na(skew_log) & abs(skew_log) <= abs(skew_raw) * 0.7 ~ "log recommended (cuts |skewness|)",
    TRUE ~ "skewed, but log doesn't help enough - consider another transform"
  )

  tibble(
    n = n, n_unique = n_unique,
    min = min(x), max = max(x), mean = mean(x), sd = sd(x),
    skewness_raw = skew_raw,
    shapiro_p_raw = shapiro_p_raw,
    normal_raw = if (is.na(shapiro_p_raw)) NA else shapiro_p_raw > 0.05,
    skewness_log = skew_log,
    shapiro_p_log = shapiro_p_log,
    normal_log = if (is.na(shapiro_p_log)) NA else shapiro_p_log > 0.05,
    recommendation = recommendation
  )
}

results <- bind_rows(lapply(num_vars, diagnose_var)) %>%
  mutate(variable = names(num_vars), .before = 1) %>%
  mutate(across(where(is.numeric), ~ round(., 3)))

cat("Recommendation counts:\n")
print(table(results$recommendation))

out_dir <- base_dir
write_xlsx(list(Diagnostics = results), path = file.path(out_dir, "DistributionDiagnostics_DataRaw.xlsx"))
cat("\nSaved:", file.path(out_dir, "DistributionDiagnostics_DataRaw.xlsx"), "\n")

# ---- Histogram grid (visual check) -------------------------------
plot_df <- num_vars %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  filter(!is.na(value))

p <- ggplot(plot_df, aes(value)) +
  geom_histogram(bins = 20, fill = "#4575B4", color = "white") +
  facet_wrap(~variable, scales = "free", ncol = 5) +
  theme_minimal(base_size = 8) +
  theme(strip.text = element_text(size = 7)) +
  labs(title = "MasterDataset DataRaw: variable distributions", x = NULL, y = NULL)

n_vars <- ncol(num_vars)
n_rows <- ceiling(n_vars / 5)
ggsave(file.path(out_dir, "DistributionHistograms_DataRaw.png"), p,
       width = 14, height = max(8, 2.2 * n_rows), dpi = 150, limitsize = FALSE)
cat("Saved:", file.path(out_dir, "DistributionHistograms_DataRaw.png"), "\n")
