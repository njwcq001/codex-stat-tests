#!/usr/bin/env Rscript

# ================================================================
# Robust repeated-measures MANOVA for noun phrase length data
# ================================================================
# This script reads the Excel file "合集（含ID版本）.xlsx" located in the
# current working directory, reshapes the data to long format, and
# performs a robust repeated-measures MANOVA using the MANOVA.RM
# package. Descriptive statistics and data structure information are
# also provided for reference.
# ================================================================

# -----------------------------
# 1. Load or install packages
# -----------------------------
required_packages <- c("readxl", "dplyr", "tidyr", "MANOVA.RM")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org", dependencies = TRUE)
  }
  library(pkg, character.only = TRUE)
}

# -----------------------------
# 2. Read the Excel file (wide format)
# -----------------------------
# Ensure the Excel file is in the working directory before running.
dat_wide <- readxl::read_excel("合集（含ID版本）.xlsx")

# Harmonise the subject identifier column to "id" so the RM() call
# can locate it regardless of the original capitalisation.
if (!"id" %in% names(dat_wide)) {
  candidate_id <- names(dat_wide)[tolower(names(dat_wide)) == "id"]
  if (length(candidate_id) == 0L) {
    stop("No subject identifier column named 'id' (any case) was found in the dataset.")
  }
  dat_wide <- dplyr::rename(dat_wide, id = dplyr::all_of(candidate_id[1]))
}

# Inspect the first few rows (optional, uncomment if needed)
# print(head(dat_wide))

# -----------------------------
# 3. Convert grouping variables to factors
# -----------------------------
dat_wide <- dat_wide %>%
  dplyr::mutate(
    id = factor(id),
    group = factor(group),
    topic = factor(topic)
  )

# -----------------------------
# 4. Reshape data to long format
# -----------------------------
phrase_levels <- c("Prenominal", "Postnominal", "Mixed", "Clausal")

dat_long <- dat_wide %>%
  tidyr::pivot_longer(
    cols = dplyr::all_of(phrase_levels),
    names_to = "phrase_type",
    values_to = "NP_length"
  ) %>%
  dplyr::mutate(
    phrase_type = factor(phrase_type, levels = phrase_levels),
    NP_length = as.numeric(NP_length)
  )

# -----------------------------
# 5. Robust repeated-measures MANOVA using MANOVA.RM
# -----------------------------
set.seed(123)
res_rm <- MANOVA.RM::RM(
  NP_length ~ group * topic * phrase_type,
  data = dat_long,
  subject = "id",
  within = "phrase_type",
  iter = 10000,
  resampling = "paramBS"
)

# -----------------------------
# 6. Print full summary of the results
# -----------------------------
print(summary(res_rm))

# -----------------------------
# 7. Optional diagnostics and descriptive statistics
# -----------------------------
# Display structure of the long-format data
cat("\nStructure of long-format data (dat_long):\n")
str(dat_long)

# Compute descriptive statistics (mean and SD) by group, topic, and phrase type
cat("\nDescriptive statistics for NP_length by group, topic, and phrase_type:\n")
descriptive_stats <- dat_long %>%
  dplyr::group_by(group, topic, phrase_type) %>%
  dplyr::summarise(
    mean_NP_length = mean(NP_length, na.rm = TRUE),
    sd_NP_length = sd(NP_length, na.rm = TRUE),
    n = dplyr::n(),
    .groups = "drop"
  )
print(descriptive_stats)

