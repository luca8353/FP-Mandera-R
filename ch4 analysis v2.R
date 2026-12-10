# Chapter Four Family Planning Analysis Script
# This version writes a Word report step by step and shows each crosstab with its chi-square result.

packages <- c("tidyverse", "officer")
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

if (!requireNamespace("logistf", quietly = TRUE)) {
  install.packages("logistf")
}
library(logistf)

project_dir <- getwd()
data_path <- "C:/Users/Luke/Downloads/Mandera project/FieldData.csv"
output_path <- "C:/Users/Luke/Downloads/Mandera project"

# -----------------------------------------------------------------------------
# Data preparation
# -----------------------------------------------------------------------------
load_and_prepare_data <- function(file_path) {
  df_raw <- read_csv(file_path, show_col_types = FALSE)
  df <- df_raw
  
  binary_mapping <- list(
    language_barrier = list(pos = "Barrier present", neg = "No barrier"),
    cultural_stigma = list(pos = "Stigma reported", neg = "No stigma"),
    access_to_info = list(pos = "Limited access", neg = "Good access"),
    info_quality = list(pos = "Low quality", neg = "High quality"),
    interpersonal_channel = list(pos = "Interpersonal (HCP/CHV)", neg = "Other channels"),
    radio_exposure = list(pos = "Regular listener", neg = "Non-listener"),
    community_meeting = list(pos = "Attended", neg = "Never attended"),
    two_way_comm = list(pos = "Interactive counselling", neg = "One-way lecture"),
    side_effect_counsel = list(pos = "Warned", neg = "Not warned"),
    culturally_sensitive_msg = list(pos = "Culturally sensitive", neg = "Generic/insensitive"),
    spousal_support = list(pos = "Partner supports FP", neg = "Partner opposes/neutral"),
    couple_communication = list(pos = "Discusses FP with spouse", neg = "Does not discuss"),
    religious_leader_support = list(pos = "Leader supports FP", neg = "No leader support")
  )
  
  for (col in names(binary_mapping)) {
    if (col %in% names(df)) {
      vals <- str_trim(as.character(df[[col]]))
      df[[col]] <- ifelse(vals %in% binary_mapping[[col]]$pos, 1,
                          ifelse(vals %in% binary_mapping[[col]]$neg, 0, NA))
    }
  }
  
  df$y <- ifelse(tolower(str_trim(as.character(df$fp_uptake))) == "yes", 1,
                 ifelse(tolower(str_trim(as.character(df$fp_uptake))) == "no", 0, NA))
  
  df <- df %>% filter(!is.na(y))
  return(df)
}

# -----------------------------------------------------------------------------
# Formatting helpers
# -----------------------------------------------------------------------------
format_p <- function(p) {
  if (is.na(p)) return("NA")
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}

format_or <- function(or_val) {
  if (is.na(or_val)) return("NA")
  sprintf("%.2f", or_val)
}

format_ci <- function(lo, hi) {
  if (is.na(lo) || is.na(hi)) return("NA")
  sprintf("[%.2f, %.2f]", lo, hi)
}

# -----------------------------------------------------------------------------
# Statistical helpers
# -----------------------------------------------------------------------------
get_or_ci <- function(beta, se) {
  list(
    or = exp(beta),
    ci_lower = exp(beta - 1.96 * se),
    ci_upper = exp(beta + 1.96 * se)
  )
}

run_logistic <- function(x, y) {
  dat <- data.frame(y = as.numeric(y), x = as.numeric(x))
  fit <- glm(y ~ x, family = binomial(link = "logit"), data = dat)
  b <- coef(fit)[2]
  s <- sqrt(diag(vcov(fit)))[2]
  ci <- get_or_ci(b, s)
  
  fit_firth <- tryCatch(logistf::logistf(y ~ x, data = dat), error = function(e) NULL)
  if (!is.null(fit_firth)) {
    fb <- coef(fit_firth)[2]
    fs <- sqrt(diag(vcov(fit_firth)))[2]
    fci <- get_or_ci(fb, fs)
    return(list(
      mle_or = exp(b),
      mle_ci = c(exp(b - 1.96 * s), exp(b + 1.96 * s)),
      firth_or = exp(fb),
      firth_ci = c(exp(fb - 1.96 * fs), exp(fb + 1.96 * fs))
    ))
  }
  
  list(
    mle_or = exp(b),
    mle_ci = c(exp(b - 1.96 * s), exp(b + 1.96 * s)),
    firth_or = NA_real_,
    firth_ci = c(NA_real_, NA_real_)
  )
}

# -----------------------------------------------------------------------------
# Build results tables
# -----------------------------------------------------------------------------
build_results <- function(df) {
  y <- df$y
  n <- nrow(df)
  yes_count <- sum(y, na.rm = TRUE)
  no_count <- n - yes_count
  
  sample_table <- data.frame(
    Characteristic = c(
      "Age group", "Age group", "Age group", "Age group", "Age group",
      "Education", "Education", "Education",
      "Marital status", "Marital status", "Marital status",
      "Religion", "Employment", "Employment",
      "Outcome", "Outcome"
    ),
    Category = c(
      "15-20", "21-26", "27-32", "33-38", "Over 38",
      "No formal education", "Primary education", "Secondary and above",
      "Married", "Single", "Widowed/Divorced",
      "Muslim",
      "Homemaker/Informal", "Formally employed",
      "Yes (FP uptake)", "No (FP uptake)"
    ),
    n = c(
      sum(df$age_group == "15-20", na.rm = TRUE),
      sum(df$age_group == "21-26", na.rm = TRUE),
      sum(df$age_group == "27-32", na.rm = TRUE),
      sum(df$age_group == "33-38", na.rm = TRUE),
      sum(df$age_group == "Over 38", na.rm = TRUE),
      sum(df$education == "No formal education", na.rm = TRUE),
      sum(df$education == "Primary education", na.rm = TRUE),
      sum(df$education == "Secondary and above", na.rm = TRUE),
      sum(df$marital_status == "Married", na.rm = TRUE),
      sum(df$marital_status == "Single", na.rm = TRUE),
      sum(df$marital_status == "Widowed/Divorced", na.rm = TRUE),
      sum(df$religion == "Muslim", na.rm = TRUE),
      sum(df$employment == "Homemaker/Informal", na.rm = TRUE),
      sum(df$employment == "Formally employed", na.rm = TRUE),
      yes_count, no_count
    ),
    Percentage = c(
      sprintf("%.1f", 100 * mean(df$age_group == "15-20", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$age_group == "21-26", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$age_group == "27-32", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$age_group == "33-38", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$age_group == "Over 38", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$education == "No formal education", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$education == "Primary education", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$education == "Secondary and above", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$marital_status == "Married", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$marital_status == "Single", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$marital_status == "Widowed/Divorced", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$religion == "Muslim", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$employment == "Homemaker/Informal", na.rm = TRUE)),
      sprintf("%.1f", 100 * mean(df$employment == "Formally employed", na.rm = TRUE)),
      sprintf("%.1f", 100 * yes_count / n),
      sprintf("%.1f", 100 * no_count / n)
    ),
    stringsAsFactors = FALSE
  )
  
  bivariate_vars <- c(
    "Language barrier" = "language_barrier",
    "Cultural stigma" = "cultural_stigma",
    "Limited access" = "access_to_info",
    "Poor information quality" = "info_quality",
    "Interpersonal channel" = "interpersonal_channel",
    "Radio exposure" = "radio_exposure",
    "Community meeting attendance" = "community_meeting",
    "Two-way communication" = "two_way_comm",
    "Side-effect counselling" = "side_effect_counsel",
    "Culturally sensitive messaging" = "culturally_sensitive_msg",
    "Spousal support" = "spousal_support",
    "Couple communication" = "couple_communication",
    "Religious leader support" = "religious_leader_support"
  )
  
  bivariate_details <- list()
  bivariate_summary <- tibble()
  for (label in names(bivariate_vars)) {
    col <- bivariate_vars[[label]]
    x <- df[[col]]
    
    tab <- table(factor(x, levels = c(0, 1), labels = c("No", "Yes")), factor(y, levels = c(0, 1), labels = c("No", "Yes")))
    ctab <- as.data.frame.matrix(tab)
    ctab$Category <- rownames(ctab)
    ctab <- ctab[, c("Category", "No", "Yes")]
    
    chi2_test <- chisq.test(tab)
    fisher_p <- NA_real_
    if (all(dim(tab) == c(2, 2))) {
      fisher_p <- fisher.test(tab)$p.value
    }
    
    bivariate_details[[label]] <- list(
      label = label,
      crosstab = ctab,
      chi2 = as.numeric(chi2_test$statistic),
      p_value = as.numeric(chi2_test$p.value),
      fisher_p = fisher_p
    )
    
    bivariate_summary <- bind_rows(bivariate_summary, tibble(
      Variable = label,
      ChiSquare = sprintf("%.2f", chi2_test$statistic),
      PValue = format_p(chi2_test$p.value),
      FisherP = if (is.na(fisher_p)) "NA" else format_p(fisher_p)
    ))
  }
  
  age_res <- chisq.test(table(factor(df$age_group, levels = c("15-20", "21-26", "27-32", "33-38", "Over 38")), factor(y, levels = c(0,1), labels = c("No", "Yes"))))
  edu_res <- chisq.test(table(factor(df$education, levels = c("No formal education", "Primary education", "Secondary and above")), factor(y, levels = c(0,1), labels = c("No", "Yes"))))
  
  regression_rows <- list()
  for (label in names(bivariate_vars)) {
    col <- bivariate_vars[[label]]
    res <- run_logistic(df[[col]], y)
    regression_rows[[label]] <- tibble(
      Variable = label,
      MLE_OR = format_or(res$mle_or),
      MLE_CI = format_ci(res$mle_ci[1], res$mle_ci[2]),
      Firth_OR = if (is.na(res$firth_or)) "NA" else format_or(res$firth_or),
      Firth_CI = if (all(is.na(res$firth_ci))) "NA" else format_ci(res$firth_ci[1], res$firth_ci[2])
    )
  }
  regression_table <- bind_rows(regression_rows)
  
  edu_primary <- ifelse(df$education == "Primary education", 1, 0)
  edu_secondary <- ifelse(df$education == "Secondary and above", 1, 0)
  fit_edu <- glm(y ~ edu_primary + edu_secondary, family = binomial(link = "logit"))
  edu_table <- tibble(
    Term = c("Intercept", "Primary education (ref: none)", "Secondary and above (ref: none)"),
    MLE_OR = sapply(coef(fit_edu), function(b) format_or(exp(b))),
    MLE_CI = mapply(function(b, s) format_ci(exp(b - 1.96 * s), exp(b + 1.96 * s)),
                    coef(fit_edu),
                    sqrt(diag(vcov(fit_edu))))
  )
  
  age_cats <- c("15-20", "21-26", "27-32", "33-38")
  age_dummies <- sapply(age_cats, function(c) ifelse(df$age_group == c, 1, 0))
  fit_age <- glm(y ~ age_dummies, family = binomial(link = "logit"))
  age_table <- tibble(
    Term = c("Intercept", paste0(age_cats, " (ref: Over 38)")),
    MLE_OR = sapply(coef(fit_age), function(b) format_or(exp(b))),
    MLE_CI = mapply(function(b, s) format_ci(exp(b - 1.96 * s), exp(b + 1.96 * s)),
                    coef(fit_age),
                    sqrt(diag(vcov(fit_age))))
  )
  
  fit_mv <- glm(y ~ df$language_barrier + df$interpersonal_channel + df$two_way_comm +
                  df$spousal_support + edu_primary + edu_secondary,
                family = binomial(link = "logit"))
  mv_labels <- c("Language barrier", "Interpersonal channel", "Two-way communication",
                 "Spousal support", "Education: primary", "Education: secondary+")
  mv_table <- tibble(
    Variable = mv_labels,
    MLE_OR = sapply(coef(fit_mv)[-1], function(b) format_or(exp(b))),
    MLE_CI = mapply(function(b, s) format_ci(exp(b - 1.96 * s), exp(b + 1.96 * s)),
                    coef(fit_mv)[-1],
                    sqrt(diag(vcov(fit_mv)))[-1])
  )
  
  list(
    sample_table = sample_table,
    bivariate_summary = bivariate_summary,
    bivariate_details = bivariate_details,
    regression_table = regression_table,
    edu_table = edu_table,
    age_table = age_table,
    mv_table = mv_table,
    age_res = age_res,
    edu_res = edu_res,
    n = n,
    yes_count = yes_count,
    no_count = no_count
  )
}

# -----------------------------------------------------------------------------
# Write Word report
# -----------------------------------------------------------------------------
build_document <- function(results, output_file) {
  doc <- officer::read_docx()
  
  officer::body_add_paragraph(doc, "Chapter Four Results: Family Planning Uptake", style = "heading 1")
  officer::body_add_paragraph(doc, "This report follows the analysis step by step, starting with sample characteristics, then crosstabs and chi-square tests, and finally logistic regression results.", style = "Normal")
  officer::body_add_paragraph(doc, sprintf("Analytical sample size: N = %d; FP uptake reported = %d (yes) and %d (no).", results$n, results$yes_count, results$no_count), style = "Normal")
  
  officer::body_add_paragraph(doc, "1. Sample characteristics", style = "heading 2")
  officer::body_add_paragraph(doc, "The sample characteristics table below summarizes the distribution of age, education, marital status, religion, employment, and outcome status.", style = "Normal")
  officer::body_add_table(doc, results$sample_table, style = "Table Grid")
  
  officer::body_add_paragraph(doc, "2. Bivariate associations and chi-square tests", style = "heading 2")
  officer::body_add_paragraph(doc, "Each variable below is shown with its own contingency table and the corresponding chi-square or Fisher exact test result.", style = "Normal")
  
  for (name in names(results$bivariate_details)) {
    item <- results$bivariate_details[[name]]
    officer::body_add_paragraph(doc, name, style = "heading 3")
    officer::body_add_table(doc, item$crosstab, style = "Table Grid")
    officer::body_add_paragraph(doc, sprintf("Chi-square = %.2f, p = %s", item$chi2, format_p(item$p_value)), style = "Normal")
    if (!is.na(item$fisher_p)) {
      officer::body_add_paragraph(doc, sprintf("Fisher exact p = %s", format_p(item$fisher_p)), style = "Normal")
    }
  }
  
  officer::body_add_paragraph(doc, sprintf("Age-group association: chi-square = %.2f, p = %s", results$age_res$statistic, format_p(results$age_res$p.value)), style = "Normal")
  officer::body_add_paragraph(doc, sprintf("Education association: chi-square = %.2f, p = %s", results$edu_res$statistic, format_p(results$edu_res$p.value)), style = "Normal")
  
  officer::body_add_paragraph(doc, "3. Logistic regression results for binary indicators", style = "heading 2")
  officer::body_add_paragraph(doc, "The table below summarizes the odds ratio estimates from the unadjusted logistic models.", style = "Normal")
  officer::body_add_table(doc, results$regression_table, style = "Table Grid")
  
  officer::body_add_paragraph(doc, "4. Age and education models", style = "heading 2")
  officer::body_add_paragraph(doc, "Education model", style = "heading 3")
  officer::body_add_table(doc, results$edu_table, style = "Table Grid")
  officer::body_add_paragraph(doc, "Age model", style = "heading 3")
  officer::body_add_table(doc, results$age_table, style = "Table Grid")
  
  officer::body_add_paragraph(doc, "5. Multivariable model", style = "heading 2")
  officer::body_add_paragraph(doc, "The multivariable model summarizes the combined communication and education predictors.", style = "Normal")
  officer::body_add_table(doc, results$mv_table, style = "Table Grid")
  
  print(doc, target = output_file)
  output_file
}

# -----------------------------------------------------------------------------
# Main execution
# -----------------------------------------------------------------------------
main <- function() {
  if (!file.exists(data_path)) {
    stop(paste("Data file not found at:", data_path))
  }
  
  df <- load_and_prepare_data(data_path)
  results <- build_results(df)
  build_document(results, output_path)
  cat("Report written to:", output_path, "\n")
}

main()

#trying this but it is not working


