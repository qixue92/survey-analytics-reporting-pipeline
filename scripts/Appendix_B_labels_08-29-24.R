# FY26 COS - 04. Appendix B: Stakeholder Comparisons
# Produces stakeholder comparisons with paired counts and summary values.
library(tidyverse)
library(openxlsx)

# ==================== COUNTRY-SPECIFIC CONFIGURATION ====================
output_file_B <- "Output/Appendix_B_Stakeholder_Comparisons.xlsx"
# Original Q1 categories (also used by Report slide 5 and Qualitative export).
stakeholder_labels <- c(
  "1" = "Office of the President, Prime Minister, Minister",
  "2" = "Office of a Parliamentarian", "3" = "Government Institution",
  "4" = "Local Government", "5" = "Bilateral or Multilateral Agency",
  "6" = "Civil Society", "7" = "Private Sector",
  "8" = "Academia / Research Centers", "9" = "Media", "10" = "Other"
)
exclude_q1 <- 10 # Only Other in this example. Review per country.
# If regrouping is approved, specify original code = target code (e.g. c("2" = 1)).
merge_q1 <- numeric()
# Set labels for final groups if a merge changes their meaning (e.g. c("1" = "Government Principals")).
group_label_overrides <- character()
# Retain all available question families unless a country-specific decision excludes them.
exclude_questions_B <- "Q1"
# Existing COS scale/multi-select comparisons use ordinary one-way ANOVA.
# Legacy ANOVA of nominal single-choice category codes is not meaningful as an
# association test. Leave FALSE until the team explicitly agrees on a method.
legacy_single_choice_anova <- FALSE

# ==================== GENERAL LOGIC ====================================
stopifnot(exists("excel_data"), exists("fd"), exists("family_items"))
stopifnot(all(as.character(na.omit(excel_data$Q1)) %in% names(stakeholder_labels)))
excel_data_re <- excel_data %>% mutate(Q1r = if_else(Q1 %in% exclude_q1, NA_real_, as.numeric(Q1)))
if (length(merge_q1)) {
  hits <- !is.na(excel_data_re$Q1r) & as.character(excel_data_re$Q1r) %in% names(merge_q1)
  excel_data_re$Q1r[hits] <- unname(merge_q1[as.character(excel_data_re$Q1r[hits])])
}
excel_data_re <- filter(excel_data_re, !is.na(Q1r))
if (!nrow(excel_data_re)) stop("No respondents in retained stakeholder groups.")
report_labels <- stakeholder_labels
if (length(group_label_overrides)) report_labels[names(group_label_overrides)] <- group_label_overrides
Q1r2 <- sort(unique(excel_data_re$Q1r))
q1 <- unname(report_labels[as.character(Q1r2)])
stopifnot(!anyNA(q1), !anyDuplicated(q1))
gf <- tibble(Q1r2 = Q1r2, q1 = factor(q1, levels = q1))
# Same group objects used by the report to prevent inconsistent recoding.
stakeholder_mapping_report <- tibble(Q1r = Q1r2, stakeholder_group = q1)
stakeholder_header_labels <- setNames(q1, as.character(Q1r2))
print(count(excel_data_re, Q1r), n = Inf)

cols_dummy <- setdiff(prop_q, exclude_questions_B)
cols_rest <- setdiff(batch, exclude_questions_B)
vt <- setdiff(unique(c(batch_likert, cols_dummy, cols_rest)), exclude_questions_B)
vt <- c(sort(vt[startsWith(vt, "Q")]), sort(vt[!startsWith(vt, "Q")]))
# Return NA for an unavailable test (one group, all missing, zero residual variance).
anova_p <- function(value, group) {
  data <- tibble(value = value, group = factor(group)) %>% filter(!is.na(value), !is.na(group))
  if (n_distinct(data$group) < 2 || nrow(data) <= n_distinct(data$group)) return(NA_real_)
  p <- tryCatch(summary(aov(value ~ group, data = data))[[1]][["Pr(>F)"]][1], error = function(e) NA_real_)
  if (length(p) != 1 || !is.finite(p)) NA_real_ else p
}
my.pct.style <- createStyle(numFmt = "0.0%", halign = "center", valign = "center")
my.pct.style_dec <- createStyle(numFmt = "0.00", halign = "center", valign = "center")
header_st <- createStyle(textDecoration = "Bold", fgFill = "aliceblue", borderStyle = "thin", wrapText = TRUE, valign = "center", halign = "center", border = "Bottom")
wb <- createWorkbook()
addWorksheet(wb, "Stakeholder Comparisons")
startRow <- 2L
startColumn <- 1L

for (soq in vt) {
  is_scale <- soq %in% batch_likert
  is_single <- soq %in% cols_dummy
  if (is_single) {
    values <- unname(attr(sav_data[[soq]], "labels"))
    values <- values[!values %in% -99]
    vars <- paste0(soq, "_", values)
    x <- excel_data_re[[soq]]
    # One binary indicator per answer option; missing single-choice responses stay NA.
    dataf <- as_tibble(setNames(lapply(values, function(v) ifelse(is.na(x), NA_real_, as.numeric(x == v))), vars))
  } else {
    vars <- family_items(soq, if (is_scale) score_q else mean_q)
    dataf <- select(excel_data_re, all_of(vars))
    if (is_scale) dataf <- mutate(dataf, across(everything(), ~ ifelse(.x %in% 1:10, .x, NA_real_)))
  }
  # Same one-way ANOVA as legacy code; no automatic Welch or post-hoc substitution.
  p <- if (is_single) rep(if (legacy_single_choice_anova) anova_p(excel_data_re[[soq]], excel_data_re$Q1r) else NA_real_, length(vars)) else
    vapply(dataf, anova_p, numeric(1), group = excel_data_re$Q1r)
  da <- tibble(`p-value` = unname(p), Question = vars) %>% left_join(fd, by = "Question")
  da$text <- ifelse(!is.na(da$`p-value`) & da$`p-value` < 0.05, paste0(da$text, "*"), da$text)
  if (is_single && legacy_single_choice_anova) da$text <- fd$text[match(vars, fd$Question)] # legacy p refers to whole question, not individual options
  # N/Mean for scales, count selected/% for proportions and multi-selects.
  for (i in seq_along(Q1r2)) {
    sub <- dataf[excel_data_re$Q1r == Q1r2[i], , drop = FALSE]
    valid_n <- vapply(sub, function(x) sum(!is.na(x)), integer(1))
    result <- vapply(sub, function(x) if (any(!is.na(x))) mean(x, na.rm = TRUE) else NA_real_, numeric(1))
    count_n <- if (is_scale) valid_n else vapply(sub, function(x) sum(x == 1, na.rm = TRUE), integer(1))
    if (!is_scale) count_n[valid_n == 0] <- NA_integer_
    da[[paste0("N_", i)]] <- unname(count_n)
    da[[paste0("Value_", i)]] <- unname(result)
  }
  header1 <- c("p-value", soq, ques[[soq]], as.vector(rbind(q1, rep("", length(q1)))))
  if (is_single && legacy_single_choice_anova && is.finite(p[1]) && p[1] < 0.05) header1[3] <- paste0(header1[3], "*")
  header2 <- c("", "", "", rep(c("N", if (is_scale) "Mean" else "%"), length(Q1r2)))
  writeData(wb, "Stakeholder Comparisons", rbind(header1, header2), startRow = startRow, startCol = startColumn, colNames = FALSE, rowNames = FALSE)
  addStyle(wb, "Stakeholder Comparisons", header_st, rows = startRow:(startRow + 1L), cols = seq_len(ncol(da)), gridExpand = TRUE)
  for (i in seq_along(Q1r2)) mergeCells(wb, "Stakeholder Comparisons", cols = c(2L + 2L * i, 3L + 2L * i), rows = startRow)
  writeData(wb, "Stakeholder Comparisons", da, startRow = startRow + 2L, startCol = startColumn, colNames = FALSE)
  rows <- startRow + 1L + seq_len(nrow(da))
  addStyle(wb, "Stakeholder Comparisons", createStyle(wrapText = TRUE, valign = "center"), rows = rows, cols = 3, gridExpand = TRUE)
  addStyle(wb, "Stakeholder Comparisons", if (is_scale) my.pct.style_dec else my.pct.style,
    rows = rows, cols = seq(5L, 3L + 2L * length(Q1r2), by = 2L), gridExpand = TRUE)
  addStyle(wb, "Stakeholder Comparisons", createStyle(numFmt = "0.000", halign = "center"), rows = rows, cols = 1, gridExpand = TRUE)
  startRow <- startRow + nrow(da) + 4L
}
setColWidths(wb, "Stakeholder Comparisons", cols = 1:2, widths = 10)
setColWidths(wb, "Stakeholder Comparisons", cols = 3, widths = 50)
setColWidths(wb, "Stakeholder Comparisons", cols = 4:(3 + 2 * length(Q1r2)), widths = 9)
dir.create(dirname(output_file_B), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, output_file_B, overwrite = TRUE)
