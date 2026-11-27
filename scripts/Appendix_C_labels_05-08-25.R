# FY26 COS - 05. Appendix C: Year Comparison
# Requires confirmed mappings between current and historical survey instruments.
# Run after Instrument. Mapping below is only an Uganda FY21-FY26 example.
library(tidyverse)
library(readxl)
library(openxlsx)

# ==================== COUNTRY-SPECIFIC CONFIGURATION ====================
previous_year <- "FY21"
history_mapping_reviewed <- FALSE # Set TRUE after confirming mapping against both instruments
history_file <- file.path("Survey Data", paste(country_name, "COS", previous_year, "data.xlsx"))
output_file_C <- "Output/Appendix_C_Year_Comparison.xlsx"
# Named list: FY26 variable = historical variable(s). Only compare confirmed items.
# A vector of historical items denotes an approved respondent-level composite.
history_mapping <- list(
  Q2 = c("B1_1", "B1_2"),
  A1_1 = "A7_1", A1_4 = "A7_3", A1_5 = "A7_4",
  A1_6 = c("A7_5", "A7_6"), A1_7 = "A7_7",
  A1_9 = c("A7_9", "A7_10"), A1_10 = c("A7_11", "A7_12"), A1_11 = "A7_14",
  A2_1 = "B2", A3_1 = "B5", A4_1 = "C17", A4_3 = "C24", A4_4 = "C3", A4_5 = "C12", A4_6 = "C20",
  C1_1 = "C8", C1_4 = "C14", C1_5 = "C11", C1_6 = "C13", D3 = "E9"
)
# Historical stakeholder variable and mapping for methodology slide only.
history_q1_var <- "H1"
history_q1_map <- c("1" = 1, "2" = 1, "3" = 2, "4" = 3, "5" = 3, "6" = 4,
  "7" = 3, "8" = 3, "9" = 3, "10" = 5, "11" = 5, "12" = 7, "13" = 7,
  "14" = 6, "15" = 6, "16" = 6, "17" = 6, "18" = 8, "19" = 9, "20" = 10)
# Add any confirmed historical question-specific skip/recode rules here, before mapping.
history_filter <- function(data) {
  # Example only: data$C8_1[!(data$Q1 %in% 1:4 | data$Q3 == 1)] <- NA
  data
}

# ==================== GENERAL LOGIC ====================================
stopifnot(exists("excel_data"), exists("score_q"), exists("fd"), previous_year != current_year)
if (!history_mapping_reviewed) stop("Review the current/historical questionnaire mapping and set history_mapping_reviewed = TRUE.")
comparison_vars <- names(history_mapping)
stopifnot(length(comparison_vars) > 0, !anyDuplicated(comparison_vars))
missing_current <- setdiff(comparison_vars, score_q)
if (length(missing_current)) stop("Current comparison variables are absent/not classified as scales: ", paste(missing_current, collapse = ", "))
history_data <- if (grepl("\\.csv$", history_file, ignore.case = TRUE)) read_csv(history_file, show_col_types = FALSE) else read_excel(history_file)
if (!nrow(history_data)) stop("Historical data file contains no respondents.")
missing_history <- setdiff(c(unlist(history_mapping), history_q1_var), names(history_data))
if (length(missing_history)) stop("Missing historical variables: ", paste(missing_history, collapse = ", "))
# Recode historical Q1 without treating a valid category 11 as DK.
raw_q1 <- suppressWarnings(as.numeric(history_data[[history_q1_var]]))
unknown_q1 <- setdiff(na.omit(raw_q1), c(as.numeric(names(history_q1_map)), -99))
if (length(unknown_q1)) stop("Historical Q1 codes not mapped: ", paste(unknown_q1, collapse = ", "))
history_data$Q1 <- unname(history_q1_map[as.character(raw_q1)])
history_data <- history_filter(history_data)
clean_scale <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(x %in% 1:10, x, NA_real_)
}
# Apply invalid-value rules to scale items only, before forming composites.
history_map <- as_tibble(lapply(history_mapping, function(vars) {
  data <- as.data.frame(lapply(history_data[vars], clean_scale))
  x <- if (length(vars) == 1) data[[1]] else rowMeans(data, na.rm = TRUE)
  x[is.nan(x)] <- NA_real_
  x
}))
excel_data_FY <- excel_data %>% mutate(across(all_of(comparison_vars), clean_scale))
history_final <- history_map %>% mutate(Q1 = history_data$Q1, year = previous_year, .before = 1)
current_final <- excel_data_FY %>% select(Q1, all_of(comparison_vars)) %>% mutate(year = current_year, .before = 1)
combined_data <- bind_rows(history_final, current_final) %>% mutate(year = factor(year, levels = c(previous_year, current_year)))
stopifnot(nrow(combined_data) == nrow(history_final) + nrow(current_final))
uniq_name <- unique(str_extract(comparison_vars, "^[^_]+"))

# Original ordinary one-way ANOVA (equal-variance two-year comparison).
anova_results_scale <- vapply(comparison_vars, function(q) {
  x <- combined_data[[q]]
  year <- combined_data$year
  n <- table(year[!is.na(x)])
  if (length(n) != 2 || any(n == 0) || sum(n) <= 2) return(NA_real_)
  p <- tryCatch(summary(aov(x ~ year))[[1]][["Pr(>F)"]][1], error = function(e) NA_real_)
  if (length(p) != 1 || !is.finite(p)) NA_real_ else p
}, numeric(1))
anova_results_df <- tibble(Question = names(anova_results_scale), p_value = unname(anova_results_scale))
summary_results <- map_dfr(comparison_vars, function(variable) {
  prev <- history_final[[variable]]
  curr <- current_final[[variable]]
  tibble(Question = variable,
    !!paste0(previous_year, "_count") := sum(!is.na(prev)),
    !!paste0(previous_year, "_mean") := if (any(!is.na(prev))) mean(prev, na.rm = TRUE) else NA_real_,
    !!paste0(current_year, "_count") := sum(!is.na(curr)),
    !!paste0(current_year, "_mean") := if (any(!is.na(curr))) mean(curr, na.rm = TRUE) else NA_real_)
})
# 'final' is intentionally unformatted: the report uses it directly.
final <- left_join(summary_results, anova_results_df, by = "Question")

# Preserve original Year Comparison sheet layout and p<0.05 marker.
header_st <- createStyle(textDecoration = "Bold", fgFill = "aliceblue", border = "Bottom", borderStyle = "double", wrapText = TRUE, valign = "center")
cellstyle1 <- createStyle(halign = "center", valign = "center", numFmt = "0.00")
cellstyle2 <- createStyle(halign = "center", valign = "center", numFmt = "0")
wb <- createWorkbook()
addWorksheet(wb, "Year Comparison")
startRow <- 2L
startColumn <- 2L
for (i in uniq_name) {
  dfi <- final %>% filter(Question == i | startsWith(Question, paste0(i, "_"))) %>%
    left_join(fd, by = "Question") %>% relocate(text, .after = Question) %>%
    mutate(text = if_else(!is.na(p_value) & p_value < 0.05, paste0(text, "*"), text))
  nn <- rbind(c(i, ques[[i]], previous_year, "", current_year, "", "p_value"),
    c("", "", "N", "Mean", "N", "Mean", ""))
  writeData(wb, "Year Comparison", nn, startRow = startRow, startCol = startColumn, colNames = FALSE)
  addStyle(wb, "Year Comparison", header_st, rows = startRow:(startRow + 1L), cols = 2:8, gridExpand = TRUE)
  mergeCells(wb, "Year Comparison", cols = 4:5, rows = startRow)
  mergeCells(wb, "Year Comparison", cols = 6:7, rows = startRow)
  writeData(wb, "Year Comparison", dfi, startRow = startRow + 2L, startCol = startColumn, colNames = FALSE)
  rows <- startRow + 1L + seq_len(nrow(dfi))
  addStyle(wb, "Year Comparison", cellstyle1, cols = c(5, 7), rows = rows, gridExpand = TRUE)
  addStyle(wb, "Year Comparison", cellstyle2, cols = c(4, 6), rows = rows, gridExpand = TRUE)
  addStyle(wb, "Year Comparison", createStyle(wrapText = TRUE, valign = "center"), cols = 3, rows = rows, gridExpand = TRUE)
  startRow <- startRow + nrow(dfi) + 4L
}
setColWidths(wb, "Year Comparison", cols = 2, widths = 10)
setColWidths(wb, "Year Comparison", cols = 3, widths = 50)
setColWidths(wb, "Year Comparison", cols = 4:8, widths = 12)
dir.create(dirname(output_file_C), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, output_file_C, overwrite = TRUE)
