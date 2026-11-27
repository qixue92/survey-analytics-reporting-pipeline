# FY26 COS - 03. Appendix A: All Questions
# Question types and labels are supplied by the instrument module.
library(tidyverse)
library(openxlsx)

# ==================== COUNTRY-SPECIFIC CONFIGURATION ====================
output_file_A <- "Output/Appendix_A_Labels_Output.xlsx"
# Normally no other edits: question types and labels come from Instrument.

# ==================== GENERAL LOGIC ====================================
stopifnot(exists("excel_data"), exists("fd"), exists("family_items"))
all_q <- unique(c(prop_q, batch, batch_likert))
all_q <- c(sort(all_q[startsWith(all_q, "Q")]), sort(all_q[!startsWith(all_q, "Q")]))
my.pct.style <- createStyle(numFmt = "0.0%", halign = "center", valign = "center")
my.pct.style_dec <- createStyle(numFmt = "0.00", halign = "center", valign = "center")
header_st <- createStyle(textDecoration = "Bold", fgFill = "aliceblue", border = "Bottom", borderStyle = "thin", wrapText = TRUE, halign = "center", valign = "center")
header_st_left <- createStyle(textDecoration = "Bold", fgFill = "aliceblue", border = "Bottom", borderStyle = "thin", wrapText = TRUE, valign = "center")
wb <- createWorkbook()
addWorksheet(wb, "All Data")
startRow <- 3L
startColumn <- 2L

for (q in all_q) {
  if (q %in% batch_likert) {
    col <- family_items(q, score_q)
    lf <- map_dfr(col, function(i) {
      x <- excel_data[[i]]
      valid <- x[x %in% 1:10]
      tibble(Question = i, n_observ = length(valid), dk = sum(x == 11, na.rm = TRUE),
        m = if (length(valid)) mean(valid) else NA_real_,
        sd = if (length(valid) > 1) sd(valid) else NA_real_)
    }) %>% left_join(fd, by = "Question") %>% relocate(text, .after = Question)
    da <- lf
    names(da) <- c(q, ques[[q]], "N", "DK", "Mean", "SD")
    number_cols <- 6:7
    number_style <- my.pct.style_dec
  } else if (q %in% batch) {
    # One row = one respondent. All-missing rows are not counted as answered.
    dataf <- select(excel_data, all_of(family_items(q, mean_q)))
    totalN <- sum(rowSums(!is.na(dataf)) > 0)
    da <- tibble(Question = names(dataf), b = map_int(dataf, ~ sum(.x == 1, na.rm = TRUE)),
      a = map_dbl(dataf, ~ if (sum(!is.na(.x))) mean(.x, na.rm = TRUE) else NA_real_)) %>%
      left_join(fd, by = "Question") %>% select(Question, text, b, a)
    if (!startsWith(q, "G")) da <- arrange(da, desc(a))
    names(da) <- c(q, ques[[q]], paste0("N\n(Total = ", totalN, ")"), "% selected")
    number_cols <- 5L
    number_style <- my.pct.style
  } else {
    # Preserve all labelled options, including those with no selections.
    all_levels <- unname(attr(sav_data[[q]], "labels"))
    all_levels <- all_levels[!all_levels %in% -99]
    tab <- table(factor(excel_data[[q]], levels = all_levels))
    totalN <- sum(tab)
    da <- tibble(Question = paste0(q, "_", names(tab)), n_observ = as.integer(tab),
      freq = if (totalN > 0) as.numeric(tab) / totalN else rep(NA_real_, length(tab))) %>%
      left_join(fd, by = "Question") %>% select(Question, text, n_observ, freq)
    if (!startsWith(q, "G")) da <- arrange(da, desc(freq))
    names(da) <- c(q, ques[[q]], paste0("N\n(Total = ", totalN, ")"), "% selected")
    number_cols <- 5L
    number_style <- my.pct.style
  }
  # Same output grid as original: question/option code, label, then statistics.
  writeData(wb, "All Data", da, startRow = startRow, startCol = startColumn, rowNames = FALSE)
  all_cols <- seq.int(startColumn, length.out = ncol(da))
  addStyle(wb, "All Data", header_st, rows = startRow, cols = all_cols, gridExpand = TRUE)
  addStyle(wb, "All Data", header_st_left, rows = startRow, cols = 3, stack = TRUE)
  if (nrow(da)) {
    rows <- startRow + seq_len(nrow(da))
    addStyle(wb, "All Data", createStyle(wrapText = TRUE, valign = "center"), rows = rows, cols = 3, gridExpand = TRUE)
    addStyle(wb, "All Data", createStyle(halign = "center", valign = "center"), rows = rows, cols = setdiff(all_cols, 3), gridExpand = TRUE)
    addStyle(wb, "All Data", number_style, rows = rows, cols = number_cols, gridExpand = TRUE, stack = TRUE)
  }
  startRow <- startRow + nrow(da) + 3L
}
setColWidths(wb, "All Data", cols = 2, widths = 9)
setColWidths(wb, "All Data", cols = 3, widths = 55)
setColWidths(wb, "All Data", cols = 4:7, widths = 12)
dir.create(dirname(output_file_A), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, output_file_A, overwrite = TRUE)
