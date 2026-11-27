# FY26 COS - 06. Qualitative Data Extraction & Export
# Extracts survey comments with optional authorized translation.
library(readxl)
library(openxlsx)
library(dplyr)

# ==================== COUNTRY-SPECIFIC CONFIGURATION ====================
TEMPLATE_PATH <- "Survey Data/COS FY26 Qualitative Template.xlsx"
DATA_PATH <- file.path("Survey Data", paste(country_name, "COS", current_year, "data_with_qualitative.xlsx"))
OUTPUT_PATH <- file.path("Output", paste0(gsub(" ", "_", country_name), "_COS_", current_year, "_Qualitative_Selected.xlsx"))
sheet_name <- "Qualitative comments"
# Country's actual WBG trust, relevance and effectiveness item IDs.
kpi_qual <- c("Q2", "A1_4", "A2_1", "A3_1")
open_ended <- open_end # From Instrument; same list as Data Preparation.
translate_comments <- FALSE # TRUE only with authorization to send comments to approved provider.
from_lang <- "en"
API_KEY_PATH <- Sys.getenv("GOOGLE_APPLICATION_CREDENTIALS")

# ==================== GENERAL LOGIC ====================================
stopifnot(exists("stakeholder_labels"), length(kpi_qual) == 4, kpi_qual[1] == "Q2")
full_data <- read_excel(DATA_PATH)
required <- c("ID", "Q1", "Q3", kpi_qual, open_ended)
if (length(setdiff(required, names(full_data)))) stop("Missing qualitative export variables: ", paste(setdiff(required, names(full_data)), collapse = ", "))
if (anyDuplicated(full_data$ID)) stop("Duplicate IDs in qualitative data.")
if (exists("excel_data") && !identical(as.character(full_data$ID), as.character(excel_data$ID))) stop("Quantitative and qualitative files have different IDs/order. Rerun Data Preparation.")
q1_map <- stakeholder_labels
full_data <- full_data %>% mutate(Q1_label = unname(q1_map[as.character(Q1)]))
qual_out <- full_data %>% select(ID, Q1_label, Q2, Q3, all_of(kpi_qual[-1]), all_of(open_ended)) %>%
  mutate(across(all_of(kpi_qual), ~ {x <- suppressWarnings(as.numeric(.x)); ifelse(x %in% 1:10, x, NA_real_)}),
    Q3 = case_when(as.character(Q3) == "1" ~ "Yes", as.character(Q3) == "2" ~ "No", TRUE ~ NA_character_),
    across(all_of(open_ended), ~ {x <- trimws(as.character(.x)); ifelse(is.na(x) | x == "-99" | nchar(x) <= 1, NA_character_, x)})) %>%
  filter(if_any(all_of(open_ended), ~ !is.na(.x)))

# English comments stay untouched. Optional translation does not delete comments
# if the provider fails; review the reported failure count before publication.
if (translate_comments) {
  if (from_lang == "en") stop("Set the correct source language, or leave translation disabled.")
  if (!requireNamespace("googleLanguageR", quietly = TRUE)) stop("Install the approved googleLanguageR package first.")
  if (!nzchar(API_KEY_PATH) || !file.exists(API_KEY_PATH)) stop("Configure the approved credential path; do not hardcode or share credentials.")
  googleLanguageR::gl_auth(API_KEY_PATH)
  translation_failures <- 0L
  translate_google <- function(text) {
    if (is.na(text)) return(NA_character_)
    out <- tryCatch(googleLanguageR::gl_translate(text, target = "en", source = from_lang)$translatedText, error = function(e) NA_character_)
    if (length(out) != 1 || is.na(out) || !nzchar(out)) {
      translation_failures <<- translation_failures + 1L
      return(text)
    }
    out
  }
  qual_out <- qual_out %>% mutate(across(all_of(open_ended), ~ vapply(.x, translate_google, character(1))))
  if (translation_failures > 0) warning(translation_failures, " comments retained in the source language due to translation failures. Review before publication.")
}
wb <- loadWorkbook(TEMPLATE_PATH)
if (!sheet_name %in% names(wb)) stop("Sheet not found in template: ", sheet_name)
# Use a blank country-appropriate template, not a previous country's filled workbook.
writeData(wb, sheet_name, qual_out, startRow = 4, startCol = 1, colNames = TRUE, rowNames = FALSE, keepNA = TRUE)
dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
saveWorkbook(wb, OUTPUT_PATH, overwrite = TRUE)
