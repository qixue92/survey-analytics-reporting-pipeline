# FY26 COS - 01. Data Preparation (Online + Paper)
# Configure input paths and inclusion rules for each survey.
library(tidyverse)
library(readxl)
library(writexl)

# ==================== COUNTRY-SPECIFIC CONFIGURATION ====================
country_name <- "Uganda"            # Example, not a required country
current_year <- "FY26"
file_online <- "Survey Data/raw/Uganda+Country+Survey+FY+2026+-+Authenticator_July+30,+2026_09.29.xlsx"
file_paper <- "Survey Data/raw/Uganda+Country+Survey+FY+2026_July+30,+2026_09.30.xlsx" # NULL if no paper
file_dashboard <- "Survey Data/raw/Uganda COS FY26.xlsx" # NULL if no recodes
survey_output <- file.path("Survey Data", paste(country_name, "COS", current_year, "data.xlsx"))
full_output <- file.path("Survey Data", paste(country_name, "COS", current_year, "data_with_qualitative.xlsx"))
progress_cutoff <- 19 # Illustrative country setting; confirm each survey's inclusion rule.
paper_id_start <- 101L
header_rows <- 1L # Qualtrics question-text row after variable names; use 0 if absent
header_start_label <- "Start Date" # Review if localized; protects against removing a real respondent
online_id_col <- "RecipientLastName"
dashboard_sheet <- "Completed"
dashboard_id_col <- "ID/Authenticator"
dashboard_resolved_col <- "Resolved_ID" # Optional; may not exist
dashboard_q1_col <- "Q1_Recoded"
qual_cols <- c("B1", "B4", "C5", "D8", "E1", "G4")
q1_map <- c(
  "Office of the President, Prime Minister, Minister" = 1,
  "Office of a Parliamentarian" = 2,
  "Government Institution: Employee of a Ministry / Ministerial Department / Project Implementation Unit / Independent Government Institution (e.g., Central Bank, Regulatory or Oversight Agency) / Judiciary /State-Owned Enterprise" = 3,
  "Government Institution: Employee of a Ministry / Ministerial Department / Project Implementation Unit / Independent Government Institution (e.g., Central Bank, Regulatory or Oversight Agency) / Judiciary / State-Owned Enterprise" = 3,
  "Local Government Office or Staff" = 4,
  "Bilateral or Multilateral Agency (e.g., embassy, development organization, development bank, UN Agency)" = 5,
  "Civil Society Organization: local and regional (NGO; Community-Based Organization; Traditional or Cultural Institution; Professional / Trade Association, Faith-Based Group, Youth Group)" = 6,
  "Private Sector: Private Company / Financial Sector Organization / Private Bank" = 7,
  "Academia / Research Centers" = 8,
  "Media" = 9,
  "Other (please specify):" = 10,
  "Other (please specify)" = 10
)
# ==================== GENERAL LOGIC (DO NOT EDIT ROUTINELY) =============
stopifnot(length(progress_cutoff) == 1, is.finite(progress_cutoff), progress_cutoff >= 0, progress_cutoff < 100, header_rows >= 0)
clean_id <- function(x) str_remove(na_if(str_trim(as.character(x)), ""), "\\.0$")

clean_qualtrics_export <- function(path) {
  df <- read_excel(path, col_types = "text")
  stopifnot(all(c("Progress", "ResponseId", "Q1") %in% names(df)))
  if (header_rows > 0) {
    if (!"StartDate" %in% names(df) || !identical(trimws(df$StartDate[1]), header_start_label)) stop("Header row not recognized in ", path, ". Check header_rows and header_start_label.")
    df <- slice(df, -(seq_len(header_rows)))
  }
  # Only survey response columns are converted, not identifiers or comments.
  question_cols <- names(df)[str_detect(names(df), "^[A-HQ][0-9]+(_[A-Za-z0-9]+)*$")]
  numeric_cols <- setdiff(question_cols, c(qual_cols, names(df)[str_detect(names(df), regex("_TEXT$", ignore_case = TRUE))]))
  df <- df %>% mutate(Progress = suppressWarnings(as.numeric(Progress))) %>%
    mutate(across(all_of(numeric_cols), ~ {
      x <- str_trim(as.character(.x))
      x[x %in% c("", "-99")] <- NA_character_
      value <- suppressWarnings(as.numeric(x))
      if (any(!is.na(x) & is.na(value))) stop("Non-numeric survey value in ", cur_column(), ". Check the numeric Qualtrics export and qual_cols.")
      value
    }))
  missing_qual <- setdiff(qual_cols, names(df))
  if (length(missing_qual)) stop("Missing open-ended variables: ", paste(missing_qual, collapse = ", "))
  df
}

# Read online and paper separately; do not recode paper from the dashboard.
online_all <- clean_qualtrics_export(file_online)
if (!is.null(file_paper)) {
  paper_all <- clean_qualtrics_export(file_paper)
  if (!setequal(names(online_all), names(paper_all))) stop("Online and paper exports have different columns. Review their schemas before appending.")
  paper_all <- select(paper_all, all_of(names(online_all)))
} else {
  paper_all <- online_all[0, ]
}
online_clean <- filter(online_all, Progress > progress_cutoff)
paper_clean <- filter(paper_all, Progress > progress_cutoff)

# Inspect and document low-progress cases before deciding the final cutoff.
low_progress <- bind_rows(online_all, paper_all) %>% filter(is.na(Progress) | Progress <= progress_cutoff)
print(tibble(low_progress_or_missing = nrow(low_progress)))

if (!online_id_col %in% names(online_clean)) stop("Online ID field not found: ", online_id_col)
online_joined <- online_clean %>% mutate(join_id = clean_id(.data[[online_id_col]]))
if (!is.null(file_dashboard)) {
  completed <- read_excel(file_dashboard, sheet = dashboard_sheet, col_types = "text")
  stopifnot(all(c(dashboard_id_col, dashboard_q1_col) %in% names(completed)))
  if (!dashboard_resolved_col %in% names(completed)) completed[[dashboard_resolved_col]] <- NA_character_
  completed_match <- completed %>% transmute(
    join_id = clean_id(.data[[dashboard_id_col]]),
    resolved_id = clean_id(.data[[dashboard_resolved_col]]),
    Q1_Recoded = na_if(str_squish(as.character(.data[[dashboard_q1_col]])), "")
  ) %>% filter(!is.na(join_id)) %>% distinct()
  if (anyDuplicated(completed_match$join_id)) stop("Conflicting dashboard recodes for a repeated authenticator ID.")
  online_joined <- left_join(online_joined, completed_match, by = "join_id", na_matches = "never")
} else {
  online_joined <- mutate(online_joined, resolved_id = NA_character_, Q1_Recoded = NA_character_)
}
# Report unmapped labels, rather than silently ignoring them.
names(q1_map) <- str_squish(names(q1_map))
online_joined <- online_joined %>% mutate(Q1_recoded_num = unname(q1_map[Q1_Recoded]))
online_q1_unmapped_labels <- online_joined %>% filter(!is.na(Q1_Recoded), is.na(Q1_recoded_num)) %>% distinct(Q1_Recoded)
online_dashboard_unmatched <- online_joined %>% filter(is.na(Q1_Recoded)) %>% select(ResponseId, join_id, Q1)
if (!is.null(file_dashboard)) print(online_dashboard_unmatched, n = Inf)
if (nrow(online_q1_unmapped_labels)) {
  print(online_q1_unmapped_labels, n = Inf)
  stop("Update q1_map for the dashboard labels before continuing.")
}
online_final <- online_joined %>% mutate(
  Q1 = coalesce(Q1_recoded_num, Q1),
  `Fieldwork ID` = coalesce(resolved_id, join_id, paste0("O_", ResponseId)),
  `Survey Mode` = "Online", `Source File` = basename(file_online)
) %>% select(-join_id, -resolved_id, -Q1_Recoded, -Q1_recoded_num)

paper_final <- paper_clean %>% arrange(RecordedDate, ResponseId) %>% mutate(
  `Fieldwork ID` = paste0("P", str_pad(row_number() + paper_id_start - 1L, 3, pad = "0")),
  `Survey Mode` = "Paper", `Source File` = if (is.null(file_paper)) "" else basename(file_paper)
)
combined_clean <- bind_rows(online_final, paper_final)
stopifnot(nrow(combined_clean) == nrow(online_clean) + nrow(paper_clean))
if (!nrow(combined_clean)) stop("No retained responses. Check header rows and cutoff.")
# Stop on duplicate IDs to avoid silently double-counting paper entries.
if (anyNA(combined_clean$ResponseId) || anyDuplicated(combined_clean$ResponseId)) stop("Missing or duplicate Qualtrics ResponseId. Review before export.")
if (anyDuplicated(combined_clean$`Fieldwork ID`)) stop("Duplicate Fieldwork ID. Review online IDs / paper numbering before export.")
q1_invalid <- combined_clean %>% filter(!is.na(Q1), !Q1 %in% unname(q1_map)) %>% select(ResponseId, Q1)
if (nrow(q1_invalid)) { print(q1_invalid, n = Inf); stop("Unexpected numeric Q1 codes. Review q1_map and original records.") }

# Keep only survey fields and named audit IDs. Exclude all other Qualtrics metadata,
# including any additional embedded contact fields that were not in the old list.
question_cols <- names(combined_clean)[str_detect(names(combined_clean), "^[A-HQ][0-9]+(_[A-Za-z0-9]+)*$")]
final_data <- combined_clean %>% mutate(`Source Response ID` = ResponseId) %>%
  select(`Fieldwork ID`, `Survey Mode`, `Source File`, `Source Response ID`, all_of(question_cols)) %>%
  mutate(ID = row_number(), .before = 1)
final_quan <- final_data %>% select(-any_of(qual_cols), -matches("_TEXT$", ignore.case = TRUE))
qa_counts <- tibble(stage = c("Online raw", "Online retained", "Paper raw", "Paper retained", "Combined final"),
  n = c(nrow(online_all), nrow(online_final), nrow(paper_all), nrow(paper_final), nrow(final_data)))
print(qa_counts)
print(count(final_data, `Survey Mode`, Q1), n = Inf)
stopifnot(identical(final_data$ID, final_quan$ID))
write_xlsx(final_data, full_output)
write_xlsx(final_quan, survey_output)
