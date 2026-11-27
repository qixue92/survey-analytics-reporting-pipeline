# Usage and configuration

## 1. Install dependencies

Use R, with RStudio optional for inspecting the R Markdown files. Install the packages used by the core workflow:

```r
install.packages(c("tidyverse", "readxl", "writexl", "haven", "openxlsx",
                   "knitr", "officer", "mschart", "flextable"))
```

Optional translation additionally requires `googleLanguageR` and an authorized Google translation service account. Its credential file is supplied through `GOOGLE_APPLICATION_CREDENTIALS`, outside the repository. Translation is off by default.

## 2. Try the synthetic preparation example

From the repository root, run:

```sh
Rscript examples/run_demo.R
```

This example needs only `tidyverse`, `readxl` and `writexl`. It creates invented online, paper and dashboard inputs, then executes `qualtrics_data_prep.R` with substituted country and path settings. The preparation logic is unchanged. It checks retained counts, recoding, missing values, selected output fields, Excel read-back and rejection of duplicate response IDs and conflicting dashboard recodes.

The example writes three public demonstration files under `examples/output/`: `synthetic_checks.csv`, `synthetic_qa_counts.csv` and `synthetic_response_counts.png`. It removes its temporary inputs and respondent-level workbooks on exit. It does **not** run the statistical appendices, translation or PowerPoint generation.

## 3. Supply local inputs

Use the repository or a country R project as the working directory. Paths are relative to that project root, not to `scripts/`.

```text
project/
  scripts/                         seven core source files
  Survey Data/
    raw/                           online/paper exports, SAV labels, optional dashboard
    <historical survey file>        optional Excel or CSV input
    COS FY26 Qualitative Template.xlsx
    FY26 report template.pptx
  Output/                          generated analytical workbooks and presentation
```

Create `Survey Data/` and place inputs locally before running. `Output/` is created by the export scripts. Both directories are excluded from version control.

| Input | Requirements |
| --- | --- |
| Online/paper exports | Numeric-coded Qualtrics Excel exports with matching column names when combining modes. Preparation uses `Progress`, `ResponseId`, `Q1`, configured question columns and the configured online authenticator column. Paper ordering uses `RecordedDate`. Review the extra header-row settings. |
| Dashboard, if used | An Excel sheet named by `dashboard_sheet` (default `Completed`), with the configured authenticator and stakeholder-recode columns. The resolved-ID column is optional. Conflicting recodes for one ID stop processing. |
| Questionnaire labels | A labelled SPSS `.sav` file containing variable/value labels for every analyzed question. The Instrument also reads the cleaned quantitative Excel file. |
| Historical data, if used | Excel or CSV data with the mapped scale items and historical stakeholder variable. Review equivalence, recoding and any skip rules before enabling comparisons. |
| Qualitative template | A blank Excel workbook with the configured worksheet (default `Qualitative comments`). Data are written from row 4, column 1. |
| Presentation template | A compatible blank PPTX with the expected slide indices, dimensions and layout. Chart positions are specified in the report code. |

The preparation outputs retain response and fieldwork identifiers for reconciliation. They are not anonymized public datasets; keep respondent-level files local.

## 4. Review country settings

The source files contain Uganda/FY26 settings. These are an example configuration, not settings that apply to every survey.

| File | Configuration to review |
| --- | --- |
| Preparation | `country_name`, `current_year`, input/output paths, `progress_cutoff`, header rows, ID fields, dashboard labels and `qual_cols`. Retention uses progress **greater than** the cutoff. Set `file_paper <- NULL` for online-only data and `file_dashboard <- NULL` when no dashboard is needed. |
| Instrument | `sav_file`, `excel_file`, `open_end`, single-choice/scale/multiple-selection families, `label_overrides`, `multiselect_missing_as_zero` and `question_vars` report mappings. The cleaned data must include `Q1`, `Q2` and `Q3`. |
| Appendix A | `output_file_A`; question classifications come from the Instrument. |
| Appendix B | `stakeholder_labels`, `exclude_q1`, `merge_q1`, `group_label_overrides`, `exclude_questions_B` and `legacy_single_choice_anova`. |
| Appendix C | Historical path/year, `history_mapping`, `history_q1_var`, `history_q1_map` and `history_filter`. Set `history_mapping_reviewed <- TRUE` only after checking these mappings. |
| Qualitative | `TEMPLATE_PATH`, `DATA_PATH`, `OUTPUT_PATH`, worksheet name, `kpi_qual`, open-ended codes and translation settings. The script uses stakeholder labels defined in Appendix B. |
| Report | PPTX path, `output_file`, `slide_ids`, `skip_slides`, question tags and cross-year stakeholder mappings. Set `template_layout_reviewed <- TRUE` after inspecting the template. If skipping Appendix C, set `use_history <- FALSE`. |

Report slide 15 additionally needs benchmark data and reviewed benchmark codes; it is skipped by default. Slide 22 requires the mapped unified-leadership questions and is also skipped by default. Skipped slides remain in the exported presentation and must be completed or removed manually.

## 5. Run in a shared R session

Start a fresh R session with the project root as `getwd()`. Run the files below in order. The Instrument creates question metadata and data objects used by later files; Appendix B supplies stakeholder objects used by the qualitative and report scripts. Appendix C supplies historical objects when `use_history` is enabled.

This console sequence extracts the R Markdown code to temporary files and executes it in the same session. Review all settings before running it:

```r
# Run from the project root, where scripts/ and Survey Data/ are located.
stopifnot(dir.exists("scripts"), dir.exists("Survey Data"))
source("scripts/qualtrics_data_prep.R")

instrument_code <- tempfile(fileext = ".R")
knitr::purl("scripts/Instrument file_FY26_v.01_3.Rmd",
            output = instrument_code, documentation = 0, quiet = TRUE)
source(instrument_code, local = .GlobalEnv, chdir = FALSE)
unlink(instrument_code)

source("scripts/Appendix_A_labels_05-08-25.R")
source("scripts/Appendix_B_labels_08-29-24.R")
source("scripts/Appendix_C_labels_05-08-25.R") # Omit if use_history is FALSE.
source("scripts/Qualitative_analysis_FY26_translation added.R")

report_code <- tempfile(fileext = ".R")
knitr::purl("scripts/Report template_FY26_v.01_3.Rmd",
            output = report_code, documentation = 0, quiet = TRUE)
source(report_code, local = .GlobalEnv, chdir = FALSE)
unlink(report_code)
```

Alternatively, run all R Markdown chunks interactively while retaining the same session and project-root working directory. Do not knit the report in a new isolated session without supplying its upstream objects. Both R Markdown headers specify HTML; the PowerPoint is written explicitly by `officer` in the report's final export chunk.

With an existing compatible cleaned dataset, preparation may be omitted: set the Instrument's country/year, input path and open-ended codes explicitly. If no qualitative template is available, its extraction step can be omitted; the PowerPoint script does not consume that workbook. Output files at the configured paths are overwritten when rerun.

## 6. Interpret and verify outputs

- Scale summaries use valid 1–10 ratings. Code 11 is counted as Don't Know where applicable; blanks and `-99` are missing. Binary zeros and valid nominal categories are retained.
- With `multiselect_missing_as_zero <- TRUE`, missing option cells become zero only for respondents with at least one non-missing option in that question family. Entirely unanswered families remain missing. Confirm this matches the questionnaire's skip logic.
- Stakeholder comparisons use ordinary one-way ANOVA for scale and binary items. ANOVA on single-choice category codes is disabled by default. Historical comparisons cover only explicitly mapped scale items. The code does not apply survey weights or a complex sampling-design adjustment.
- Quantitative and full preparation exports should have matching response IDs. Reconcile raw, excluded and retained counts, then verify labels, recodes, response bases and a selection of statistics independently.
- Inspect the exported PowerPoint's chart data, placement, titles, dates and sample sizes. Narrative and qualitative interpretation require manual work. Without historical data, review historical captions and layouts; skipped/template-only slides remain present. The rating-distribution helper produces editable stacked bars, not native doughnut charts.

All seven core files passed R syntax checks. The included synthetic preparation example passed 11 checks. A complete execution of the statistical appendices and PowerPoint report with compatible inputs and templates has not been verified; no such sample reports are included.
