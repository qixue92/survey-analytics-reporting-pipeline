# Synthetic demonstration of the actual data-preparation module.
# Run from the repository root: Rscript examples/run_demo.R
# All input rows are invented. No original survey data or templates are used.
# This exercises data preparation only, not the complete seven-module workflow.

required_packages <- c("tidyverse", "readxl", "writexl")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
  logical(1), quietly = TRUE)]
if (length(missing_packages)) stop("Install required packages: ",
  paste(missing_packages, collapse = ", "))

script_path <- file.path("scripts", "qualtrics_data_prep.R")
if (!file.exists(script_path)) stop("Run this demonstration from the repository root.")
output_dir <- file.path("examples", "output")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
demo_dir <- tempfile("synthetic-survey-")
dir.create(demo_dir)

run_demo <- function() {
  on.exit(unlink(demo_dir, recursive = TRUE), add = TRUE)
  raw_dir <- file.path(demo_dir, "raw")
  dir.create(raw_dir)
  input_paths <- list(
    online = file.path(raw_dir, "synthetic_online.xlsx"),
    paper = file.path(raw_dir, "synthetic_paper.xlsx"),
    dashboard = file.path(raw_dir, "synthetic_dashboard.xlsx")
  )
  qualitative_variables <- c("B1", "B4", "C5", "D8", "E1", "G4")
  make_rows <- function(ids, progress, stakeholder, familiarity, mode) {
    n <- length(ids)
    d <- data.frame(
      StartDate = rep("2026-01-01 09:00:00", n),
      RecordedDate = sprintf("2026-01-01 10:%02d:00", seq_len(n)),
      Progress = as.character(progress),
      ResponseId = paste0("SYNTHETIC_", mode, "_", ids),
      RecipientLastName = as.character(ids),
      RecipientEmail = paste0("synthetic-", ids, "@example.invalid"),
      IPAddress = rep("192.0.2.1", n),
      Q1 = as.character(stakeholder), Q2 = as.character(familiarity),
      Q3 = rep(c("1", "2"), length.out = n),
      Q4_1 = rep(c("1", "0"), length.out = n),
      Q4_2 = rep(c("0", "1"), length.out = n),
      Q1_TEXT = rep("Synthetic free-text field", n),
      stringsAsFactors = FALSE
    )
    for (v in qualitative_variables) d[[v]] <- rep("Synthetic comment only", n)
    d
  }
  add_header <- function(d) {
    header <- as.data.frame(setNames(as.list(rep("Question text", ncol(d))),
      names(d)), stringsAsFactors = FALSE)
    header$StartDate <- "Start Date"
    rbind(header, d)
  }
  online <- make_rows(101:104, c(100, 80, 10, NA), c(10, 7, 3, 6),
    c(8, -99, 5, 7), "ONLINE")
  paper <- make_rows(201:203, c(100, 90, 5), c(6, 9, 3),
    c(6, 9, 4), "PAPER")
  dashboard <- data.frame(
    `ID/Authenticator` = c("101.0", "102"),
    Resolved_ID = c("SYNTHETIC-RESOLVED-101", ""),
    Q1_Recoded = c(
      "Government Institution: Employee of a Ministry / Ministerial Department / Project Implementation Unit / Independent Government Institution (e.g., Central Bank, Regulatory or Oversight Agency) / Judiciary / State-Owned Enterprise",
      "Private Sector: Private Company / Financial Sector Organization / Private Bank"
    ), check.names = FALSE, stringsAsFactors = FALSE
  )
  write_inputs <- function(online_rows = online, paper_rows = paper,
                           dashboard_rows = dashboard) {
    writexl::write_xlsx(add_header(online_rows), input_paths$online)
    writexl::write_xlsx(add_header(paper_rows), input_paths$paper)
    writexl::write_xlsx(list(Completed = dashboard_rows), input_paths$dashboard)
  }
  overrides <- list(
    country_name = "Synthetic Example", current_year = "FY26",
    file_online = input_paths$online, file_paper = input_paths$paper,
    file_dashboard = input_paths$dashboard,
    survey_output = file.path(demo_dir, "synthetic_quantitative.xlsx"),
    full_output = file.path(demo_dir, "synthetic_with_comments.xlsx"),
    progress_cutoff = 19, header_rows = 1L,
    header_start_label = "Start Date", paper_id_start = 101L
  )
  expressions <- parse(script_path)
  run_preparation <- function() {
    env <- new.env(parent = globalenv())
    # Evaluate the original expressions in order. Only top-level configuration
    # assignments are substituted; functions and analytical logic are unchanged.
    for (expr in expressions) {
      is_assignment <- is.call(expr) && identical(expr[[1]], as.name("<-")) &&
        is.symbol(expr[[2]])
      name <- if (is_assignment) as.character(expr[[2]]) else ""
      if (name %in% names(overrides)) {
        assign(name, overrides[[name]], envir = env)
      } else {
        eval(expr, envir = env)
      }
    }
    env
  }
  checks <- data.frame(check = character(), result = character())
  record <- function(name, condition) {
    if (!isTRUE(condition)) stop("Synthetic check failed: ", name)
    checks[nrow(checks) + 1L, ] <<- c(name, "PASS")
  }
  write_inputs()
  result <- run_preparation()
  full <- result$final_data
  quantitative <- result$final_quan
  record("Online and paper rows retained (2 + 2 = 4)", nrow(full) == 4L &&
    sum(full$`Survey Mode` == "Online") == 2L &&
    sum(full$`Survey Mode` == "Paper") == 2L)
  record("Low or missing progress excluded", nrow(result$low_progress) == 3L)
  record("Dashboard label recoded to Q1 = 3", full$Q1[1] == 3)
  record("Authenticator normalized and resolved ID retained",
    full$`Fieldwork ID`[1] == "SYNTHETIC-RESOLVED-101")
  record("Minus-99 numeric missing code converted to NA", is.na(full$Q2[2]))
  record("Quantitative export excludes comments and contact metadata",
    !any(c(qualitative_variables, "Q1_TEXT", "RecipientEmail", "IPAddress",
      "RecipientLastName") %in% names(quantitative)))
  record("Full export excludes contact metadata",
    !any(c("RecipientEmail", "IPAddress", "RecipientLastName") %in% names(full)))
  record("Quantitative and full export IDs match", identical(full$ID, quantitative$ID))
  reread <- readxl::read_excel(overrides$survey_output)
  record("Generated Excel workbook reads back with four rows", nrow(reread) == 4L)

  # Negative cases must be rejected by the original module before export.
  duplicate_online <- online
  duplicate_online$ResponseId[2] <- duplicate_online$ResponseId[1]
  write_inputs(online_rows = duplicate_online)
  duplicate_error <- tryCatch({run_preparation(); ""},
    error = function(e) conditionMessage(e))
  record("Duplicate response IDs rejected",
    grepl("Missing or duplicate Qualtrics ResponseId", duplicate_error, fixed = TRUE))
  conflict_dashboard <- rbind(dashboard, dashboard[1, , drop = FALSE])
  conflict_dashboard$Q1_Recoded[3] <- "Media"
  write_inputs(dashboard_rows = conflict_dashboard)
  conflict_error <- tryCatch({run_preparation(); ""},
    error = function(e) conditionMessage(e))
  record("Conflicting dashboard recodes rejected",
    grepl("Conflicting dashboard recodes", conflict_error, fixed = TRUE))

  qa <- as.data.frame(result$qa_counts)
  qa$data_type <- "SYNTHETIC"
  write.csv(qa, file.path(output_dir, "synthetic_qa_counts.csv"), row.names = FALSE)
  write.csv(checks, file.path(output_dir, "synthetic_checks.csv"), row.names = FALSE)
  png(file.path(output_dir, "synthetic_response_counts.png"), width = 1200,
    height = 700, res = 120)
  par(mar = c(6, 4, 4, 1))
  barplot(qa$n, names.arg = qa$stage, col = c("#64748B", "#0F766E", "#64748B",
    "#0F766E", "#2563EB"), ylim = c(0, 5), las = 1,
    main = "Synthetic data preparation: response counts", ylab = "Synthetic rows")
  mtext("Invented demonstration inputs; data preparation only", side = 1,
    line = 4, cex = 0.85)
  dev.off()
  print(checks, row.names = FALSE)
  cat("\nCompleted", nrow(checks), "checks using synthetic data.\n",
      "Aggregate outputs:", output_dir, "\n",
      "Temporary inputs and respondent-level workbooks are removed.\n",
      "Statistical appendices and PowerPoint generation were not run.\n")
}
run_demo()
