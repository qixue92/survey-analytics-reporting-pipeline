# Survey Analytics & Automated Reporting

A reusable R workflow for multi-country stakeholder surveys, connecting mixed-mode data preparation, statistical analysis and editable reporting.

## Overview

Survey programs need consistent analysis across countries while accommodating differences in questionnaires, stakeholder groups and reporting cycles. This project brings those requirements into a staged workflow: combine online and digitized paper responses, validate questionnaire coding, compare responses across groups and years, and populate Excel workbooks and PowerPoint charts.

Country-specific paths, question mappings and reporting settings sit near the beginning of each source file. The analytical logic remains visible and configurable, so adapting a survey does not require rebuilding the workflow. This is a personal portfolio project drawing on practical stakeholder survey work; it does not imply institutional endorsement.

## Workflow

```mermaid
flowchart TD
    A[Online and digitized paper responses] --> B[Preparation and quality checks]
    B --> C[Questionnaire and variable mapping]
    C --> D[Descriptive and stakeholder analysis]
    C --> E[Historical comparisons]
    C --> F[Open-ended response extraction]
    D --> G[Excel analytical workbooks]
    E --> G
    F --> G
    D --> H[Editable PowerPoint charts and tables]
    E --> H
```

Seven source files implement these stages in a shared R session. The report uses upstream R objects; it does not import the exported analytical workbooks.

| Order | Purpose | Source file |
| --- | --- | --- |
| 1 | Clean, validate and combine survey responses | [qualtrics_data_prep.R](scripts/qualtrics_data_prep.R) |
| 2 | Map question types, labels and report variables | [Instrument file_FY26_v.01_3.Rmd](scripts/Instrument%20file_FY26_v.01_3.Rmd) |
| 3 | Calculate descriptive statistics | [Appendix_A_labels_05-08-25.R](scripts/Appendix_A_labels_05-08-25.R) |
| 4 | Compare stakeholder groups | [Appendix_B_labels_08-29-24.R](scripts/Appendix_B_labels_08-29-24.R) |
| 5 | Compare mapped indicators across years | [Appendix_C_labels_05-08-25.R](scripts/Appendix_C_labels_05-08-25.R) |
| 6 | Organize open-ended responses; optionally translate | [Qualitative_analysis_FY26_translation added.R](scripts/Qualitative_analysis_FY26_translation%20added.R) |
| 7 | Populate a PowerPoint template | [Report template_FY26_v.01_3.Rmd](scripts/Report%20template_FY26_v.01_3.Rmd) |

Historical comparisons require reviewed question mappings. Translation is optional and disabled by default. Open-ended responses are prepared for human review; the code does not perform thematic coding.

## Technical stack

| Area | Tools and methods |
| --- | --- |
| Data preparation | R, tidyverse, readxl, haven |
| Analysis | Descriptive statistics, stakeholder disaggregation, one-way ANOVA, cross-year comparisons |
| Analysis documents | R Markdown, knitr |
| Excel outputs | openxlsx, writexl |
| Presentation automation | officer, mschart, flextable |

## Deliverables

With compatible inputs and templates, the workflow is designed to produce:

- Integrated quantitative and qualitative datasets with traceable response identifiers.
- Descriptive tables with valid sample sizes, means, standard deviations and response distributions.
- Stakeholder and historical comparison workbooks.
- A workbook of open-ended responses and selected respondent characteristics.
- Editable PowerPoint charts and tables for review and interpretation.

These describe the full workflow's intended outputs. The included demonstration covers data preparation only.

## Run the project

See [USAGE.md](USAGE.md) for dependencies, inputs, configuration and execution order.

To try the [synthetic demonstration](examples/run_demo.R), install its three dependencies (`tidyverse`, `readxl`, `writexl`) and run from the repository root:

```sh
Rscript examples/run_demo.R
```

The demonstration executes the original preparation logic with invented inputs and local path settings. Eleven checks passed, including mixed-mode integration, recoding, missing values and rejection of duplicate response IDs. The [check results](examples/output/synthetic_checks.csv) and [aggregate counts](examples/output/synthetic_qa_counts.csv) are included.

![Synthetic data preparation response counts](examples/output/synthetic_response_counts.png)

## Inputs and verification

Original survey records, credentials and project-specific templates are not included. All seven core files passed R syntax checks. Statistical appendices and PowerPoint generation have not been validated through a complete run with compatible inputs and templates. Generated reports require review of analytical results, narrative text and slide layout before use.
