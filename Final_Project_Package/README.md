# Work Arrangement and Annual Compensation Among Software Developers
STAT 40001 / STAT 50001 — Fall 2026, Purdue University Northwest

Nick Steltzner, Monish Gasikanti, Motasem Amereh

## Start here
- `Final_Presentation.pptx`: presentation, 16 main slides + 2 backup slides. Speaker notes are embedded. Main talk target 9:40, with time reserved for transitions.
- `Final_Report.docx`: Nine-page written report, including appendix and references.
- `Final Project.R` and `Download_Files.R`: analysis and download scripts
- `Final_Results/`: archived CSV/PNG/TXT results from the repository snapshot; `Additional_Tests.csv` records the two later tests verified in the supplied R console output.
- `figures/`: chart assets used by the report and presentation, including charts redrawn from the saved CSVs for readability. These are not new statistical estimates.

## Run the analysis
1. Extract the package to a folder. In RStudio, set the working directory to that folder (Session > Set Working Directory > Choose Directory).
2. Run `source("Download_Files.R")` to create and populate `data/` with the six source CSVs. If you already have them, copy them to `data/` using their expected names.
3. Run `source("Final Project.R", echo=TRUE)`. The analysis uses base R. It writes results to `Final_Results/`.
4. Compare the new summaries with the archived results. The optional `reference_results` validation may report that reference files are missing; that is expected if the optional folder is absent. The report/deck use saved results; if newly calculated results change, update the report, chart assets and slides to match.

## Sources and verification
- Stack Overflow Developer Survey: https://survey.stackoverflow.co/
- Official public archive: https://github.com/StackExchange/Survey/tree/main/packages/archive
- TidyTuesday 2024-09-03: https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-09-03
