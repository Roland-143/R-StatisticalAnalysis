FINAL PROJECT | STAT 40001 / STAT 50001
Work Arrangement and Annual Compensation Among Software Developers
Nick Steltzner, Monish Gasikanti, Motasem Amereh
Fall 2026

FILES
-----
Final Project.R
    Base-R analysis, using the same survey and crosswalk as the midterm.
    Produces statistical output, CSV tables, and PNG figures in Final_Results.

Final Report.Rmd
    Written final-project report with calculated results and graphs inserted
    when knitted to Word. No manually invented adjusted statistics.

Final Presentation.Rmd
    Automatically populated PowerPoint presentation (16 slides including title).
    Knit this if you prefer a generated deck with actual analysis results.
    It uses the default Pandoc PowerPoint theme. The separate outline includes
    a more deliberately formatted layout and speaker notes.

Final Presentation Outline.pptx
    Editable 16-slide presentation outline with original midterm results,
    approximate new ANOVA results from rounded summary statistics, speaker
    notes, and placeholders for the new models. Use this as the presentation
    template, or use the automatically generated deck and transfer the notes.

HOW TO RUN
----------
1. Extract all files to one folder. Open Final Project.R in RStudio.
2. Set the working directory to this folder
   (Session > Set Working Directory > To Source File Location).
3. Source the script, or click Source. Base R is enough for the analysis.
   The first run downloads the two original TidyTuesday CSV files using the
   URLs already used in the midterm. It caches them in the same folder.
   If downloads are blocked, manually download these two CSVs from:
   https://github.com/rfordatascience/tidytuesday/tree/main/data/2024/2024-09-03
   Required files:
     stackoverflow_survey_single_response.csv
     qname_levels_single_response_crosswalk.csv
   Keep their exact filenames next to Final Project.R.
4. Check Final_Results/Presentation_Results.txt. Compare the initial counts
   with the midterm (65,437, 21,541, 20,631). Inspect the new estimates.
5. Install the report/presentation packages if needed:
   install.packages(c("rmarkdown","knitr"))
   Open Final Report.Rmd and Knit to Word. Open Final Presentation.Rmd
   and Knit to PowerPoint if you prefer the automatically populated slides.
   RStudio provides Pandoc for these formats.
6. Read the generated report and examine the original-scale and log-scale
   diagnostic plots. Add a short statement about what the actual plots show
   (curvature, unequal residual spread, Q-Q departures, influential cases).
   Check that the results justify each conclusion. No new coefficient or
   diagnostic interpretation is treated as verified before the script runs.

PRESENTATION PLAN (10 MINUTES + 2–3 MINUTES FOR QUESTIONS)
---------------------------------------------------------
The course's Presentation Guidelines specify at most 20 slides and that each
group member must speak. The group names are taken from STAT 40001_Final
Projects.docx in the course archive. The allocation below is a suggested plan;
adjust it with your group.

Nick: slides 1–6, 3:25
    Greeting, motivation, objectives, source/preparation, salary distributions,
    and the midterm salary-category result.
Monish: slides 7–11, 3:15
    Experience correlation, ANOVA, Tukey/Welch-Holm, worldwide ANCOVA,
    and the US model including the interaction test.
Motasem: slides 12–16, 3:20
    Changes in adjusted salary gaps, model diagnostics and sensitivity,
    prediction, conclusions and questions.
Total: 10:00. Practice the handoffs and keep question time separate.

HOW TO COMPLETE THE EDITABLE OUTLINE
-----------------------------------
Slide 4: add worldwide and US experience sample sizes from the results text.
Slides 5–9: confirm the reproduced baseline statistics and ANOVA/Tukey results.
Slide 10: use 04_AdjustedDifferences.csv and 09_Tests.csv for worldwide results.
Slide 11: replace the placeholder with 05_USExperience.png. State the US
          interaction and joint work-arrangement p-values from 09_Tests.csv.
Slide 12: insert 06_AdjustedDifferences.png; discuss how the gaps changed.
Slide 13: insert the model R-squared, untrimmed and log sensitivity results
          from 05_USUntrimmed.csv, 06_LogRatios.csv, 08_ModelQuality.csv.
          Review 07_USDiagnostics.png and 08_LogDiagnostics.png. If time
          permits, show one diagnostic graphic rather than listing numbers.
Slide 14: insert 09_USPredictions.png and interpret the mean intervals.
Slide 15: replace the pending bullet with the actual adjusted US conclusion.
Remove every "INSERT AFTER R RUN" panel and "after R runs" instruction
before presenting. The automatic Rmd deck populates the statistics/graphs
without manual copy-pasting, but still requires review of diagnostics and
presentation pacing.

NEW UNADJUSTED RESULTS (independently calculated from midterm summaries)
------------------------------------------------------------------------
These are approximate because the supplied report rounded means and SDs.
One-way ANOVA: F(2,20628) = 335.71, p < .001.
Welch ANOVA: F(2,9712.97) = 375.91, p < .001.
All three Welch-Holm pairwise tests: p < .001.
Mean differences in USD:
  Hybrid - In-person: 19,996.86
  Remote - In-person: 26,616.89
  Remote - Hybrid:     6,620.03
Approximate Tukey simultaneous 95% CIs:
  Hybrid - In-person: 17,592.93 to 22,400.79
  Remote - In-person: 24,206.11 to 29,027.67
  Remote - Hybrid:     4,811.92 to  8,428.14
These do not determine whether the experience-adjusted association remains.

QUESTIONS TO PREPARE FOR
------------------------
Why Welch ANOVA as well as classical ANOVA and Tukey HSD?
    The groups have unequal sizes and different observed SDs. Welch does
    not assume equal group variances, and Holm controls the multiplicity
    of the three separate Welch tests.
Why ANCOVA?
    The midterm correlation suggests experience is relevant. ANCOVA
    compares estimated salaries at the same experience and tests the
    arrangement-by-experience interaction.
Why 10 years?
    A concrete, interpretable experience level within the observed group
    ranges. Centering gives work-arrangement coefficients at that level.
Why restrict to the US?
    Dollar conversions do not remove local labor-market differences.
    The restriction helps comparability but does not remove all confounding.
Why compare trimmed and untrimmed?
    The IQR rule may remove genuine high earners, so it is useful to
    check whether the estimated associations depend on that choice.
Can we claim working remotely causes higher pay?
    No. This is observational and voluntary, and role, employer, geography
    within the US and other variables are not accounted for.
How good is the model?
    Report actual R-squared as in-sample explanatory fit, review residual
    plots, and discuss uncertainty. We did not perform out-of-sample
    validation, so do not claim measured predictive accuracy.

VERIFICATION AND LIMITATIONS
----------------------------
The original uploaded midterm report, midterm R code, Homework 2 and 3,
Exam 1 and 2 code, Lecture 19 (ANOVA/Tukey/assumptions), Lecture 20
(ANCOVA/interactions), final-project rubric and presentation guidelines
were reviewed. The raw Stack Overflow survey and crosswalk CSVs were not
included among the supplied files; web access and an R executable were
not available in the preparation environment. The new ANOVA and pairwise
figures above were computed from the existing reported summary statistics.
The R script was reviewed for syntax structure and internal consistency,
but has not been executed against the survey. The new models and generated
Word/PowerPoint reports therefore need to be run in RStudio before
submission. The editable outline was rendered and visually checked.
