================================================================================
                          RBCIndiecsSight
         Competency-Aligned Gamification for Red Blood Cell Indices
================================================================================

OVERVIEW
--------
RBCIndiecsSight is an interactive, three-tier educational game built in R Shiny
to help medical students practice calculating, classifying, and quality-checking
Red Blood Cell (RBC) indices:
  - MCV  (Mean Corpuscular Volume)
  - MCH  (Mean Corpuscular Hemoglobin)
  - MCHC (Mean Corpuscular Hemoglobin Concentration)

There is no public leaderboard. Progression is self-paced and mastery-based.


HOW TO RUN THE APP
------------------
1. Open R or RStudio.
2. Save the app script as `app.R` in a dedicated folder.
3. Run the app using the "Run App" button in RStudio, or execute:
       shiny::runApp()
4. Any missing required packages (shiny, bslib, ggplot2, DT) will be installed
   automatically on first launch.


REFERENCE RANGES & FORMULAS
---------------------------
Reference Ranges (Source: Ghai's Textbook of Practical Physiology, 11th Ed., Jaypee):
  - MCV  : 74 - 95 um^3
  - MCH  : 27 - 32 pg
  - MCHC : 30 - 38 %

Calculation Formulas:
  - MCV  (um^3) = (Hematocrit [%] x 10) / RBC count [millions/uL]
  - MCH  (pg)   = (Hemoglobin [g/dL] x 10) / RBC count [millions/uL]
  - MCHC (%)    = (Hemoglobin [g/dL] x 100) / Hematocrit [%]


HOW TO PLAY (THREE PROGRESSIVE TIERS)
-------------------------------------
Tier 1: Lab Bench (Calculation & Units)
  - Goal: Calculate MCV, MCH, and MCHC from the raw CBC values (RBC, Hb, Hct).
  - Enter your answers (accepted margin of error: +/- 0.5).
  - Click "Check Answer" for immediate feedback on any formula errors.
  - Click "Next Case" to load a new patient case.
  - Unlock Rule: Any 3 correct calculations (not necessarily consecutive)
    unlock Tier 2.

Tier 2: Morphology Detective (Pattern Recognition)
  - Goal: Classify the patient's single-RBC visualization and calculated
    indices by size (Microcytic / Normocytic / Macrocytic) and
    hemoglobinization (Hypochromic / Normochromic).
  - Hint Tokens: You have 2 optional Hint Tokens if you need a clue on the
    reference cutoffs.
  - Click "Submit Classification" to check your answer, then "Next Case" to
    continue. Cases progress from clear-cut to borderline values.
  - Unlock Rule: Any 3 correct classifications (not necessarily consecutive)
    unlock Tier 3.

Tier 3: Edge-Case Triage (Quality Control)
  - Goal: Review a lab report and flag physiologically impossible or spurious
    MCHC values (> 38.0%) that indicate pre-analytical or laboratory artifacts
    (such as cold agglutinins, in vitro hemolysis, or severe lipemia).
  - Select whether the report is valid or requires a QC flag, then click
    "Submit Triage Decision".
  - Completion: Complete 2 accurate triage decisions to master Tier 3.


MASTERY LOG & REPORT EXPORT
---------------------------
Open the "Mastery Log & Export" tab to:
  1. View your personal bar chart of Cases Used vs. Correct per tier.
  2. Review your attempt history table.
  3. Enter your Student Name and Roll Number.
  4. Export your results as a CSV log or a formatted PDF summary report.


AUTHOR & DISCLAIMER
-------------------
Prepared by:
Dr. Himel Mondal
Physiology, AIIMS Deoghar
Email: himel.physiology@aiimsdeoghar.edu.in

Disclaimer: For medical educational purpose only.
