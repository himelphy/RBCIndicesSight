# ==============================================================================
# RBCIndiecsSight: Anemia Ward Challenge (RBC Indices)
# Standalone Single-Script R Shiny Application
# ==============================================================================

# 1. Automated dependency check and installation
required_packages <- c("shiny", "bslib", "ggplot2", "DT")
new_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages, dependencies = TRUE)
}

has_pdf_engine <- requireNamespace("tinytex", quietly = TRUE) || (Sys.which("pdflatex") != "")

library(shiny)
library(bslib)
library(ggplot2)
library(DT)

# 2. Helper functions for case generation and single-RBC visual preview
generate_tier1_case <- function() {
  repeat {
    rbc <- round(runif(1, 2.5, 5.8), 2)          # million/uL
    mcv_target <- runif(1, 62, 108)              # um^3
    hct <- round((rbc * mcv_target) / 10, 1)     # %
    mchc_target <- runif(1, 26.5, 36.8)          # %
    hb <- round((mchc_target * hct) / 100, 1)    # g/dL
    
    mcv <- round((hct * 10) / rbc, 1)
    mch <- round((hb * 10) / rbc, 1)
    mchc <- round((hb * 100) / hct, 1)
    if (mchc <= 38.0 && mchc >= 24.0 && hb >= 5.0 && hb <= 18.0) {
      return(list(rbc = rbc, hb = hb, hct = hct, mcv = mcv, mch = mch, mchc = mchc))
    }
  }
}

generate_tier2_case <- function(difficulty = "clear") {
  if (difficulty == "clear") {
    type <- sample(c("micro_hypo", "normo_normo", "macro_normo"), 1)
    if (type == "micro_hypo") {
      mcv <- round(runif(1, 60, 70), 1)
      mchc <- round(runif(1, 25.0, 28.5), 1)
    } else if (type == "normo_normo") {
      mcv <- round(runif(1, 80, 90), 1)
      mchc <- round(runif(1, 32.0, 35.5), 1)
    } else {
      mcv <- round(runif(1, 100, 114), 1)
      mchc <- round(runif(1, 31.5, 35.0), 1)
    }
  } else {
    mcv <- round(sample(c(runif(1, 71.5, 76.5), runif(1, 92.5, 97.5)), 1), 1)
    mchc <- round(sample(c(runif(1, 28.5, 31.5), runif(1, 35.0, 37.8)), 1), 1)
  }
  rbc <- round(runif(1, 3.0, 5.2), 2)
  hct <- round((rbc * mcv) / 10, 1)
  hb <- round((mchc * hct) / 100, 1)
  mch <- round((hb * 10) / rbc, 1)
  
  size_lbl <- ifelse(mcv < 74, "Microcytic", ifelse(mcv <= 95, "Normocytic", "Macrocytic"))
  chrom_lbl <- ifelse(mchc < 30, "Hypochromic", "Normochromic")
  
  list(rbc = rbc, hb = hb, hct = hct, mcv = mcv, mch = mch, mchc = mchc,
       size = size_lbl, chrom = chrom_lbl, difficulty = difficulty)
}

generate_tier3_case <- function() {
  is_error <- sample(c(TRUE, FALSE), 1, prob = c(0.65, 0.35))
  if (is_error) {
    cause <- sample(c("Cold agglutinins", "In vitro hemolysis", "Severe lipemia"), 1)
    mchc <- round(runif(1, 38.8, 43.5), 1)
    hct <- round(runif(1, 22, 34), 1)
    hb <- round((mchc * hct) / 100, 1)
    rbc <- round(runif(1, 2.5, 4.0), 2)
    mcv <- round((hct * 10) / rbc, 1)
    mch <- round((hb * 10) / rbc, 1)
    return(list(
      rbc = rbc, hb = hb, hct = hct, mcv = mcv, mch = mch, mchc = mchc,
      is_error = TRUE,
      explanation = paste0("Flagged QC error! MCHC (", mchc, "%) exceeds the physiological ceiling of 38.0%. ",
                           "A common artifactual cause is ", tolower(cause), ".")
    ))
  } else {
    c_ok <- generate_tier1_case()
    c_ok$is_error <- FALSE
    c_ok$explanation <- paste0("Valid report. MCHC (", c_ok$mchc, "%) is within the physiological limit (<= 38.0%). ",
                               "No artifactual MCHC error is indicated.")
    return(c_ok)
  }
}

plot_single_rbc <- function(mcv, mchc) {
  radius <- max(0.75, min(1.65, (mcv / 85)^0.55))
  pallor_ratio <- max(0.18, min(0.72, 0.36 + (33 - mchc) * 0.045))
  theta <- seq(0, 2 * pi, length.out = 240)
  
  outer_df <- data.frame(x = radius * cos(theta), y = radius * sin(theta))
  inner_df <- data.frame(x = (radius * pallor_ratio) * cos(theta),
                         y = (radius * pallor_ratio) * sin(theta))
  
  ggplot() +
    geom_polygon(data = outer_df, aes(x = x, y = y),
                 fill = "#D94E5A", color = "#8F222C", linewidth = 1.0) +
    geom_polygon(data = inner_df, aes(x = x, y = y),
                 fill = "#FCE8EA", color = NA, alpha = 0.92) +
    coord_equal(xlim = c(-2.1, 2.1), ylim = c(-2.1, 2.1)) +
    theme_void() +
    theme(
      plot.background = element_rect(fill = "white", color = "#CBD5E1", linewidth = 0.9),
      plot.title = element_text(hjust = 0.5, face = "bold", size = 13, margin = margin(t = 8, b = 4))
    ) +
    labs(title = "Single RBC Visualization (Size & Central Pallor)")
}

build_mastery_plot <- function(log_df) {
  tiers <- c("Tier 1", "Tier 2", "Tier 3")
  summary_df <- do.call(rbind, lapply(tiers, function(t) {
    sub <- log_df[log_df$Tier == t, , drop = FALSE]
    used <- nrow(sub)
    correct <- sum(sub$Result == "Correct")
    data.frame(
      Tier = t,
      Used = used,
      Correct = correct,
      stringsAsFactors = FALSE
    )
  }))
  
  long_df <- rbind(
    data.frame(Tier = summary_df$Tier, Metric = "Cases Used", Count = summary_df$Used),
    data.frame(Tier = summary_df$Tier, Metric = "Correct", Count = summary_df$Correct)
  )
  long_df$Tier <- factor(long_df$Tier, levels = tiers)
  long_df$Metric <- factor(long_df$Metric, levels = c("Cases Used", "Correct"))
  
  ggplot(long_df, aes(x = Tier, y = Count, fill = Metric)) +
    geom_col(position = position_dodge(width = 0.65), width = 0.55) +
    geom_text(aes(label = Count),
              position = position_dodge(width = 0.65),
              vjust = -0.4, size = 4, fontface = "bold") +
    scale_fill_manual(values = c("Cases Used" = "#64748B", "Correct" = "#1E3A5F")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18)), breaks = function(x) unique(floor(pretty(seq(0, (max(x) + 1) * 1.1))))) +
    labs(
      title = "Mastery Log Summary: Cases Used vs. Correct by Tier",
      x = NULL,
      y = "Number of Cases",
      fill = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.title = element_text(face = "bold", color = "#1E3A5F"),
      legend.position = "top"
    )
}

# 3. User Interface
ui <- page_navbar(
  title = "RBCIndiecsSight: RBC Indices",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1E3A5F"),
  
  # Tier 1 Tab
  nav_panel(
    "Tier 1: Lab Bench",
    layout_sidebar(
      sidebar = sidebar(
        title = "Mastery Progress",
        htmlOutput("progress_summary_t1"),
        hr(),
        p(strong("Unlock Rule:"), "Any 3 correct calculations (within ±0.5) unlock Tier 2."),
        p(strong("Reference Ranges:"), br(),
          "MCV: 74–95 μm³", br(),
          "MCH: 27–32 pg", br(),
          "MCHC: 30–38%")
      ),
      card(
        card_header("Raw CBC Input Values"),
        card_body(
          div(
            p(strong("RBC Count: "), textOutput("t1_rbc", inline = TRUE)),
            p(strong("Hemoglobin (Hb): "), textOutput("t1_hb", inline = TRUE)),
            p(strong("Hematocrit (Hct): "), textOutput("t1_hct", inline = TRUE), class = "mb-0")
          )
        )
      ),
      card(
        card_header("Calculate Red Blood Cell Indices"),
        card_body(
          layout_columns(
            col_widths = c(4, 4, 4),
            numericInput("in_mcv", "MCV (μm³)", value = NA, step = 0.1),
            numericInput("in_mch", "MCH (pg)", value = NA, step = 0.1),
            numericInput("in_mchc", "MCHC (%)", value = NA, step = 0.1)
          ),
          actionButton("check_t1", "Check Answer", class = "btn-primary"),
          br(),
          actionButton("next_t1", "Next Case", class = "btn-outline-primary mt-2"),
          br(), br(),
          uiOutput("t1_feedback")
        )
      )
    )
  ),
  
  # Tier 2 Tab
  nav_panel(
    "Tier 2: Morphology Detective",
    layout_sidebar(
      sidebar = sidebar(
        title = "Tier 2 Controls",
        htmlOutput("progress_summary_t2"),
        hr(),
        p(strong("Unlock Rule:"), "Any 3 correct classifications unlock Tier 3."),
        p(strong("Hint Tokens Remaining:"), textOutput("hints_left", inline = TRUE)),
        actionButton("use_hint", "Use 1 Hint Token", class = "btn-warning btn-sm w-100 mb-2"),
        uiOutput("hint_display")
      ),
      uiOutput("t2_gate_ui")
    )
  ),
  
  # Tier 3 Tab
  nav_panel(
    "Tier 3: Edge-Case Triage",
    layout_sidebar(
      sidebar = sidebar(
        title = "Tier 3 Controls",
        htmlOutput("progress_summary_t3"),
        hr(),
        p(strong("Objective:"), "Identify physiologically impossible or spurious MCHC values (> 38.0%) that indicate pre-analytical or lab artifacts.")
      ),
      uiOutput("t3_gate_ui")
    )
  ),
  
  # Mastery Log & Export Tab
  nav_panel(
    "Mastery Log & Export",
    layout_sidebar(
      sidebar = sidebar(
        title = "Student Details & Export",
        textInput("student_name", "Student Name", placeholder = "Enter full name"),
        textInput("student_roll", "Roll Number", placeholder = "Enter roll number"),
        hr(),
        downloadButton("download_log", "Download CSV Log", class = "btn-success w-100 mb-2"),
        downloadButton("download_pdf", "Export Report (PDF)", class = "btn-primary w-100"),
        uiOutput("pdf_status_note")
      ),
      card(
        card_header("Mastery Visualization (Cases Used vs. Correct)"),
        card_body(
          plotOutput("mastery_plot", height = "320px")
        )
      ),
      card(
        card_header("Personal Attempt History (No Public Leaderboard)"),
        card_body(
          DTOutput("log_table")
        )
      )
    )
  ),
  
  # Information Tab
  nav_panel(
    "Information",
    card(
      card_header("About This Module & Reference Standards"),
      card_body(
        h5("Prepared By", class = "text-primary fw-bold"),
        p(
          strong("Dr. Himel Mondal"), br(),
          "Associate Professor, Physiology, AIIMS Deoghar", br(),
          "Email: ", tags$a(href = "mailto:himel.physiology@aiimsdeoghar.edu.in", "himel.physiology@aiimsdeoghar.edu.in")
        ),
        hr(),
        h5("Reference Ranges & Source", class = "text-primary fw-bold"),
        tags$ul(
          tags$li(strong("MCV:"), " 74–95 μm³"),
          tags$li(strong("MCH:"), " 27–32 pg"),
          tags$li(strong("MCHC:"), " 30–38%")
        ),
        p("Normal reference ranges are from ",
          em("Ghai's Textbook of Practical Physiology"),
          ", 11th Edition, Published by Jaypee."),
        hr(),
        h5("How Red Blood Cell Indices Are Calculated", class = "text-primary fw-bold"),
        tags$ul(
          tags$li(strong("MCV (μm³): "), "(Hematocrit [%] × 10) / RBC count [millions/μL]"),
          tags$li(strong("MCH (pg): "), "(Hemoglobin [g/dL] × 10) / RBC count [millions/μL]"),
          tags$li(strong("MCHC (%): "), "(Hemoglobin [g/dL] × 100) / Hematocrit [%]")
        ),
        hr(),
        h5("Progression Rule", class = "text-primary fw-bold"),
        p("In Tiers 1 and 2, any 3 correct answers (not necessarily consecutive) unlock the next tier. Tier 3 completes after 2 accurate quality-control triage decisions.")
      )
    )
  )
)

# 4. Server Logic
server <- function(input, output, session) {
  
  rv <- reactiveValues(
    t1_correct = 0,
    t1_mastered = FALSE,
    t2_correct = 0,
    t2_mastered = FALSE,
    t3_correct = 0,
    t3_mastered = FALSE,
    hints = 2,
    hint_shown = FALSE,
    t1_case = generate_tier1_case(),
    t2_case = generate_tier2_case("clear"),
    t3_case = generate_tier3_case(),
    t1_msg = NULL,
    t2_msg = NULL,
    t3_msg = NULL,
    log = data.frame(
      Time = character(),
      Tier = character(),
      Result = character(),
      Details = character(),
      stringsAsFactors = FALSE
    )
  )
  
  add_log <- function(tier, result, details) {
    new_row <- data.frame(
      Time = format(Sys.time(), "%H:%M:%S"),
      Tier = tier,
      Result = result,
      Details = details,
      stringsAsFactors = FALSE
    )
    rv$log <- rbind(new_row, rv$log)
  }
  
  badge_html <- function(label, correct_count, target, mastered) {
    status <- if (mastered) {
      "<span class='badge bg-success'>Mastered</span>"
    } else {
      paste0("<span class='badge bg-secondary'>", correct_count, " / ", target, " correct</span>")
    }
    HTML(paste0("<strong>", label, ":</strong> ", status))
  }
  
  output$progress_summary_t1 <- renderUI(badge_html("Tier 1", rv$t1_correct, 3, rv$t1_mastered))
  output$progress_summary_t2 <- renderUI(badge_html("Tier 2", rv$t2_correct, 3, rv$t2_mastered))
  output$progress_summary_t3 <- renderUI(badge_html("Tier 3", rv$t3_correct, 2, rv$t3_mastered))
  output$hints_left <- renderText(rv$hints)
  
  # --- TIER 1 ---
  output$t1_rbc <- renderText(paste0(rv$t1_case$rbc, " million/μL"))
  output$t1_hb  <- renderText(paste0(rv$t1_case$hb, " g/dL"))
  output$t1_hct <- renderText(paste0(rv$t1_case$hct, "%"))
  
  advance_t1_case <- function() {
    rv$t1_case <- generate_tier1_case()
    rv$t1_msg <- NULL
    updateNumericInput(session, "in_mcv", value = NA)
    updateNumericInput(session, "in_mch", value = NA)
    updateNumericInput(session, "in_mchc", value = NA)
  }
  
  observeEvent(input$next_t1, {
    advance_t1_case()
  })
  
  observeEvent(input$check_t1, {
    req(input$in_mcv, input$in_mch, input$in_mchc)
    c <- rv$t1_case
    ok_mcv <- abs(input$in_mcv - c$mcv) <= 0.5
    ok_mch <- abs(input$in_mch - c$mch) <= 0.5
    ok_mchc <- abs(input$in_mchc - c$mchc) <= 0.5
    
    if (ok_mcv && ok_mch && ok_mchc) {
      rv$t1_correct <- rv$t1_correct + 1
      if (rv$t1_correct >= 3) rv$t1_mastered <- TRUE
      rv$t1_msg <- div(class = "alert alert-success",
                       strong("Correct! "),
                       paste0("Exact values: MCV = ", c$mcv, " μm³, MCH = ", c$mch, " pg, MCHC = ", c$mchc, "%. "),
                       paste0("Total correct: ", rv$t1_correct, "/3. "),
                       if (rv$t1_mastered) "Tier 2 (Morphology Detective) is now unlocked!")
      add_log("Tier 1", "Correct", paste0("Total correct: ", rv$t1_correct, "/3"))
    } else {
      hints <- c()
      if (!ok_mcv) hints <- c(hints, "MCV = (Hct × 10) / RBC (μm³).")
      if (!ok_mch) hints <- c(hints, "MCH = (Hb × 10) / RBC (pg).")
      if (!ok_mchc) hints <- c(hints, "MCHC = (Hb × 100) / Hct (%).")
      rv$t1_msg <- div(class = "alert alert-danger",
                       strong("Check your unit formulas (progress kept; any 3 correct unlocks Tier 2): "),
                       paste(hints, collapse = " "))
      add_log("Tier 1", "Retry Needed", paste(hints, collapse = " "))
    }
  })
  
  output$t1_feedback <- renderUI(rv$t1_msg)
  
  # --- TIER 2 ---
  observeEvent(input$use_hint, {
    if (rv$hints > 0 && !rv$hint_shown) {
      rv$hints <- rv$hints - 1
      rv$hint_shown <- TRUE
    }
  })
  
  output$hint_display <- renderUI({
    if (rv$hint_shown) {
      div(class = "alert alert-warning p-2 mt-2 small",
          "Clue: MCV < 74 μm³ = Microcytic; 74–95 μm³ = Normocytic; > 95 μm³ = Macrocytic. ",
          "MCHC < 30% = Hypochromic; 30–38% = Normochromic.")
    }
  })
  
  observeEvent(input$next_t2, {
    diff <- if (rv$t2_correct >= 1) "borderline" else "clear"
    rv$t2_case <- generate_tier2_case(diff)
    rv$t2_msg <- NULL
    rv$hint_shown <- FALSE
  })
  
  output$t2_gate_ui <- renderUI({
    if (!rv$t1_mastered) {
      return(card(card_body(
        div(class = "alert alert-info mb-0",
            strong("Locked: "), "Get any 3 accurate calculations in Tier 1 (Lab Bench) to unlock Morphology Detective.")
      )))
    }
    c <- rv$t2_case
    card(
      card_header(paste0("Patient Case (", toupper(c$difficulty), ")")),
      card_body(
        layout_columns(
          col_widths = c(6, 6),
          plotOutput("t2_plot", height = "250px"),
          div(
            h5("Calculated Indices:", class = "fw-bold"),
            p(paste0("MCV: ", c$mcv, " μm³"), br(),
              paste0("MCH: ", c$mch, " pg"), br(),
              paste0("MCHC: ", c$mchc, "%")),
            selectInput("in_size", "Cell Size Classification:",
                        choices = c("Microcytic", "Normocytic", "Macrocytic")),
            selectInput("in_chrom", "Hemoglobinization Classification:",
                        choices = c("Hypochromic", "Normochromic")),
            actionButton("check_t2", "Submit Classification", class = "btn-primary"),
            br(),
            actionButton("next_t2", "Next Case", class = "btn-outline-primary mt-2")
          )
        ),
        br(),
        uiOutput("t2_feedback")
      )
    )
  })
  
  output$t2_plot <- renderPlot({
    req(rv$t2_case)
    plot_single_rbc(rv$t2_case$mcv, rv$t2_case$mchc)
  })
  
  observeEvent(input$check_t2, {
    c <- rv$t2_case
    if (input$in_size == c$size && input$in_chrom == c$chrom) {
      rv$t2_correct <- rv$t2_correct + 1
      if (rv$t2_correct >= 3) rv$t2_mastered <- TRUE
      rv$t2_msg <- div(class = "alert alert-success",
                       strong("Accurate classification! "),
                       paste0("This case is ", c$size, " / ", c$chrom, ". "),
                       paste0("Total correct: ", rv$t2_correct, "/3. "),
                       if (rv$t2_mastered) "Tier 3 (Edge-Case Triage) is now unlocked!")
      add_log("Tier 2", "Correct", paste0(c$size, " / ", c$chrom, " (", c$difficulty, ")"))
    } else {
      rv$t2_msg <- div(class = "alert alert-danger",
                       strong("Mismatch (progress kept; any 3 correct unlocks Tier 3): "),
                       paste0("Expected ", c$size, " / ", c$chrom, " based on MCV = ", c$mcv, " μm³ and MCHC = ", c$mchc, "%."))
      add_log("Tier 2", "Retry Needed", paste0("Entered ", input$in_size, "/", input$in_chrom))
    }
  })
  
  output$t2_feedback <- renderUI(rv$t2_msg)
  
  # --- TIER 3 ---
  observeEvent(input$next_t3, {
    rv$t3_case <- generate_tier3_case()
    rv$t3_msg <- NULL
  })
  
  output$t3_gate_ui <- renderUI({
    if (!rv$t2_mastered) {
      return(card(card_body(
        div(class = "alert alert-info mb-0",
            strong("Locked: "), "Master Tier 2 (Morphology Detective) to unlock Edge-Case Triage.")
      )))
    }
    c <- rv$t3_case
    card(
      card_header("Quality Control (QC) Lab Report"),
      card_body(
        div(
          p(strong("RBC Count: "), paste0(c$rbc, " million/μL")),
          p(strong("Hemoglobin (Hb): "), paste0(c$hb, " g/dL")),
          p(strong("Hematocrit (Hct): "), paste0(c$hct, "%")),
          p(strong("Reported MCV: "), paste0(c$mcv, " μm³")),
          p(strong("Reported MCH: "), paste0(c$mch, " pg")),
          p(strong("Reported MCHC: "), paste0(c$mchc, "%"), class = "text-danger fw-bold")
        ),
        radioButtons("in_qc", "Does this report require a QC flag for an impossible/spurious MCHC?",
                     choices = c("Valid report (no MCHC QC error)" = "valid",
                                 "Flag QC error (MCHC > 38.0%; suspect artifact)" = "error")),
        actionButton("check_t3", "Submit Triage Decision", class = "btn-primary"),
        br(),
        actionButton("next_t3", "Next Case", class = "btn-outline-primary mt-2"),
        br(), br(),
        uiOutput("t3_feedback")
      )
    )
  })
  
  observeEvent(input$check_t3, {
    c <- rv$t3_case
    expected <- if (c$is_error) "error" else "valid"
    if (input$in_qc == expected) {
      rv$t3_correct <- rv$t3_correct + 1
      if (rv$t3_correct >= 2) rv$t3_mastered <- TRUE
      rv$t3_msg <- div(class = "alert alert-success", strong("Correct triage! "), c$explanation)
      add_log("Tier 3", "Correct", paste0("MCHC = ", c$mchc, "%"))
    } else {
      rv$t3_msg <- div(class = "alert alert-danger", strong("Incorrect triage. "), c$explanation)
      add_log("Tier 3", "Retry Needed", paste0("MCHC = ", c$mchc, "%"))
    }
  })
  
  output$t3_feedback <- renderUI(rv$t3_msg)
  
  # --- MASTERY LOG, VISUALIZATION & PDF EXPORT ---
  output$mastery_plot <- renderPlot({
    build_mastery_plot(rv$log)
  })
  
  output$log_table <- renderDT({
    datatable(rv$log, options = list(pageLength = 10, dom = "tip"), rownames = FALSE)
  })
  
  output$pdf_status_note <- renderUI({
    if (!has_pdf_engine) {
      div(class = "small text-muted mt-2",
          "Note: PDF export uses base R pdf() fallback if LaTeX/tinytex is not installed.")
    }
  })
  
  output$download_log <- downloadHandler(
    filename = function() {
      paste0("RBCIndiecsSight_mastery_log_", Sys.Date(), ".csv")
    },
    content = function(file) {
      out_df <- rv$log
      out_df$Student_Name <- input$student_name
      out_df$Roll_Number <- input$student_roll
      write.csv(out_df, file, row.names = FALSE)
    }
  )
  
  output$download_pdf <- downloadHandler(
    filename = function() {
      paste0("RBCIndiecsSight_Report_", Sys.Date(), ".pdf")
    },
    content = function(file) {
      plot_file <- tempfile(fileext = ".png")
      png(plot_file, width = 1600, height = 900, res = 200, bg = "white")
      print(build_mastery_plot(rv$log))
      dev.off()
      
      student_nm <- if (nzchar(trimws(input$student_name))) input$student_name else "Not provided"
      student_rl <- if (nzchar(trimws(input$student_roll))) input$student_roll else "Not provided"
      report_dt  <- as.character(Sys.Date())
      
      pdf(file, width = 8.27, height = 11.69) # A4
      plot.new()
      par(mar = c(0.5, 0.6, 0.5, 0.6))
      
      # Title
      text(0.0, 0.96, "RBCIndiecsSight", adj = c(0, 1), cex = 2.0, font = 2, col = "#1E3A5F")
      text(0.0, 0.915, "Competency-Aligned Gamification Report: Red Blood Cell Indices",
           adj = c(0, 1), cex = 1.05, col = "#475569")
      segments(0.0, 0.885, 1.0, 0.885, col = "#1E3A5F", lwd = 2)
      
      # Metadata
      text(0.0, 0.85, paste0("Student Name: ", student_nm), adj = c(0, 1), cex = 1.15, font = 2)
      text(0.0, 0.815, paste0("Roll Number:  ", student_rl), adj = c(0, 1), cex = 1.15)
      text(0.0, 0.78, paste0("Date:         ", report_dt), adj = c(0, 1), cex = 1.15)
      
      # Embed mastery plot
      img <- tryCatch(png::readPNG(plot_file), error = function(e) NULL)
      if (!is.null(img)) {
        rasterImage(img, 0.0, 0.34, 1.0, 0.74)
      } else {
        par(new = TRUE, fig = c(0.05, 0.95, 0.35, 0.73), mar = c(3, 4, 2, 1))
        tiers <- c("Tier 1", "Tier 2", "Tier 3")
        used <- sapply(tiers, function(t) nrow(rv$log[rv$log$Tier == t, , drop = FALSE]))
        corr <- sapply(tiers, function(t) sum(rv$log$Tier == t & rv$log$Result == "Correct"))
        barplot(rbind(used, corr), beside = TRUE, names.arg = tiers,
                col = c("#64748B", "#1E3A5F"), legend.text = c("Cases Used", "Correct"),
                main = "Mastery Log Summary", ylab = "Number of Cases")
      }
      
      # Compact summary table text
      tiers <- c("Tier 1", "Tier 2", "Tier 3")
      used <- sapply(tiers, function(t) nrow(rv$log[rv$log$Tier == t, , drop = FALSE]))
      corr <- sapply(tiers, function(t) sum(rv$log$Tier == t & rv$log$Result == "Correct"))
      text(0.0, 0.30, "Summary Counts:", adj = c(0, 1), cex = 1.1, font = 2, col = "#1E3A5F")
      for (i in seq_along(tiers)) {
        y_pos <- 0.265 - (i - 1) * 0.035
        text(0.0, y_pos,
             paste0(tiers[i], "  —  Cases Used: ", used[i], "  |  Correct: ", corr[i]),
             adj = c(0, 1), cex = 1.0)
      }
      
      # Footer disclaimer
      segments(0.0, 0.07, 1.0, 0.07, col = "#CBD5E1", lwd = 1.2)
      text(0.5, 0.035, "For medical educational purpose only",
           adj = c(0.5, 0.5), cex = 1.0, font = 3, col = "#475569")
      
      dev.off()
    }
  )
}

# 5. Launch App
shinyApp(ui = ui, server = server)
