library(shiny)
library(ggplot2)

HEAT_GROUP <- c("화상", "폭발", "화재")
GROUP_LAB <- c(fit = "Fit (Data 1)", nofit = "No fit (Data 1)")
READ_KEYS <- c("Explosion (폭발)" = "폭발", "Burn (화상)" = "화상",
               "Fire (화재)" = "화재", "Inspection (점검)" = "점검")
 
mix_table <- function(d, method) {
  h <- heat_table(d, method)
  h$값 <- ave(h$값, h$업종, FUN = function(v) 100 * v / sum(v))
  h$그룹 <- ifelse(h$업종 %in% DATA1_FIT, "fit", "nofit")
  h
}

mod_summary_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3('03. Hypothesis Fit vs. Exception',style = 'font-weight:bold;'),
    hypothesis_note(),
    h4("3-1. What does each industry's accident mix look like?"),
    radioButtons(ns("measure"), NULL, inline = TRUE,
                 c("% of reports" = "re", "Keyword score (TF-IDF)" = "tok")),
    plotOutput(ns("mix"), height = "520px"),
    chart_note("Each column = 100%: how one industry's accidents are split across 8 types. ",
               "% of reports = reports that mention the type / all reports in the industry. ",
               "A report can mention more than one type, so each column is re-scaled to 100% and the values ",
               "are shares of mentions. That is why they differ from section 02 ",
               "(e.g. Chemical & rubber explosion: 16.7% of reports, 14% of mentions). ",
               "Rows below the dashed line are heat & chemical accidents."),

    tags$h4("3-2. Heat & chemical accidents (burn + explosion + fire)"),
    plotOutput(ns("heat"), height = "300px"),
    chart_note("Burn + explosion + fire rows from the chart above, added up for each industry."),
    uiOutput(ns("heat_lesson")),

    tags$h4("3-3. Read the reports"),
    fluidRow(
      column(4, selectInput(ns("key"), "Keyword", READ_KEYS)),
      column(8, radioButtons(ns("ind"), "Industry", inline = TRUE,
                             setNames(G4, EN_INDUSTRY[G4]), selected = "금속제련"))),
    uiOutput(ns("count")),
    DT::DTOutput(ns("reports")),

    tags$h4("Summary", style = "margin-top:28px;"),
    tags$ul(
      tags$li(tags$b("Fit industries"), " (Food, Shipbuilding): mostly caught-in and fall accidents."),
      tags$li(tags$b("No-fit industries"), " (Chemical & rubber, Metal smelting): many more burn, ",
              "explosion and fire accidents."),
      tags$li(tags$b("Different sources of heat: "),
              "Metal smelting reports describe molten metal, furnaces and slag (e.g. '용탕', '전기로', '슬래그'). ",
              "Chemical & rubber reports describe flammable vapor and chemicals (e.g. '유증기', '인화성 증기', '황산')."),
      tags$li(tags$b("Inspection: "),
              "'점검' appears in 23% of Metal smelting reports, and 4 of those 6 reports are caught-in accidents ",
              "with moving equipment.")),
    tags$h4("Limitations"),
    tags$ul(
      tags$li("Metal smelting has only 26 reports, so one report is about 4 percentage points."),
      tags$li("The reports have no workplace size, so we cannot link these accident types ",
              "to the size effect in Data 1 directly."),
      tags$li("The reports are a high-risk archive (mostly fatal cases), not all accidents."),
      tags$li("We chose the accident wordings ourselves, so some may be missed or wrongly matched.")),
    tags$h4("Next steps"),
    tags$ul(
      tags$li("Look at more industries and more reports."),
      tags$li("Add workplace size to test whether heat & chemical accidents explain the Data 1 exceptions."),
      tags$li("Build the accident-type wordings more systematically from all reports."))
  )
}

mod_summary_server <- function(id, d) {
  moduleServer(id, function(input, output, session) {
    fam <- korean_family()
    base_theme <- theme_minimal(base_size = 14, base_family = fam) +
      theme(panel.grid = element_blank())

    mix <- reactive(mix_table(d, input$measure))

    output$mix <- renderPlot({
      h <- mix()
      h$업종 <- factor(h$업종, G4, EN_INDUSTRY[G4])
      h$유형 <- factor(h$유형, rev(HEAT_TYPES), EN_TYPE[rev(HEAT_TYPES)])
      h$그룹 <- factor(GROUP_LAB[h$그룹], GROUP_LAB)
      ggplot(h, aes(업종, 유형, fill = 값)) +
        geom_tile(colour = "white", linewidth = .8) +
        geom_text(aes(label = sprintf("%.0f%%", 값)), size = 4.3, family = fam) +
        geom_hline(yintercept = 3.5, linetype = "dashed", colour = "grey30") +
        facet_grid(. ~ 그룹, scales = "free_x", space = "free_x") +
        scale_fill_gradient(low = "white", high = "seagreen", limits = c(0, 45),
                            oob = scales::squish, guide = "none") +
        labs(x = NULL, y = NULL) +
        base_theme +
        theme(strip.text = element_text(face = "bold", size = 13))
    }) |>
      bindCache("mix", input$measure)

    output$heat <- renderPlot({
      h <- mix()
      s <- aggregate(값 ~ 업종 + 그룹, h[h$유형 %in% HEAT_GROUP, ], sum)
      s$업종 <- factor(s$업종, rev(G4), EN_INDUSTRY[rev(G4)])
      ggplot(s, aes(값, 업종, fill = 그룹)) +
        geom_col(width = .6) +
        geom_text(aes(label = sprintf("%.0f%%", 값)), hjust = -.2, size = 4.5, family = fam) +
        scale_fill_manual(values = c(fit = "#B8B3D9", nofit = "#5E4FA2"),
                          labels = GROUP_LAB, name = NULL) +
        scale_x_continuous(limits = c(0, 75), labels = function(v) paste0(v, "%")) +
        labs(x = if (input$measure == "re") "% of accident-type mentions" else "% of keyword score",
             y = NULL) +
        base_theme + theme(legend.position = "top")
    }) |>
      bindCache("heatbar", input$measure)

    output$heat_lesson <- renderUI({
      h <- mix()
      v <- tapply(h$값[h$유형 %in% HEAT_GROUP], h$업종[h$유형 %in% HEAT_GROUP], sum)
      fit <- round(range(v[DATA1_FIT])); nofit <- round(range(v[setdiff(G4, DATA1_FIT)]))
      rng <- function(r) if (r[1] == r[2]) sprintf("about %d%%", r[1]) else sprintf("%d–%d%%", r[1], r[2])
      div(
        style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
        strong('Observation & What We Learned'),
        p(
          sprintf("Heat & chemical accidents are %s in the fit industries but %s in the no-fit industries. ",
                  rng(fit), rng(nofit)),
          "Switch the measure above: the gap stays. ",
          "So the two groups differ in what kind of accidents happen, not only in how many. ",
          "This does not yet show that this mix explains the Data 1 exceptions, ",
          "because the reports have no workplace size.",
          style = 'margin-bottom:0;'
        )
      )
    })

    idx <- reactive(which(d$meta[["업종4"]] %in% input$ind &
                          grepl(input$key, d$meta[["재해개요"]], fixed = TRUE)))
    output$count <- renderUI({
      n_all <- sum(d$meta[["업종4"]] %in% input$ind)
      tags$p(sprintf("%d of %d %s reports mention '%s'.", length(idx()), n_all,
                     EN_INDUSTRY[[input$ind]], input$key))
    })
    output$reports <- DT::renderDT({
      validate(need(length(idx()) > 0, "No reports."))
      report_dt(d, idx(), input$key)
    })
  })
}
