library(shiny)
library(ggplot2)

G4 <- c("식료품", "선박", "화학·고무", "금속제련")
HYPOTHESIS <- c(식료품 = "끼임", 선박 = "떨어짐", `화학·고무` = "폭발", 금속제련 = "끼임")
HEAT_TYPES <- c("끼임", "떨어짐", "깔림", "부딪힘", "넘어짐", "화상", "폭발", "화재")

heat_table <- function(d, method) {
  S <- type_scores(d, method)[, HEAT_TYPES]
  M <- group_means(Matrix::Matrix(S, sparse = TRUE), d$meta[["업종4"]])[G4, ]
  if (method == "re") M <- M * 100
  h <- data.frame(업종 = rep(G4, ncol(M)), 유형 = rep(colnames(M), each = nrow(M)),
                  값 = as.vector(M))
  h$가설 <- HYPOTHESIS[h$업종] == h$유형 
  h
}

row_share <- function(h) {
  h$값 <- ave(h$값, h$유형, FUN = function(v) if (sum(v) > 0) 100 * v / sum(v) else v)
  h
}

heat_plot <- function(h, d, title, diff = FALSE, sel = NULL, show_token = FALSE) {
  fam <- korean_family()
  n <- table(d$meta[["업종4"]])[G4]
  short <- c(식료품 = "Food", 선박 = "Ship-\nbuilding", `화학·고무` = "Chemical\n& rubber",
             금속제련 = "Metal\nsmelting")
  h$업종 <- factor(h$업종, G4, sprintf("%s\n(n=%d)", short[G4], n))
  sel_row <- if (!is.null(sel)) h$업종 == sel$ind & h$유형 == sel$type else rep(FALSE, nrow(h))
  ylab <- EN_TYPE[rev(HEAT_TYPES)]
  if (show_token) ylab <- sprintf("%s\n'%s'", ylab,
                                  sapply(rev(HEAT_TYPES), function(t) ACC_TYPES[[t]]$tok))
  h$유형 <- factor(h$유형, rev(HEAT_TYPES), ylab)
  h$글 <- if (diff) {
    v <- round(h$값); ifelse(v == 0, "0", sprintf("%+d", v))
  } else sprintf("%.0f%%", h$값)
  p <- ggplot(h, aes(업종, 유형, fill = 값)) +
    geom_tile(colour = "white", linewidth = 0.8) +
    geom_tile(data = h[h$가설, ], colour = "black", fill = NA, linewidth = 1.3) +
    geom_tile(data = h[sel_row, ], colour = "#222222", fill = NA, linewidth = 1.1,
              linetype = "22") +
    geom_text(aes(label = 글, fontface = ifelse(가설, "bold", "plain")),
              size = 4.2, family = fam) +
    labs(x = NULL, y = NULL, title = title) +
    theme_minimal(base_size = 14, base_family = fam) +
    theme(panel.grid = element_blank(), plot.title = element_text(face = "bold"),
          axis.text.x = element_text(size = 10))
  if (diff) {
    lim <- max(abs(h$값))
    p + scale_fill_gradient2(low = "#3b6fb6", mid = "white", high = "#c0392b",
                             limits = c(-lim, lim), guide = "none")
  } else {
    p + scale_fill_gradient(low = "white", high = "seagreen", limits = c(0, 70), guide = "none")
  }
}

mod_heatmap_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3('01. Accident Type Comparison',style = 'font-weight:bold;'),
    p('Which industry has the most of each accident type?'),
    hypothesis_note(),
    tags$p("Black boxes = the main accident type we expected for each industry. ",
           tags$b("Click any cell"), " to read the reports behind it."),
    fluidRow(column(4, plotOutput(ns("left"),  height = "580px", click = ns("c_left"))),
             column(4, plotOutput(ns("right"), height = "580px", click = ns("c_right"))),
             column(4, plotOutput(ns("diff"),  height = "580px", click = ns("c_diff")))),
    chart_note(
      "Left: keyword score, using one keyword per accident type (shown under each row name). ",
      "Middle: % of reports that mention the accident in any wording ",
      "(reports that mention it / all reports in the industry). ",
      "Each row is split across the 4 industries (row = 100%), so the same cell can be compared directly. ",
      "Right = middle − left. Red = the keyword score is too low, blue = too high."),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('1. Food and Shipbuilding boxes are the highest in their rows on both maps.',
        br(),
        '2. Two boxes change substantially: Metal smelting caught-in (+15) and Chemical & rubber explosion (+10).',
        br(),
        '3. The biggest gaps are in the Metal smelting column: caught-in +15, struck against +14, fall +13. ',
        "Metal smelting reports often use words the keyword misses ('끼어', '충돌', '추락'). ",
        'Struck against is also rare (1 to 14 reports per industry), so a single report moves that row a lot.',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    div(
      style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
      strong('Next Questions'),
      p('1. Why do the two metrics differ for caught-in accidents in Metal smelting?',
        br(),
        '2. Why do the two metrics differ for explosions in Chemical & rubber?',
        style = 'margin-bottom:0;')
    ),
    tags$hr(),
    uiOutput(ns("sel_title")),
    DT::DTOutput(ns("reports"))
  )
}

mod_heatmap_server <- function(id, d) {
  moduleServer(id, function(input, output, session) {
    left  <- row_share(heat_table(d, "tok"))
    right <- row_share(heat_table(d, "re"))
    gap <- left; gap$값 <- right$값 - left$값

    sel <- reactiveVal(list(ind = "금속제련", type = "끼임"))
    pick <- function(cl) {
      if (is.null(cl)) return()
      x <- round(cl$x); y <- round(cl$y)
      if (x >= 1 && x <= length(G4) && y >= 1 && y <= length(HEAT_TYPES))
        sel(list(ind = G4[x], type = rev(HEAT_TYPES)[y]))
    }
    observeEvent(input$c_left,  pick(input$c_left))
    observeEvent(input$c_right, pick(input$c_right))
    observeEvent(input$c_diff,  pick(input$c_diff))

    output$left  <- renderPlot(heat_plot(left,  d, "Keyword score (TF-IDF)", sel = sel(),
                                         show_token = TRUE)) |>
      bindCache("left", sel()$ind, sel()$type)
    output$right <- renderPlot(heat_plot(right, d, "% of reports", sel = sel())) |>
      bindCache("right", sel()$ind, sel()$type)
    output$diff  <- renderPlot(heat_plot(gap,   d, "Difference (%p)", diff = TRUE, sel = sel())) |>
      bindCache("diff", sel()$ind, sel()$type)

    idx <- reactive({
      s <- sel()
      which(d$meta[["업종4"]] %in% s$ind & grepl(ACC_TYPES[[s$type]]$re, d$meta[["재해개요"]]))
    })
    output$sel_title <- renderUI({
      s <- sel(); i <- idx(); a <- ACC_TYPES[[s$type]]
      caught <- if (length(i)) sum(Matrix::rowSums(d$X[i, intersect(a$tok, d$feat), drop = FALSE]) > 0) else 0
      tagList(
        tags$h5(tags$b(sprintf("Reports: %s × %s", EN_INDUSTRY[[s$ind]], EN_TYPE[[s$type]]))),
        tags$p(sprintf("%d reports mention this accident. The keyword '%s' counts %d of them.",
                       length(i), a$tok, caught)))
    }) 
    output$reports <- DT::renderDT({
      s <- sel()
      validate(need(length(idx()) > 0, "No reports for this cell."))
      report_dt(d, idx(), ACC_TYPES[[s$type]]$re, ACC_TYPES[[s$type]]$tok)
    })
  })
}
