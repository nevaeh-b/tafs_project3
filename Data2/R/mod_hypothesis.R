library(shiny) 
library(ggplot2)

METHODS <- c(tok = "TF-IDF", tok_fix = "TF-IDF\n(merged)", re = "Count")
COL_FIT <- "seagreen"; COL_NOFIT <- "firebrick"; COL_GREY <- "grey70"

rank_table <- function(d) {
  grp <- d$meta[["업종4"]]
  do.call(rbind, lapply(names(METHODS), function(m) {
    M <- group_means(Matrix::Matrix(type_scores(d, m), sparse = TRUE), grp)[G4, ]
    data.frame(업종 = G4, 방법 = METHODS[[m]],
               순위 = sapply(G4, function(g)
                 rank(-M[, HYPOTHESIS[[g]]], ties.method = "min")[[g]]))
  })) 
}

kkim_split <- function(d) {
  grp <- d$meta[["업종4"]]
  is_kkim <- grepl(ACC_TYPES[["끼임"]]$re, d$meta[["재해개요"]])
  caught <- d$X[, "끼이"] > 0
  do.call(rbind, lapply(G4, function(g) {
    i <- grp %in% g
    data.frame(업종 = g,
               구분 = c("Counted", "Missed"),
               비율 = 100 * c(mean(is_kkim[i] & caught[i]), mean(is_kkim[i] & !caught[i])))
  }))
}

explosion_split <- function(d) {
  grp <- d$meta[["업종4"]]; x <- d$X[, "폭발"]
  do.call(rbind, lapply(G4, function(g) {
    i <- grp %in% g; on <- i & x > 0
    data.frame(업종 = g, 비율 = 100 * mean(x[i] > 0), 가중치 = mean(x[on]),
               문서수 = sum(on), 평균 = mean(x[i]))
  }))
}

lesson <- function(...){
  div(
    style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;margin:6px 0 28px;',
    strong('Observation & What We Learned'),
    p(..., style = 'margin-bottom:0;')
  )
}

mod_hypothesis_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h3('02. Exploring Metric Differences',style = 'font-weight:bold;'),
    h4('2-1. Do the methods agree?'),
    tags$p("For each industry we take the accident type we expected (black boxes in section 01) ",
           "and check its rank among the 4 industries under 3 ways of counting."),
    plotOutput(ns("slope"), height = "330px"),
    chart_note("Rank 1 = the highest of the 4 industries. Grey = same rank every time, red = the rank changes."),
    lesson("2 of the 4 industries change rank: Chemical & rubber and Metal smelting. ",
           "We look at these two below."),

    tags$h4("2-2. Metal smelting: the same accident, written differently"),
    plotOutput(ns("kkim"), height = "300px"),
    chart_note("% of reports about caught-in accidents. Red = missed by the keyword score."),
    uiOutput(ns("examples")),
    lesson("Metal smelting often writes '끼어', which the keyword score misses. ",
           "The same happens with falls: Metal smelting writes '추락' instead of '떨어지' in 11.5% of reports ",
           "(about 3% in the other industries)."),

    tags$h4("2-3. Chemical & rubber: why it was 2nd on the keyword score"),
    tags$p("On explosion, Metal smelting had a higher keyword score than Chemical & rubber, ",
           "but explosion appeared in fewer of its reports. So we compare the two industries."),
    plotOutput(ns("explosion"), height = "380px"),
    chart_note("Left = share of reports that mention explosion (Chemical & rubber 41 of 245, Metal smelting 3 of 26). ",
               "Right = mean TF-IDF of '폭발' in those reports only, i.e. how much weight the word carries inside them. ",
               "Keyword score = left × right: Chemical & rubber 0.167 × 0.182 ≈ 0.030, ",
               "Metal smelting 0.115 × 0.303 ≈ 0.035."),
    lesson("Chemical & rubber mentions explosion in more reports (16.7% vs 11.5%). ",
           "Metal smelting still ranks higher on the keyword score because the word carries more weight ",
           "in its 3 reports. So the score mixes how often and how strongly, and the gap is small, ",
           "so one report could flip the rank. To compare how common an accident is, the share of reports is safer. ",
           "So in section 03 we use the share of reports as the main measure, and keep the keyword score only as a check.")
  )
}

mod_hypothesis_server <- function(id, d) {
  moduleServer(id, function(input, output, session) {
    fam <- korean_family()
    base_theme <- theme_minimal(base_size = 14, base_family = fam) +
      theme(panel.grid.minor = element_blank())

    output$slope <- renderPlot({
      r <- rank_table(d) 
      moved <- tapply(r$순위, r$업종, function(v) length(unique(v)) > 1)
      r$판정 <- ifelse(moved[r$업종], "nofit", "fit")
      r$패널 <- factor(r$업종, G4,
                       sprintf("%s\n= %s", EN_INDUSTRY[G4], tolower(EN_TYPE[HYPOTHESIS[G4]])))
      r$방법 <- factor(r$방법, METHODS)
      ggplot(r, aes(방법, 순위, group = 1, colour = 판정)) +
        annotate("rect", xmin = -Inf, xmax = Inf, ymin = .6, ymax = 1.4,
                 fill = "grey94") +
        geom_line(linewidth = 1.3) +
        geom_point(size = 4) +
        geom_text(aes(label = 순위), vjust = -1.1, size = 4.2, family = fam,
                  show.legend = FALSE) +
        facet_wrap(~패널, nrow = 1) +
        scale_y_reverse(breaks = 1:4, limits = c(4.4, .6)) +
        scale_colour_manual(values = c(fit = "grey55", nofit = COL_NOFIT), guide = "none") +
        labs(x = NULL, y = "Rank") +
        base_theme +
        theme(axis.text.x = element_text(size = 10),
              strip.text = element_text(face = "bold", size = 12))
    }) |>
      bindCache("slope")

    output$kkim <- renderPlot({
      k <- kkim_split(d)
      k$업종 <- factor(k$업종, rev(G4), EN_INDUSTRY[rev(G4)])
      k$구분 <- factor(k$구분, rev(unique(k$구분)))
      tot <- aggregate(비율 ~ 업종, k, sum)
      ggplot(k, aes(비율, 업종, fill = 구분)) +
        geom_col(width = .65) +
        geom_text(aes(label = ifelse(비율 >= 3, sprintf("%.1f%%", 비율), "")),
                  position = position_stack(vjust = .5), colour = "white",
                  size = 4, family = fam) +
        geom_text(data = tot, aes(비율, 업종, label = sprintf("%.1f%%", 비율)),
                  inherit.aes = FALSE, hjust = -.2, size = 4, family = fam) +
        scale_fill_manual(values = setNames(c(COL_NOFIT, COL_GREY), levels(k$구분)),
                          breaks = rev(levels(k$구분)), name = NULL) +
        scale_x_continuous(expand = expansion(mult = c(0, .12)),
                           labels = function(v) paste0(v, "%")) +
        labs(x = NULL, y = NULL) +
        base_theme + theme(legend.position = "top", panel.grid.major.y = element_blank())
    }) |>
      bindCache("kkim")

    output$explosion <- renderPlot({
      e <- explosion_split(d)
      e <- e[e$업종 %in% c("화학·고무", "금속제련"), ]
      p1 <- "How often (% of reports)"
      p2 <- "How strongly (TF-IDF)"
      long <- rbind(
        data.frame(업종 = e$업종, 문서수 = e$문서수, 패널 = p1, 값 = e$비율,
                   글 = sprintf("%.1f%%", e$비율)),
        data.frame(업종 = e$업종, 문서수 = e$문서수, 패널 = p2, 값 = e$가중치,
                   글 = sprintf("%.3f", e$가중치)))
      long$패널 <- factor(long$패널, c(p1, p2))
      long$업종 <- factor(long$업종, c("화학·고무", "금속제련"),
                          EN_INDUSTRY[c("화학·고무", "금속제련")])
      long$높음 <- ave(long$값, long$패널, FUN = function(v) v == max(v)) == 1
      note <- long[long$업종 == EN_INDUSTRY[["금속제련"]], ]
      note$글 <- sprintf("only %d reports", note$문서수)
      ggplot(long, aes(업종, 값, fill = 높음)) +
        geom_col(width = .55) +
        geom_text(aes(label = 글), vjust = 1.6, colour = "white", size = 5,
                  family = fam, fontface = "bold") +
        geom_text(data = note, aes(label = 글), vjust = -.6, colour = COL_NOFIT,
                  size = 4.5, family = fam, fontface = "bold") +
        facet_wrap(~패널, scales = "free_y") +
        scale_fill_manual(values = c(`TRUE` = COL_NOFIT, `FALSE` = COL_GREY), guide = "none") +
        scale_y_continuous(expand = expansion(mult = c(0, .15))) +
        labs(x = NULL, y = NULL) +
        base_theme +
        theme(axis.text.y = element_blank(), panel.grid = element_blank(),
              strip.text = element_text(face = "bold", size = 13),
              axis.text.x = element_text(size = 13))
    }) |>
      bindCache("explosion")

    output$examples <- renderUI({
      txt_all <- d$meta[["재해개요"]]
      sm <- d$meta[["업종4"]] %in% "금속제련"
      caught <- d$X[, "끼이"] > 0
      i <- c(which(sm & grepl("끼여", txt_all) & caught)[1],
             which(sm & grepl("끼어", txt_all) & !caught)[1])
      txt <- htmltools::htmlEscape(txt_all[i])
      txt <- gsub("(끼여|끼어)", "<mark>\\1</mark>", txt)
      status <- c("Counted", sprintf("<b style='color:%s'>Missed</b>", COL_NOFIT))
      rows <- sprintf("<tr><td>%s</td><td style='white-space:nowrap;padding-left:12px;'>%s</td></tr>",
                      txt, status)
      HTML(paste0("<table class='table table-sm'><thead><tr><th>Example</th>",
                  "<th style='white-space:nowrap;padding-left:12px;'>Keyword score</th></tr></thead><tbody>",
                  paste(rows, collapse = ""), "</tbody></table>"))
    })
  })
}
