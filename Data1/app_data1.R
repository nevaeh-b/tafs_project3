# =============================================================
# Data 1 tab : Industrial accident rate by workplace size & industry
# - data1_ui("d1")      : 화면(UI) 부분
# - data1_server("d1")  : 계산(server) 부분
# 팀 전체 앱(app.R)에서 source("data1_tab.R") 로 불러서 씀
# =============================================================

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(tidyr)
# ---- 1. 데이터 불러오기 (앱 시작할 때 한 번만) ----------------------
rate <- read.csv("rate_final.csv", fileEncoding = "UTF-8-BOM")
rate$size_available <- rate$size_available %in% c(TRUE, "True", "TRUE")

size_levels <- c("<5", "5 to 9", "10 to 19", "20 to 29", "30 to 49",
                 "50 to 99", "100 to 299", "300 to 499", "500 to 999", "1,000+")
rate$size_en     <- factor(rate$size_en, levels = c(size_levels, "All sizes (no size breakdown)"))
rate$industry_en <- factor(rate$industry_en, levels = unique(rate$industry_en))

major_choices <- unique(rate$major_industry_en)
# ---- 1-2. 분석 계산 (앱 시작할 때 한 번만) ----------------------------
wrap30 <- function(x) vapply(strwrap(x, 30, simplify = FALSE), paste, "", collapse = "\n")

d1 <- local({
  # 앱의 rate는 업종·규모가 factor라서, 글자로 바꾼 복사본을 씀
  ra <- rate |> mutate(industry_en = as.character(industry_en),
                       size_en = as.character(size_en))
  judge <- function(lo, hi) case_when(hi < 1 ~ "감소", lo > 1 ~ "증가", TRUE ~ "불분명")
  
  # 분자(재해자)에 근로자 0명 행의 재해자가 섞인 것으로 확인된 칸
  suspect <- data.frame(industry_en = c("Metal smelting", "Other various businesses"),
                        size_en     = c("1,000+", "1,000+"))
  # 5년 합산 칸 표
  cell <- ra |>
    filter(size_available, workers > 0) |>
    group_by(industry_en, size_en) |>
    summarise(cases = sum(cases), workers = sum(workers),
              warn = any(warning_level_en != "No warning"), .groups = "drop") |>
    mutate(size_en = factor(size_en, levels = size_levels)) |>
    complete(industry_en, size_en) |>
    mutate(rate = cases / workers * 100,
           # 근로자 0명 행의 재해자가 섞인 것으로 확인된 칸 (예은님 분석). 교정표를 받으면 이 목록을 대체
           is_suspect = paste(industry_en, size_en) %in% paste(suspect$industry_en, suspect$size_en),
           status = case_when(is.na(rate) ~ "no data",
                              is_suspect ~ "suspect",
                              warn ~ "warning",
                              cases < 10 | workers < 1000 ~ "unstable",
                              TRUE ~ "ok"))
  
  # 금속제련: 0명 행 재해자(324명, 예은님 확인)를 뺀 값과 뺀 값 비교
  orphan_ms <- 324
  ms <- cell |>
    filter(industry_en == "Metal smelting", !is.na(rate)) |>
    mutate(rate_fix = ifelse(size_en == "1,000+", (cases - orphan_ms) / workers * 100, rate))
  
  # 회귀용 표
  pool <- cell |>
    filter(status == "ok") |>
    mutate(size_rank = as.integer(size_en),
           size_f = relevel(factor(as.character(size_en), levels = size_levels),
                            ref = "1,000+"))
  
  # 3-1 규모별 배수
  m1  <- glm(cases ~ size_f + industry_en + offset(log(workers)),
             family = quasipoisson, data = pool)
  irr <- exp(cbind(IRR = coef(m1), confint.default(m1)))[grep("size_f", names(coef(m1))), ]
  
  # 3-2 업종마다 다른가
  m_slope  <- glm(cases ~ industry_en + industry_en:size_rank + offset(log(workers)),
                  family = quasipoisson, data = pool)
  m_common <- glm(cases ~ industry_en + size_rank + offset(log(workers)),
                  family = quasipoisson, data = pool)
  a <- anova(m_common, m_slope, test = "F")
  
  # 3-3 업종별 기울기 + Spearman + 합치기
  s4 <- coef(summary(m_slope)); s4 <- s4[grep(":size_rank", rownames(s4)), ]
  slope_df <- data.frame(
    industry = sub("industry_en(.*):size_rank", "\\1", rownames(s4)),
    slope = exp(s4[, 1]),
    lo = exp(s4[, 1] - 1.96 * s4[, 2]),
    hi = exp(s4[, 1] + 1.96 * s4[, 2]), row.names = NULL) |>
    mutate(j1 = judge(lo, hi))
  
  sp <- pool |>
    group_by(industry_en) |>
    filter(n() >= 5) |>
    summarise(rho = cor(size_rank, rate, method = "spearman"),
              p = cor.test(size_rank, rate, method = "spearman", exact = FALSE)$p.value,
              .groups = "drop") |>
    rename(industry = industry_en)
  
  res <- slope_df |>
    left_join(sp, by = "industry") |>
    mutate(js = case_when(is.na(rho) ~ "불분명",
                          p < 0.05 & rho < 0 ~ "감소",
                          p < 0.05 & rho > 0 ~ "증가",
                          TRUE ~ "불분명"),
           group = case_when(j1 == "감소" & js == "감소" ~ "① 둘 다 감소 (확실)",
                             j1 == "불분명" & js == "불분명" ~ "③ 둘 다 불분명",
                             TRUE ~ "② 방법에 따라 다름"))
  
  plot_d <- bind_rows(
    res |> transmute(industry, group, method = "기울기 회귀", verdict = j1,
                     label = sprintf("%.2f배", slope)),
    res |> transmute(industry, group, method = "Spearman", verdict = js,
                     label = ifelse(is.na(rho), "-", sprintf("ρ=%.2f", rho))))
  plot_d$method   <- factor(plot_d$method, levels = c("기울기 회귀", "Spearman"))
  plot_d$industry <- factor(plot_d$industry, levels = res$industry[order(-res$slope)])
  
  # 3-4 업종을 하나씩 뺐을 때 <5 vs 1,000+ 배수 (leave-one-out)
  loo <- sapply(unique(pool$industry_en), function(x) {
    m <- glm(cases ~ size_f + industry_en + offset(log(workers)),
             family = quasipoisson, data = filter(pool, industry_en != x))
    exp(coef(m)["size_f<5"])
  })
  loo_df <- data.frame(industry = unique(pool$industry_en), ratio = unname(loo))
  
  list(cell = cell, irr = irr, F = a$F[2], p = a$`Pr(>F)`[2],
       res = res, plot_d = plot_d, groups = table(res$group),
       loo = loo_df, base = unname(irr["size_f<5", 1]), ms = ms)
})

# ---- Direct standardization: calculated once ----
d1_std <- local({
  rate <- rate |> mutate(size_en = as.character(size_en), industry_en = as.character(industry_en))
# 2. 비교 불가능한 행 제외
rate_clean <- rate |>
  filter(
    size_available,
    warning_level_en == "No warning",
    workers > 0
  )

# 3. 업종별 규모 구간 개수 확인
industry_check <- rate_clean |>
  group_by(industry) |>
  summarise(
    n_sizes = n_distinct(size),
    .groups = "drop"
  )

# 4. 모든 규모에서 비교 가능한 업종 선정
valid_industries <- industry_check |>
  filter(n_sizes == 10) |>
  pull(industry)

# 5. 표준화용 데이터 생성
rate_std <- rate_clean |>
  filter(industry %in% valid_industries)
# 업종 및 규모별 5개년 데이터 통합
std_cells <- rate_std |>
  group_by(size_en, industry_en) |>
  summarise(
    cases = sum(cases),
    workers = sum(workers),
    .groups = "drop"
  ) |>
  mutate(
    size_en = factor(size_en, levels = size_levels),
    rate = cases / workers * 100
  )

industry_mix <- std_cells |>
  group_by(size_en) |>
  mutate(
    share = workers / sum(workers)
  ) |>
  ungroup()

# 전체 근로자 수 기준 상위 5개 업종 선정
top5 <- industry_mix |>
  group_by(industry_en) |>
  summarise(
    total_workers = sum(workers),
    .groups = "drop"
  ) |>
  slice_max(total_workers, n = 5) |>
  pull(industry_en)

# 나머지 업종은 Others로 통합
mix_plot <- industry_mix |>
  mutate(
    industry_plot = ifelse(
      industry_en %in% top5,
      industry_en,
      "Others"
    )
  ) |>
  group_by(size_en, industry_plot) |>
  summarise(
    share = sum(share),
    .groups = "drop"
  )

# Others를 범례 마지막에 배치
mix_plot$industry_plot <- factor(
  mix_plot$industry_plot,
  levels = c(top5, "Others")
)

weights <- std_cells |>
  group_by(industry_en) |>
  summarise(
    total_workers = sum(workers),
    .groups = "drop"
  ) |>
  mutate(
    weight = total_workers / sum(total_workers)
  )

# 직접 표준화 재해율 계산
std_result <- std_cells |>
  left_join(weights, by = "industry_en") |>
  group_by(size_en) |>
  summarise(
    crude = sum(cases) / sum(workers) * 100,
    standardized = sum(rate * weight),
    weight_sum = sum(weight),
    .groups = "drop"
  )

contribution <- industry_mix |>
  left_join(weights, by = "industry_en") |>
  mutate(
    contribution = (weight - share) * rate
  )

  cells <- read.csv("rate_cells.csv", fileEncoding = "UTF-8-BOM")
cells_check <- cells |>
  group_by(year, industry, size) |>
  summarise(
    cell_cases = sum(cases),
    cell_workers = sum(workers),
    zero_worker_cases = sum(cases[workers == 0]),
    .groups = "drop"
  )

check <- rate_std |>
  left_join(
    cells_check,
    by = c("year", "industry", "size")
  )

  stopifnot(!anyNA(check$cell_cases), all(check$cases == check$cell_cases),
            all(check$workers == check$cell_workers))
std_sensitivity <- check |>
  mutate(
    adjusted_cases = cases - zero_worker_cases
  ) |>
  group_by(size_en, industry_en) |>
  summarise(
    cases = sum(cases),
    adjusted_cases = sum(adjusted_cases),
    workers = sum(workers),
    .groups = "drop"
  ) |>
  mutate(
    rate = cases / workers * 100,
    adjusted_rate = adjusted_cases / workers * 100
  )

sensitivity_result <- std_sensitivity |>
  left_join(weights, by = "industry_en") |>
  group_by(size_en) |>
  summarise(
    original_std = sum(rate * weight),
    adjusted_std = sum(adjusted_rate * weight),
    difference = original_std - adjusted_std,
    .groups = "drop"
  ) |>
  mutate(
    size_en = factor(size_en, levels = size_levels)
  ) |>
  arrange(size_en)
  std_result <- arrange(std_result, size_en)
  list(mix = mix_plot, result = std_result, contribution = contribution,
       sensitivity = sensitivity_result, n = length(valid_industries),
       rho = sapply(list(std_result$crude, std_result$standardized, sensitivity_result$adjusted_std),
                    function(y) cor(seq_along(y), y, method = "spearman")))
})

# ---- 2. UI ---------------------------------------------------------
data1_ui <- function(id) {
  ns <- NS(id)
  section <- function(title, ...) card(fill = FALSE, card_header(title), ...)
  detail <- function(title, ...) tags$details(tags$summary(title), ...)
  finding <- function(...) div(style = "border-left: 4px solid #0072B2; padding: 10px 14px; background: #f1f6fa; color: #243746; margin: 8px 0;", ...)
  tagList(
    h2("Does workplace size matter?"),
    p("Industrial injuries in Korea, 2020–2024. Injury rate = injured workers / workers × 100 (%). Occupational diseases are excluded."),
    section("1. Project 2 revisited",
      layout_columns(fill = FALSE, col_widths = c(8,4),
        plotOutput(ns("plot"), height = "300px"),
        div(h4("Our starting point"), uiOutput(ns("finding")),
          p("Could differences in industry composition explain this pattern?")))),
    section("2. Does industry composition explain the size gap?",
      p("We compare industries represented in all ten size groups over 2020–2024. Warning rows and zero denominators are excluded; unstable rows are retained."),
      layout_columns(fill = FALSE,
        div(h5("Observed industry composition"), plotOutput(ns("std_mix"), height = "340px")),
        div(h5("Direct standardization"), plotOutput(ns("std_rates"), height = "340px"))),
      finding(strong("Finding: "), textOutput(ns("std_note")), p("The overall decreasing pattern persists. Industry composition alone does not explain the size gap.")),
      detail("How direct standardization works", p("Calculate each industry's share of the pooled workforce across all sizes and years. Multiply each size-specific industry rate by that common weight and sum across industries. Others is used only for display, not for the calculation.")),
      layout_columns(fill = FALSE, col_widths = c(8,4),
        plotOutput(ns("std_contrib"), height = "350px"),
        div(h5("Why does the under-five rate rise?"), p("Contribution = (common weight − observed share) × industry rate. Facility management and shipbuilding contribute positively because their weights increase and their rates are high.")))),
    section("3. Does the size effect hold in every industry?",
      p("The heatmap reveals variation across industries. Regression uses stable five-year pooled cells and excludes two suspect cells; its sample differs from standardization."),
      radioButtons(ns("heat_choice"), "Heatmap view", c("Before excluding suspect cells" = "before", "After excluding suspect cells" = "after"), inline = TRUE),
      plotOutput(ns("heat_selected"), height = "460px"),
      layout_columns(fill = FALSE,
        value_box("Under-five vs 1,000+", textOutput(ns("vb_irr")), textOutput(ns("vb_irr_sub"))),
        value_box("Same effect in every industry?", textOutput(ns("vb_p")), textOutput(ns("vb_p_sub"))),
        value_box("Industry verdicts", uiOutput(ns("vb_groups_ui")))),
      layout_columns(fill = FALSE,
        div(h5("Industry-adjusted rate ratios"), plotOutput(ns("irr_plot"), height = "320px"), p("Intervals crossing 1 indicate insufficient evidence of a difference from 1,000+.")),
        div(h5("Industry-specific trends"), plotOutput(ns("map"), height = "490px"))),
      finding(p("The overall association is not uniform across industries. An unclear verdict does not establish the absence of a trend.")),
      detail("Methods and detailed results", p("Quasi-Poisson regression models injury counts with log(workers) as an offset and industry as a covariate. An F test compares common and industry-specific size-rank slopes. Spearman measures monotonic rank association; the slope model uses one step in the ordered size categories, not one additional worker."), tableOutput(ns("sum_tab")))),
    section("4. Investigating unexpected results",
      h4("4.1. Is the extreme metal smelting rate reliable?"),
      p("The heatmap shows an unusually high rate in the largest size group. We inspect source rows with recorded workers equal to zero."),
      layout_columns(fill = FALSE, col_widths = c(7,5), plotOutput(ns("ms_plot"), height = "320px"), uiOutput(ns("ms_note"))),
      h4("4.2. Is the overall association driven by particular industries?"),
      p("Leave-one-industry-out analysis refits the same model after excluding each industry in turn."),
      layout_columns(fill = FALSE, col_widths = c(7,5), plotOutput(ns("loo_plot"), height = "470px"), uiOutput(ns("loo_note"))),
      h4("4.3. Does the standardized trend survive denominator issues?"),
      p("Subtract injuries from zero-worker source rows while retaining the original denominators and weights. This is a sensitivity scenario, not a verified correction."),
      layout_columns(fill = FALSE, col_widths = c(8,4), plotOutput(ns("std_sensitivity"), height = "320px"), div(h5("Spearman rank correlation"), tableOutput(ns("std_rho")), p("Compare the direction and strength of the rank association across scenarios.")))),
    section("5. Conclusion", uiOutput(ns("concl")),
      h5("Limitations"), p("These are aggregated industry-by-size data, not individual workplace or worker risks. The data do not establish why size is associated with injury rates. Denominator mismatch may remain; regression excludes two suspect pooled cells, whereas standardization tests removal of zero-worker cases within its common industries."),
      h5("Next question"), p("What kinds of accidents and working conditions characterize high-risk groups?"))
  )
}

# ---- 3. Server -----------------------------------------------------
data1_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    fmt <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d)
    overview <- rate |> filter(size_available, workers > 0, warning_level_en == "No warning") |>
      group_by(size_en) |> summarise(cases = sum(cases), workers = sum(workers), .groups = "drop") |>
      mutate(rate = cases / workers * 100)
    output$plot <- renderPlot({
      ggplot(overview, aes(size_en, rate)) + geom_col(fill = "#0072B2") +
        geom_text(aes(label = sprintf("%.2f", rate)), vjust = -0.4, size = 3.5) +
        scale_y_continuous(expand = expansion(mult = c(0, .15))) +
        labs(x = "Workplace size", y = "Injury rate (%)") + theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })
    output$finding <- renderUI({
      a <- overview$rate[overview$size_en == "<5"]
      b <- overview$rate[overview$size_en == "1,000+"]
      p(sprintf("The under-five rate is %.2f%% versus %.2f%% for 1,000+ workers (%.1f times).", a, b, a/b))
    })

    # Direct standardization outputs
    output$std_mix <- renderPlot({
      ggplot(d1_std$mix, aes(as.numeric(size_en), share, fill = industry_plot)) +
        geom_area(stat = "identity", color = "white", linewidth = 0.2) +
        scale_x_continuous(breaks = 1:10, labels = size_levels) +
        scale_y_continuous(labels = scales::label_percent()) +
        scale_fill_manual(values = c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7", "#999999")) +
        labs(x = "Workplace size", y = "Share of workers", fill = NULL) +
        theme_minimal() + theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1)) + guides(fill = guide_legend(ncol = 1))
    })
    output$std_rates <- renderPlot({
ggplot(d1_std$result, aes(x = size_en, group = 1)) +
  geom_line(aes(y = crude, color = "Crude"), 
            linewidth = 1) +
  geom_point(aes(y = crude, color = "Crude")) +
  geom_line(aes(y = standardized, color = "Standardized"),
            linewidth = 1) +
  geom_point(aes(y = standardized, color = "Standardized")) +
  scale_color_manual(
    values = c(
      "Crude" = "#999999",
      "Standardized" = "#4E79A7"
    )
  ) +
  labs(
    title = "Crude vs. Standardized Injury Rates",
    x = "Workplace Size",
    y = "Injury Rate (%)",
    color = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )
    })
    output$std_note <- renderText({
      x <- d1_std$result
      sprintf("Across %d common industries, the under-five rate changes from %.3f%% to %.3f%% after standardization.", d1_std$n, x$crude[1], x$standardized[1])
    })
    output$std_contrib <- renderPlot({
      d1_std$contribution |> filter(size_en == "<5") |>
        ggplot(aes(reorder(industry_en, contribution), contribution, fill = contribution > 0)) +
        geom_col() + coord_flip() + scale_fill_manual(values = c("#D55E00", "#0072B2")) +
        labs(x = NULL, y = "Contribution (percentage points)") + theme_minimal() + theme(legend.position = "none")
    })
    output$std_sensitivity <- renderPlot({
ggplot(d1_std$sensitivity, aes(x = size_en, group = 1)) +
  geom_line(
    aes(y = original_std, color = "Original"),
    linewidth = 1
  ) +
  geom_point(
    aes(y = original_std, color = "Original")
  ) +
  geom_line(
    aes(y = adjusted_std, color = "Excluding zero-worker cases"),
    linewidth = 1,
    linetype = "dashed"
  ) +
  geom_point(
    aes(y = adjusted_std, color = "Excluding zero-worker cases")
  ) +
  scale_color_manual(values = c(
    "Original" = "#0072B2",
    "Excluding zero-worker cases" = "#D55E00"
  )) +
  labs(
    title = "Sensitivity Analysis of Standardized Injury Rates",
    x = "Workplace Size",
    y = "Standardized Injury Rate (%)",
    color = NULL
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "bottom"
  )
    })
    output$std_rho <- renderTable(data.frame(Scenario = c("Crude", "Standardized", "Sensitivity"), Spearman = d1_std$rho), digits = 3)

    # ---- 분석 결과 화면 (필터와 무관, 5년 합산) -------------------------
    plot_w_of <- function(id) {
      w <- session$clientData[[paste0("output_", session$ns(id), "_width")]]
      if (is.null(w) || w < 600) 600 else w
    }
    
    en_v <- c("감소" = "Decreasing", "불분명" = "Unclear", "증가" = "Increasing")
    en_g <- c("① 둘 다 감소 (확실)" = "1. Both methods: decreasing",
              "② 방법에 따라 다름" = "2. Methods differ",
              "③ 둘 다 불분명"   = "3. Both methods: unclear")
    
    # 히트맵: before = 의심 칸도 데이터 그대로 색칠, after = 의심 칸은 회색 (업종 순서는 동일)
    heat_plot <- function(before) {
      ord <- d1$cell |>
        group_by(industry_en) |>
        summarise(m = if (all(is.na(rate))) -1 else mean(rate, na.rm = TRUE), .groups = "drop") |>
        arrange(m) |> pull(industry_en)
      d <- d1$cell |>
        mutate(industry_en = factor(industry_en, levels = ord),
               show = if (before) status %in% c("ok", "suspect") else status == "ok")
      ggplot(d, aes(x = size_en, y = industry_en)) +
        geom_tile(aes(fill = ifelse(show, rate, NA)), color = "white") +
        scale_fill_gradient(low = "#fff5eb", high = "#d94801", limits = c(0, 5),
                            oob = scales::squish, na.value = "#d9d9d9", name = "Rate (%)") +
        labs(x = "Workplace size", y = NULL,
             caption = if (before) "Grey = unstable / warning / no data (suspect cells are shown as in the data)"
                       else "Grey = unstable / warning / suspect / no data") +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
    }
    output$heat_selected <- renderPlot(heat_plot(input$heat_choice == "before"), res = 96)
    output$heat_before <- renderPlot(heat_plot(TRUE),  res = 96, width = function() plot_w_of("heat_before"))
    output$heat        <- renderPlot(heat_plot(FALSE), res = 96, width = function() plot_w_of("heat"))
    
    output$vb_irr <- renderText(sprintf("%.1f times", d1$irr["size_f<5", 1]))
    output$vb_irr_sub <- renderText(
      sprintf("Accident rate of <5 workers vs 1,000+ workers, adjusted for industry (95%% range %.1f-%.1f)",
              d1$irr["size_f<5", 2], d1$irr["size_f<5", 3]))
    output$vb_p <- renderText(ifelse(d1$p < 0.001, "No (p < 0.001)", sprintf("No (p = %.3f)", d1$p)))
    output$vb_p_sub <- renderText(sprintf("Industry-specific slopes differ (F = %.1f)", d1$F))
    output$vb_groups_ui <- renderUI({
      g <- as.integer(d1$groups)                     # 1. both decreasing / 2. methods differ / 3. unclear
      big <- function(x) tags$span(style = "font-size: 1.7rem; font-weight: 600;", x)
      tags$div(style = "line-height: 1.5; font-size: 0.95rem;",
               tags$div(big(g[1]), " decreasing in both methods"),
               tags$div(big(g[2]), " methods disagree"),
               tags$div(big(g[3]), " unclear in both"))
    })
    
    output$map <- renderPlot({
      pd <- d1$plot_d |>
        mutate(verdict = factor(unname(en_v[verdict]),
                                levels = c("Decreasing", "Unclear", "Increasing")),
               group = unname(en_g[group]),
               method = factor(ifelse(method == "Spearman", "Spearman", "Slope"),
                               levels = c("Slope", "Spearman")),
               label = gsub("배", "x", label))
      ggplot(pd, aes(x = method, y = industry, fill = verdict)) +
        geom_tile(color = "white", linewidth = 1) +
        geom_text(aes(label = label), size = 3.3) +
        scale_x_discrete(position = "top") +
        scale_y_discrete(labels = wrap30) +
        facet_grid(group ~ ., scales = "free_y", space = "free_y",
                   labeller = labeller(group = label_wrap_gen(14))) +
        scale_fill_manual(values = c("Decreasing" = "#a9c4eb", "Unclear" = "#e3e3e3",
                                     "Increasing" = "#f0b27a"), drop = FALSE) +
        labs(x = NULL, y = NULL, fill = NULL) +
        theme_minimal(base_size = 12) +
        theme(legend.position = "top", panel.grid = element_blank(),
              strip.text.y = element_text(angle = 0, hjust = 0))
    }, res = 96, width = function() plot_w_of("map"))
    
    output$irr_plot <- renderPlot({
      df <- data.frame(size = factor(sub("size_f", "", rownames(d1$irr)), levels = size_levels),
                       IRR = d1$irr[, 1], lo = d1$irr[, 2], hi = d1$irr[, 3])
      ggplot(df, aes(x = size, y = IRR)) +
        geom_hline(yintercept = 1, linetype = "dashed") +
        geom_pointrange(aes(ymin = lo, ymax = hi)) +
        labs(x = "Workplace size", y = "Ratio vs 1,000+ workplaces") +
        theme_minimal(base_size = 12)
    }, res = 96, width = function() plot_w_of("irr_plot"))
    
    output$loo_plot <- renderPlot({
      b <- d1$base
      lv <- c("Raises the average", "Little effect", "Lowers the average")
      d <- d1$loo |>
        mutate(effect = case_when(ratio < b * 0.85 ~ lv[1],
                                  ratio > b * 1.15 ~ lv[3],
                                  TRUE ~ lv[2]),
               effect = factor(effect, levels = lv),
               industry = reorder(industry, ratio),
               lab = ifelse(effect == lv[2], "", sprintf("%.1f", ratio)))
      ggplot(d, aes(ratio, industry, colour = effect)) +
        annotate("rect", xmin = b * 0.85, xmax = b * 1.15, ymin = -Inf, ymax = Inf,
                 fill = "grey85", alpha = 0.6) +
        geom_vline(xintercept = b, linetype = "dashed") +
        geom_point(size = 3.5) +
        geom_text(aes(label = lab), hjust = -0.6, size = 3.6, show.legend = FALSE) +
        scale_colour_manual(values = setNames(c("#d94801", "grey45", "#2c7fb8"), lv),
                            drop = FALSE, name = NULL) +
        scale_x_continuous(expand = expansion(mult = c(0.05, 0.12))) +
        scale_y_discrete(labels = wrap30) +
        labs(x = "Ratio (<5 vs 1,000+) when this industry is dropped", y = NULL,
             caption = sprintf("Dashed line = all industries together (%.1f). Grey band = within 15%% of it.", b)) +
        theme_minimal(base_size = 12) +
        theme(legend.position = "top")
    }, res = 96, width = function() plot_w_of("loo_plot"))
    
    output$loo_note <- renderUI({
      b <- d1$base; d <- d1$loo
      up <- d[d$ratio < b * 0.85, ];  up <- up[order(up$ratio), ]
      dn <- d[d$ratio > b * 1.15, ];  dn <- dn[order(-dn$ratio), ]
      n_ok <- sum(d$ratio >= b * 0.85 & d$ratio <= b * 1.15)
      tags$ul(
        tags$li(strong(style = "color:#d94801;", "Orange: "),
                "these industries raise the average. Without them the ratio falls: ",
                paste0(paste(sprintf("%s (%.1f)", up$industry, up$ratio), collapse = "; "), ".")),
        tags$li(strong(style = "color:#2c7fb8;", "Blue: "),
                "these industries lower the average (a smaller size gap than most). Without them the ratio rises: ",
                paste0(paste(sprintf("%s (%.1f)", dn$industry, dn$ratio), collapse = "; "), ".")),
        tags$li(strong("Grey: "),
                sprintf("dropping any of the other %d industries changes the ratio by less than 15%%, so no single one of them drives it.",
                        n_ok)),
        tags$li(sprintf("So %.1f times is an average, not a rule for every industry. ", b),
                "Even so, the ratio stays well above 1 in every case.")
      )
    })
    
    output$concl <- renderUI({
      g <- as.integer(d1$groups)                       # 1. both decreasing / 2. differ / 3. unclear
      f <- d1$loo$ratio[grepl("^Facility", d1$loo$industry)]
      tags$ol(
        tags$li(sprintf("Injury rates generally decrease with workplace size. This association persists after accounting for industry (about %.1f times for <5 vs 1,000+ workers).",
                        d1$base)),
        tags$li(strong("But this is an average, not every industry. "),
                sprintf("Dropping facility management alone lowers the ratio to about %.1f times, and %d of %d industries show no clear size effect. ",
                        f, g[3], sum(g)),
                "The pooled association should not be treated as a universal industry pattern."),
        tags$li(sprintf("Size effects differ by industry: %d decreasing in both methods, %d depend on the method, %d unclear.",
                        g[1], g[2], g[3])),
        tags$li("From about 300 workers, rates cannot be told apart from 1,000+. ",
                "Two cells (metal smelting and other various businesses, 1,000+ workers) mix in injured workers from rows with 0 workers, so they were excluded as suspect."),
        tags$li(strong("Charts show where to look; the data tells whether it is real. "),
                "Metal smelting stood out most in the heatmap but its extreme rate was sensitive to injuries recorded in zero-worker rows. ",
                "Facility management's influence was not visible in the charts and only showed when each industry was dropped.")
      )
    })
    
    output$ms_plot <- renderPlot({
      d <- d1$ms
      big <- d |> filter(size_en == "1,000+")
      ggplot(d, aes(size_en, rate_fix, group = 1)) +
        geom_line(colour = "grey60") +
        geom_point(colour = "grey40", size = 3) +
        geom_segment(data = big, aes(xend = size_en, y = rate, yend = rate_fix),
                     colour = "#d94801", linewidth = 1,
                     arrow = arrow(length = unit(0.3, "cm"))) +
        geom_point(data = big, aes(y = rate), colour = "#d94801", size = 5) +
        geom_text(data = big, aes(y = rate, label = sprintf("%.2f%% (as in data)", rate)),
                  colour = "#d94801", hjust = 1.1, size = 4) +
        geom_text(data = big, aes(label = sprintf("%.2f%% (0-worker cases removed)", rate_fix)),
                  vjust = -1.2, hjust = 1, size = 4) +
        labs(x = "Workplace size", y = "Accident rate (%)",
             caption = "Grey = 5-year pooled rate of metal smelting; small cells can be unstable.") +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }, res = 96, width = function() plot_w_of("ms_plot"))
    
    output$ms_note <- renderUI({
      big <- d1$ms[d1$ms$size_en == "1,000+", ]
      tags$ul(
        tags$li(sprintf("As in the data, the 1,000+ rate is %.2f%% (%s injured / %s workers).",
                        big$rate, fmt(big$cases), fmt(big$workers))),
        tags$li(sprintf("Most of those injured workers (324) come from rows with 0 workers, which have no workers in the denominator. Without them the rate is %.2f%%.",
                        big$rate_fix)),
        tags$li(strong("The extreme estimate is sensitive to denominator mismatch. "),
                "Facility management remains influential; the checks do not establish the cause of its high rate.")
      )
    })
    
    output$sum_tab <- renderTable({
      d1$res |>
        arrange(group, slope) |>
        transmute(Group = unname(en_g[group]), Industry = industry,
                  `Ratio per size step` = round(slope, 2),
                  `Slope verdict` = unname(en_v[j1]),
                  `Spearman rho` = round(rho, 2),
                  `Spearman verdict` = unname(en_v[js]))
    }, striped = TRUE) })
}




