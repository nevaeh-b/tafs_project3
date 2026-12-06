# =============================================================
# Data 1 tab : Industrial injury rate by workplace size & industry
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
  
  # 3-1b 규모만 넣은 모형 (업종 보정 전) - 규모+업종 모형(m1)과 비교용
  m0   <- glm(cases ~ size_f + offset(log(workers)),
              family = quasipoisson, data = pool)
  irr0 <- exp(cbind(IRR = coef(m0), confint.default(m0)))[grep("size_f", names(coef(m0))), ]
  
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
  
  list(cell = cell, irr = irr, irr0 = irr0, n_ind = n_distinct(pool$industry_en),
       F = a$F[2], p = a$`Pr(>F)`[2],
       res = res, plot_d = plot_d, groups = table(res$group),
       loo = loo_df, base = unname(irr["size_f<5", 1]), ms = ms)
})

# 업종 선택 상자(인터랙티브)에 쓸 업종 목록
ind_choices <- sort(unique(as.character(d1$cell$industry_en)))

# 연도 선택 / 안정 기준 슬라이더에 쓸 값 (앱 시작할 때 한 번만)
default_min_cases   <- 10L     # d1의 "unstable" 기준(재해자 10명 미만)과 같은 값
default_min_workers <- 1000L   # d1의 "unstable" 기준(근로자 1,000명 미만)과 같은 값
year_choices <- sort(unique(rate$year))
period_all   <- paste(range(year_choices), collapse = "–")
slider_max   <- function(x, step, lo, hi) min(hi, max(lo, ceiling(unname(quantile(x, 0.75, na.rm = TRUE)) / step) * step))
max_cases    <- slider_max(d1$cell$cases,   5,   50,   500)
max_workers  <- slider_max(d1$cell$workers, 500, 2000, 100000)
# 연도를 바꿔도 막대그래프 세로축이 흔들리지 않도록, 모든 연도 중 가장 큰 재해율 기준으로 고정
y_top <- {
  o <- rate |> filter(size_available, workers > 0, warning_level_en == "No warning") |>
    group_by(year, size_en) |> summarise(cases = sum(cases), workers = sum(workers), .groups = "drop") |>
    mutate(r = cases / workers * 100)
  max(o$r, na.rm = TRUE) * 1.15
}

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
  detail <- function(title, ..., open = FALSE) tags$details(open = if (open) NA else NULL, tags$summary(title), ...)
  finding <- function(...) div(style = "border-left: 4px solid #0072B2; padding: 10px 14px; background: #f1f6fa; color: #243746; margin: 8px 0;", ...)
  # Why / How box at the top of each section, and a "Next" line at the end,
  # so that every analysis says why we ran it, how, and what it leads to.
  intro <- function(why, how) {
    div(style = "background: #f8f9fa; border: 1px solid #e3e6e8; border-radius: 6px; padding: 8px 14px; margin-bottom: 10px;",
        p(style = "margin: 2px 0;", strong("Why we ask: "), why),
        p(style = "margin: 2px 0;", strong("How: "), how))
  }
  next_q <- function(...) p(style = "margin: 8px 0 0; color: #0b4f7a;", strong("→ Next: "), ...)
  tagList(
    h2("Does workplace size matter?"),
    p("Industrial injuries in Korea, 2020–2024. Accident rate = injured workers / workers × 100 (%). Occupational diseases are excluded."),
    div(style = "margin-bottom: 12px;",
        strong("How this page is organised: "), "each section starts from a question left open by the one before it.",
        tags$ol(style = "margin: 4px 0 0;",
                tags$li("Project 2 revisited: rates fall with size, with a few exceptions."),
                tags$li("Is that just industry mix? (direct standardization)"),
                tags$li("Can we trust the extreme rates? (source rows with zero workers)"),
                tags$li("Is the trend statistically supported, and is it the same in every industry? (regression)"),
                tags$li("Do a few industries drive the average? (leave-one-industry-out)"))),
    
    # ---- 1 ----
    section("1. Project 2 revisited: a pattern with exceptions",
            intro("In Project 2 we saw that injury rates tend to fall as workplace size grows, although a few industries did not follow this pattern.",
                  "Pool all industries and compare the injury rate across the ten size groups. Switch to a single year to check that the pattern is not a one-year accident."),
            radioButtons(ns("year_pick"), "Period",
                         choices = c("All years pooled" = "all", setNames(as.character(year_choices), year_choices)),
                         inline = TRUE),
            layout_columns(fill = FALSE, col_widths = c(8,4),
                           plotOutput(ns("plot"), height = "300px"),
                           div(h4("Our starting point"), uiOutput(ns("finding")),
                               p("Project 2 suggested that most industries follow this pattern and some do not. Before relying on it, we ask three questions: is it just industry mix, can the data be trusted, and does the trend hold statistically?")))),
    
    # ---- 2 ----
    section("2. Does industry composition explain the size gap?",
            intro("Small and large workplaces may sit in different industries. If small workplaces cluster in high-risk industries, size itself might not matter.",
                  "Direct standardization: give every size group the same industry mix, then recompute its injury rate. We use industries represented in all ten size groups; warning rows and zero denominators are excluded, unstable rows are kept."),
            layout_columns(fill = FALSE,
                           div(h5("Observed industry composition"), plotOutput(ns("std_mix"), height = "340px")),
                           div(h5("Direct standardization"), plotOutput(ns("std_rates"), height = "340px"))),
            finding(strong("Finding: "), textOutput(ns("std_note")), p("The overall decreasing pattern persists. Industry composition alone does not explain the size gap.")),
            detail("How direct standardization works", p("Calculate each industry's share of the pooled workforce across all sizes and years. Multiply each size-specific industry rate by that common weight and sum across industries. Others is used only for display, not for the calculation.")),
            layout_columns(fill = FALSE, col_widths = c(8,4),
                           plotOutput(ns("std_contrib"), height = "350px"),
                           div(h5("Why does the under-five rate rise?"), p("Contribution = (common weight − observed share) × industry rate. Facility management and shipbuilding contribute positively because their weights increase and their rates are high."))),
            next_q("Some rates look extreme, and some source rows record injuries with zero workers. Before modelling, we check whether the data can be trusted (Section 3).")),
    
    # ---- 3 ----
    section("3. Can we trust the extreme rates?",
            intro("In the industry-by-size data, metal smelting shows an unusually high rate in the largest size group (see the heatmap in Section 4). An extreme value is either a real finding or a data problem, so we check before modelling.",
                  "Inspect source rows that record zero workers, and recompute the rate without their injuries."),
            h4("3.1. Is the extreme metal smelting rate reliable?"),
            layout_columns(fill = FALSE, col_widths = c(7,5), plotOutput(ns("ms_plot"), height = "320px"), uiOutput(ns("ms_note"))),
            finding(strong("Finding: "), "Most of the extreme rate comes from injuries recorded in rows with zero workers: a denominator mismatch rather than real risk. Two cells (metal smelting and other various businesses, 1,000+ workers) are therefore treated as suspect and excluded from the regression.",
                    next_q("Does the standardized trend from Section 2 also survive this problem? (3.2)")),
            h4("3.2. Does the standardized trend survive denominator issues?"),
            p("Subtract injuries from zero-worker source rows while retaining the original denominators and weights. This is a sensitivity scenario, not a verified correction."),
            layout_columns(fill = FALSE, col_widths = c(8,4), plotOutput(ns("std_sensitivity"), height = "320px"), div(h5("Spearman rank correlation"), tableOutput(ns("std_rho")), p("Compare the direction and strength of the rank association across scenarios."))),
            finding(strong("Finding: "), textOutput(ns("sens_note")),
                    next_q("With the data checked, we test whether the size effect is statistically supported, and whether every industry shows it (Section 4)."))),
    
    # ---- 4 ----
    section("4. Is the size effect statistically supported, and is it the same in every industry?",
            intro("Standardization shows that industry mix does not explain the gap, but not how large the size effect is, or whether every industry follows it. Project 2 already hinted at exceptions.",
                  "Fit regression models on stable five-year cells, then examine each industry's own trend with two methods."),
            h4("4.1. Which data does each analysis use?"),
            p("The two analyses deliberately use different data. A difference between their results can therefore come from the method or from which rows were included."),
            tableOutput(ns("data_compare")),
            p("Standardization is strict about coverage (every size group must be present). Regression is strict about reliability (only stable cells). So the two can include different industries."),
            h4("4.2. Where do industries differ? (heatmap)"),
            p("Each tile is the five-year injury rate of one industry at one workplace size. Grey tiles are unstable, warning or missing cells. The two suspect cells from Section 3 are coloured in the first view and grey in the second; the regression excludes them."),
            radioButtons(ns("heat_choice"), "Heatmap view", c("Before excluding suspect cells" = "before", "After excluding suspect cells" = "after"), inline = TRUE),
            p(sprintf("Try the stability rule: a cell is 'unstable' when it has fewer than the minimum number of injuries or workers. Move the sliders to see how many cells stay coloured, and whether the pattern depends on the rule. The regression below keeps the default rule (%d injuries, %s workers), so its results stay comparable.",
                      default_min_cases, format(default_min_workers, big.mark = ","))),
            layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
                           sliderInput(ns("min_cases"), "Minimum injuries per cell", min = 0, max = max_cases,
                                       value = default_min_cases, step = 5),
                           sliderInput(ns("min_workers"), "Minimum workers per cell (5-year total)", min = 0, max = max_workers,
                                       value = default_min_workers, step = 500),
                           div(actionButton(ns("reset_rule"), "Reset to default rule"),
                               div(style = "margin-top: 8px; font-size: 0.9rem;", textOutput(ns("stable_note"))))),
            plotOutput(ns("heat_selected"), height = "460px"),
            h5("Explore one industry"),
            p("Pick an industry to see its rate at each size, coloured by data quality, next to the all-industry average. The colours follow the stability sliders above."),
            layout_columns(fill = FALSE, col_widths = c(4, 8),
                           div(selectInput(ns("ind_pick"), "Industry", choices = ind_choices,
                                           selected = if ("Metal smelting" %in% ind_choices) "Metal smelting" else ind_choices[1]),
                               checkboxInput(ns("ind_show_all"), "Show the all-industry average", TRUE),
                               uiOutput(ns("ind_note"))),
                           plotOutput(ns("ind_plot"), height = "340px")),
            h4("4.3. What does each regression model ask?"),
            tableOutput(ns("model_guide")),
            layout_columns(fill = FALSE,
                           value_box("Under-5 vs 1,000+ (size only)", textOutput(ns("vb_irr0")), textOutput(ns("vb_irr0_sub"))),
                           value_box("Under-5 vs 1,000+ (size + industry)", textOutput(ns("vb_irr")), textOutput(ns("vb_irr_sub"))),
                           value_box("Same effect in every industry?", textOutput(ns("vb_p")), textOutput(ns("vb_p_sub"))),
                           value_box("Industry verdicts", uiOutput(ns("vb_groups_ui")))),
            layout_columns(fill = FALSE,
                           div(h5("Rate ratios by workplace size"), plotOutput(ns("irr_plot"), height = "320px"),
                               p("Ratios are relative to 1,000+ workplaces. Grey = size only; blue = size + industry. Intervals crossing 1 indicate insufficient evidence of a difference from 1,000+.")),
                           div(h5("Industry-specific trends"), plotOutput(ns("map"), height = "490px"),
                               p(style = "font-size: 0.9rem;", strong("How verdicts are assigned. "),
                                 "Slope: Decreasing if the 95% range of the ratio per size step lies entirely below 1, Increasing if entirely above 1, otherwise Unclear. ",
                                 "Spearman: Decreasing or Increasing if p < 0.05 with a negative or positive rho (needs at least five stable cells), otherwise Unclear. ",
                                 "Group: both Decreasing = 1, both Unclear = 3, any other combination = 2 (methods differ)."))),
            finding(strong("Finding: "), textOutput(ns("reg_note")), p("An unclear verdict does not establish the absence of a trend."),
                    next_q("An average can hide a few influential industries. We refit the model leaving out one industry at a time (Section 5).")),
            detail("Plain-language guide to the methods", open = TRUE,
                   tags$ul(
                     tags$li(strong("Why quasi-Poisson? "), "Injuries are counts (0, 1, 2, ...), and Poisson regression is the standard model for counts. The 'quasi' version also lets the data vary more than a plain Poisson assumes, so the confidence ranges are not too narrow."),
                     tags$li(strong("What does the offset do? "), "A group with more workers has more injuries simply because it has more people. The offset, log(workers), tells the model to compare injuries per worker (the rate), not raw counts."),
                     tags$li(strong("Why compare 'size only' with 'size + industry'? "), "If the under-5 vs 1,000+ ratio stays about the same once industry is added, industry mix is not what creates the gap. This is the question of Section 2, answered with a model."),
                     tags$li(strong("What does the F-test compare? "), "Model C forces every industry to share one size trend; Model D gives each industry its own. If D fits clearly better, the size effect is not the same everywhere."),
                     tags$li(strong("What is a 'ratio per size step'? "), "Moving up one size group multiplies the rate by this number. Below 1 means the rate falls as workplaces get larger."),
                     tags$li(strong("Why use both the slope and Spearman? "), "The slope uses injury counts and worker numbers, so large cells count more, and it gives an interpretable ratio. Spearman uses only the rank order of the rates, so extreme cells matter less. If both agree we are more confident; if they disagree, the verdict depends on the method."))),
            detail("Technical details and full results", p("Quasi-Poisson regression models injury counts with log(workers) as an offset and industry as a covariate. An F test compares common and industry-specific size-rank slopes. Spearman measures monotonic rank association; the slope model uses one step in the ordered size categories, not one additional worker."), tableOutput(ns("sum_tab")))),
    
    # ---- 5 ----
    section("5. Is the association driven by particular industries?",
            intro("An average can hide a few influential industries, and Section 4 showed that industries differ.",
                  "Leave-one-industry-out: refit the size + industry model while excluding each industry in turn, and see how the under-5 vs 1,000+ ratio changes."),
            layout_columns(fill = FALSE, col_widths = c(7,5), plotOutput(ns("loo_plot"), height = "470px"), uiOutput(ns("loo_note"))),
            next_q("Put the pieces together (Section 6).")),
    
    # ---- 6 ----
    section("6. Conclusion", uiOutput(ns("concl")),
            h5("Limitations"), p("These are aggregated industry-by-size data, not individual workplace or worker risks. The data do not establish why size is associated with injury rates. Denominator mismatch may remain; regression excludes two suspect pooled cells, whereas standardization tests removal of zero-worker cases within its common industries."),
            p("Industries highlighted in other tabs were chosen from the Project 2 charts. Metal smelting is one of them, yet the checks in Section 3 show that its extreme rate is sensitive to data problems, so those selections should be read with this in mind."),
            h5("Next question"), p("What kinds of accidents and working conditions characterize high-risk groups?"))
  )
}

# ---- 3. Server -----------------------------------------------------
data1_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    fmt <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d)
    # 연도 선택: 5년 합산("all") 또는 한 해만. 세로축(y_top)은 모든 연도에서 같게 고정.
    all_years <- function() is.null(input$year_pick) || input$year_pick == "all"
    overview <- reactive({
      d <- rate |> filter(size_available, workers > 0, warning_level_en == "No warning")
      if (!all_years()) d <- d |> filter(as.character(year) == input$year_pick)
      d |> group_by(size_en) |> summarise(cases = sum(cases), workers = sum(workers), .groups = "drop") |>
        mutate(rate = cases / workers * 100)
    })
    period_txt <- reactive(if (all_years()) period_all else input$year_pick)
    output$plot <- renderPlot({
      ggplot(overview(), aes(size_en, rate)) + geom_col(fill = "#0072B2") +
        geom_text(aes(label = sprintf("%.2f", rate)), vjust = -0.4, size = 3.5) +
        scale_y_continuous(limits = c(0, y_top), expand = expansion(mult = c(0, 0))) +
        labs(x = "Workplace size", y = "Injury rate (%)", subtitle = period_txt()) + theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })
    output$finding <- renderUI({
      o <- overview()
      a <- o$rate[o$size_en == "<5"]
      b <- o$rate[o$size_en == "1,000+"]
      p(sprintf("In %s, the under-five rate is %.2f%% versus %.2f%% for 1,000+ workers (%.1f times).", period_txt(), a, b, a/b))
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
    
    # ---- 안정 기준 슬라이더: 히트맵과 "업종 하나 보기"에만 적용 (회귀·판정은 기본 기준 고정) ----
    cell_status <- reactive({
      req(input$min_cases, input$min_workers)
      d1$cell |> mutate(status = case_when(
        is.na(rate)   ~ "no data",
        is_suspect    ~ "suspect",
        warn          ~ "warning",
        cases < input$min_cases | workers < input$min_workers ~ "unstable",
        TRUE          ~ "ok"))
    })
    observeEvent(input$reset_rule, {
      updateSliderInput(session, "min_cases",   value = default_min_cases)
      updateSliderInput(session, "min_workers", value = default_min_workers)
    })
    output$stable_note <- renderText({
      s <- cell_status()
      sprintf("%d of %d cells with data pass the rule (at least %d injuries and %d workers, no warning year, not suspect).",
              sum(s$status == "ok"), sum(s$status != "no data"),
              as.integer(input$min_cases), as.integer(input$min_workers))
    })
    
    # 히트맵: before = 의심 칸도 데이터 그대로 색칠, after = 의심 칸은 회색 (업종 순서는 동일)
    heat_plot <- function(before) {
      ord <- d1$cell |>
        group_by(industry_en) |>
        summarise(m = if (all(is.na(rate))) -1 else mean(rate, na.rm = TRUE), .groups = "drop") |>
        arrange(m) |> pull(industry_en)
      d <- cell_status() |>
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
      sprintf("Injury rate of <5 workers vs 1,000+ workers, adjusted for industry (95%% range %.1f-%.1f)",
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
    
    # ---- 새로 추가한 출력: 데이터 비교표, 모형 안내표, 요약 문장, 업종 하나 살펴보기 ----
    pv_txt   <- function(pv) ifelse(pv < 0.001, "< 0.001", sprintf("= %.3f", pv))
    g_counts <- function() vapply(names(en_g), function(k) sum(d1$res$group == k), integer(1))
    
    output$vb_irr0 <- renderText(sprintf("%.1f times", d1$irr0["size_f<5", 1]))
    output$vb_irr0_sub <- renderText(
      sprintf("Injury rate of <5 workers vs 1,000+ workers, ignoring industry (95%% range %.1f-%.1f)",
              d1$irr0["size_f<5", 2], d1$irr0["size_f<5", 3]))
    
    # 표준화 vs 회귀: 어떤 데이터를 왜 다르게 썼는지
    output$data_compare <- renderTable({
      data.frame(
        Analysis = c("Direct standardization (Section 2)", "Regression (Section 4)"),
        `Industries used` = c(sprintf("%d industries present in all 10 size groups", d1_std$n),
                              sprintf("%d industries with at least one stable cell", d1$n_ind)),
        `Data used` = c("Industry × size, pooled over 5 years. Zero-worker rows and warning rows are dropped first.",
                        "Industry × size, pooled over 5 years. Zero-worker rows are dropped first; a cell with any warning year is dropped."),
        `Unstable data` = c("Kept",
                            "Excluded: fewer than 10 injuries or fewer than 1,000 workers (5-year totals), plus the 2 suspect cells"),
        Why = c("The method needs the same industries at every size, so we keep as many rows as possible.",
                "Small, noisy cells can distort the fitted trend, so only reliable cells enter the model."),
        check.names = FALSE)
    }, striped = TRUE)
    
    # 회귀 모형 A~D: 변수, 질문, 결과
    output$model_guide <- renderTable({
      ci <- function(m) sprintf("%.1f times (95%% range %.1f-%.1f)", m["size_f<5", 1], m["size_f<5", 2], m["size_f<5", 3])
      data.frame(
        Model = c("A. Size only", "B. Size + industry", "C. Shared size trend", "D. Industry-specific size trends"),
        `Variables used` = c("Workplace size group",
                             "Size group and industry",
                             "Industry, plus size rank with one common slope",
                             "Industry, plus a separate size-rank slope for each industry"),
        `Question it answers` = c("How much higher is the rate in small workplaces?",
                                  "Does the gap remain once industry is accounted for?",
                                  "Baseline: size matters equally in every industry",
                                  "Does each industry have its own size trend?"),
        Result = c(paste("Under-5 vs 1,000+:", ci(d1$irr0)),
                   paste("Under-5 vs 1,000+:", ci(d1$irr)),
                   "Compared with D in the F-test",
                   sprintf("F-test, D vs C: F = %.1f, p %s. %s", d1$F, pv_txt(d1$p),
                           if (d1$p < 0.05) "Trends differ by industry." else "No clear difference between industries.")),
        check.names = FALSE)
    }, striped = TRUE)
    
    output$reg_note <- renderText({
      g <- g_counts()
      sprintf("Ignoring industry, under-5 workplaces have %.1f times the rate of 1,000+ workplaces. After accounting for industry the ratio is %.1f times, %s. The size effect is %s across industries (F-test p %s), and %d of %d industries show no clear trend in either method.",
              d1$irr0["size_f<5", 1], d1$irr["size_f<5", 1],
              if (d1$irr["size_f<5", 2] > 1) "so the gap persists" else "so the gap is no longer clear",
              if (d1$p < 0.05) "not the same" else "not clearly different",
              pv_txt(d1$p), g[3], sum(g))
    })
    
    output$sens_note <- renderText({
      r <- d1_std$rho
      sprintf("Spearman correlation between size rank and rate: crude %.2f, standardized %.2f, standardized with zero-worker injuries removed %.2f. Negative values mean the rate falls as size grows; if the three values stay similar, the trend does not depend on the zero-worker rows.",
              r[1], r[2], r[3])
    })
    
    # 업종 하나 골라서 보기 (인터랙티브)
    output$ind_plot <- renderPlot({
      req(input$ind_pick)
      lv <- c("ok", "unstable", "warning", "suspect", "no data")
      d <- cell_status() |> filter(industry_en == input$ind_pick) |>
        mutate(status = factor(status, levels = lv))
      avg <- cell_status() |> filter(status == "ok") |> group_by(size_en) |>
        summarise(rate = sum(cases) / sum(workers) * 100, .groups = "drop")
      pl <- ggplot(d, aes(size_en, rate))
      if (isTRUE(input$ind_show_all))
        pl <- pl + geom_line(data = avg, aes(group = 1), colour = "grey55", linetype = "dashed")
      pl +
        geom_line(data = filter(d, !is.na(rate)), aes(group = 1), colour = "#0072B2") +
        geom_point(aes(colour = status), size = 3.5, na.rm = TRUE) +
        scale_colour_manual(values = c(ok = "#0072B2", unstable = "#E69F00", warning = "#D55E00",
                                       suspect = "#CC79A7", "no data" = "#999999"),
                            labels = c(ok = "Stable", unstable = "Unstable (small)",
                                       warning = "Warning year", suspect = "Suspect (zero-worker rows)",
                                       "no data" = "No data"),
                            drop = FALSE, name = "Data quality") +
        scale_x_discrete(drop = FALSE) +
        scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .1))) +
        labs(x = "Workplace size", y = "Injury rate (%)",
             caption = if (isTRUE(input$ind_show_all)) "Dashed grey line = all industries (stable cells pooled)" else NULL) +
        theme_minimal(base_size = 12) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    }, res = 96)
    
    output$ind_note <- renderUI({
      req(input$ind_pick)
      r <- d1$res[d1$res$industry == input$ind_pick, ]
      if (nrow(r) == 0)
        return(p(style = "font-size: 0.9rem;", "Too few stable cells to fit a trend for this industry."))
      tags$ul(style = "font-size: 0.9rem; padding-left: 1.1rem;",
              tags$li(sprintf("Slope: %.2f× per size step (%s)", r$slope, unname(en_v[r$j1]))),
              tags$li(if (is.na(r$rho)) "Spearman: not available (fewer than five stable cells)"
                      else sprintf("Spearman: rho = %.2f (%s)", r$rho, unname(en_v[r$js]))),
              tags$li(strong("Overall: "), sub("^[0-9]\\. ", "", unname(en_g[r$group]))))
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
    
    # 규모만 넣은 모형(회색)과 규모+업종 모형(파랑)의 배수를 나란히 비교
    output$irr_plot <- renderPlot({
      mk <- function(m, lab) data.frame(model = lab,
                                        size = factor(sub("size_f", "", rownames(m)), levels = size_levels),
                                        IRR = m[, 1], lo = m[, 2], hi = m[, 3])
      df <- rbind(mk(d1$irr0, "Size only"), mk(d1$irr, "Size + industry"))
      df$model <- factor(df$model, levels = c("Size only", "Size + industry"))
      ggplot(df, aes(x = size, y = IRR, colour = model)) +
        geom_hline(yintercept = 1, linetype = "dashed") +
        geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.5)) +
        scale_colour_manual(values = c("Size only" = "#999999", "Size + industry" = "#0072B2"), name = NULL) +
        labs(x = "Workplace size", y = "Ratio vs 1,000+ workplaces") +
        theme_minimal(base_size = 12) +
        theme(legend.position = "top")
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
      # 주황 업종이 평균을 끌어올리는 이유: 그 업종 자체의 <5 / 1,000+ 격차와 <5 사업장 근로자 비중
      cl <- d1$cell
      u5_total <- sum(cl$workers[cl$size_en == "<5"], na.rm = TRUE)
      why <- vapply(as.character(up$industry), function(ind) {
        x  <- cl[cl$industry_en == ind & cl$status == "ok", ]
        a  <- x$rate[x$size_en == "<5"]
        z  <- x$rate[x$size_en == "1,000+"]
        sh <- sum(cl$workers[cl$industry_en == ind & cl$size_en == "<5"], na.rm = TRUE) / u5_total * 100
        if (length(a) == 1 && length(z) == 1 && !is.na(z) && z > 0)
          sprintf("%s: own under-5 vs 1,000+ gap %.1f times, %.0f%% of all under-5 workers", ind, a / z, sh)
        else
          sprintf("%s: %.0f%% of all under-5 workers", ind, sh)
      }, character(1))
      tags$ul(
        tags$li(strong(style = "color:#d94801;", "Orange: "),
                "these industries raise the average. Without them the ratio falls: ",
                paste0(paste(sprintf("%s (%.1f)", up$industry, up$ratio), collapse = "; "), ".")),
        if (nrow(up) > 0)
          tags$li(strong("Why they raise it: "),
                  sprintf("an industry pulls the pooled ratio (%.1f times) up when it combines a wide small-vs-large gap with many workers in small workplaces. ", b),
                  paste0(paste(why, collapse = "; "), ".")),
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
                "Facility management also stands out in the charts, and dropping it alone lowers the pooled ratio noticeably.")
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
        labs(x = "Workplace size", y = "Injury rate (%)",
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




