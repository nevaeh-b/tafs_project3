library(dplyr)
library(ggplot2)

# Data 1 - Data Preparation

rate_data <- read.csv('rate_final.csv')

selected_industries <- c(
  '식료품제조업',
  '선박건조및수리업',
  '금속제련업',
  '화학및고무제품제조업'
)

size_order <- c(
  '<5', '5 to 9', '10 to 19',
  '20 to 29', '30 to 49', '50 to 99',
  '100 to 299', '300 to 499',
  '500 to 999', '1,000+'
)

rate_summary <- rate_data %>%
  filter(
    industry %in% selected_industries,
    year %in% 2020:2024,
    workers > 0
  ) %>%
  group_by(industry, size_en) %>%
  summarise(
    rate_percent = sum(cases) / sum(workers) * 100,
    .groups = 'drop'
  )

rate_summary$size_en <- factor(
  rate_summary$size_en,
  levels = size_order
)

rate_summary <- tidyr::complete(
  rate_summary,
  industry,
  size_en
)


rate_card <- function(ns, id, title, fit, description) {
  card(
    style = 'padding:10px;',
    h4(title, style = 'font-size:17px;'),
    
    plotOutput(ns(id), height = '180px'),
    
    strong(
      if (fit) 'Hypothesis Fit' else 'Hypothesis Exception',
      style = if (fit) 'color:seagreen;' else 'color:firebrick;'
    ),
    
    p(description, style = 'font-size:13px; margin-bottom:0;')
  )
}


########
mod_connection_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    h3('Connecting Data 1 and Data 2',
       style = 'font-weight:bold;'),
    
    p('Based on the workplace-size patterns observed in Data 1, we selected two industries that generally fit our hypothesis and two industries that show exceptions.'),
    
    p('Accident rates by workplace size, 2020–2024',
      style = 'color:#555555; font-size:14px;'),
    
    div(
      style = 'max-width:1100px; margin:0 auto;',
      
      layout_columns(
        col_widths = c(6, 6, 6, 6),
        
        rate_card(ns, 'plot_food', 'Food', TRUE,
                  'Generally decreasing trend'),
        
        rate_card(ns, 'plot_ship', 'Shipbuilding', TRUE,
                  'Extremely high rate in small workplaces'),
        
        rate_card(ns, 'plot_metal', 'Metal smelting', FALSE,
                  'Generally increasing trend'),
        
        rate_card(ns, 'plot_chemical', 'Chemical & rubber', FALSE,
                  'Sharp increase in the largest workplaces')
      )
    ),
    
    p('Note: Each plot uses a different y-axis scale. Some rates may be unstable due to small worker populations.',
      style = 'color:#555555; font-size:12px;'),
    
    div(
      style = 'border:1px dashed seagreen;
               border-radius:5px; padding:10px;',
      strong('Next Question'),
      p('Do these four industries show different accident characteristics in their accident descriptions?',
        style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;')
  )
}







draw_rate_plot <- function(industry_name) {
  
  selected <- rate_summary %>%
    filter(industry == industry_name)
  
  ggplot(selected,
         aes(x = size_en, y = rate_percent, group = 1)) +
    geom_line(color = 'seagreen', linewidth = 0.8,
              na.rm = TRUE) +
    geom_point(color = 'seagreen', size = 2,
               na.rm = TRUE) +
    geom_text(
      aes(label = sprintf('%.2f', rate_percent)),
      vjust = -0.7, size = 3,
      na.rm = TRUE
    ) +
    scale_x_discrete(drop = FALSE) +
    scale_y_continuous(
      limits = c(0, NA),
      expand = expansion(mult = c(0, 0.2))
    ) +
    labs(
      x = 'Workplace Size',
      y = 'Accident Rate (%)'
    ) +
    theme_minimal(base_size = 10) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.minor = element_blank()
    )
}


########
mod_connection_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    output$plot_food <- renderPlot({
      draw_rate_plot('식료품제조업')
    })
    
    output$plot_ship <- renderPlot({
      draw_rate_plot('선박건조및수리업')
    })
    
    output$plot_metal <- renderPlot({
      draw_rate_plot('금속제련업')
    })
    
    output$plot_chemical <- renderPlot({
      draw_rate_plot('화학및고무제품제조업')
    })
    
  })
}
