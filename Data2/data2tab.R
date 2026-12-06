library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(Matrix)

source('R/data_overview_prep.R', encoding = 'UTF-8', local = TRUE)
source('R/mod_overview.R', encoding = 'UTF-8', local = TRUE)
source('R/mod_preprocessing.R', encoding = 'UTF-8', local = TRUE)

source('R/data_prep.R', encoding = 'UTF-8', local = TRUE)
source('R/mod_heatmap.R', encoding = 'UTF-8', local = TRUE)
source('R/mod_hypothesis.R', encoding = 'UTF-8', local = TRUE)
source('R/mod_summary.R', encoding = 'UTF-8', local = TRUE)

d <- load_accident_data('.')

source('R/mod_connection.R', encoding = 'UTF-8', local = TRUE)

####### UI #######
data2_ui <- function() tagList(
  h2('Data 2: Text Analysis'),
  
  tabsetPanel(
    tabPanel('Data Overview',
             mod_overview_ui('overview')),
    
    
    tabPanel('Preprocessing',
             mod_preprocessing_ui('prep')),
    
    tabPanel('Industry Comparison',
             mod_connection_ui('connection'),
             mod_heatmap_ui('heat'),
             hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
             mod_hypothesis_ui('hyp'),
             hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
             mod_summary_ui('sum'))
    
  )
  
)





######## server #########
data2_server <- function(input, output, session) {
  mod_overview_server('overview')
  mod_preprocessing_server('prep')
  mod_connection_server('connection')
  
  mod_heatmap_server('heat', d)
  mod_hypothesis_server('hyp', d)
  mod_summary_server('sum', d)
  
}



