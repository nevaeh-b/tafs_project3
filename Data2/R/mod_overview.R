mod_overview_ui <- function(id){
  ns <- NS(id)
  
  tagList(
    # 01       
    h3('01. Dataset & Vectorization' ,style = 'font-weight:bold;'),
    p('Industrial Accident High-Risk Factors (SIF) Archive'),
    layout_columns(
      card(
        style = 'border:1.5px solid seagreen; background-color:#F2F8F4;',
        h4('Documents'),
        h2(nrow(X))
      ),
      card(
        style = 'border:1.5px solid seagreen; background-color:#F2F8F4;',
        h4('Original Variables'),
        h2(ncol(metadata))
      ),
      card(
        style = 'border:1.5px solid seagreen; background-color:#F2F8F4;',
        h4('TF-IDF Features'),
        h2(ncol(X))
      )
    ),
    p('This dataset contains 2,573 industrial accident records from the SIF Archive. Each document describes the circumstances of an industrial accident. We use the accident descriptions for text analysis.', style = 'color:#555555; font-size:14px;'),
    
    layout_columns(
      card(
        style = 'border:1.5px solid seagreen;',
        h4('Step 1. Original Text'),
        p('Accident descriptions')
      ),
      card(
        style = 'border:1.5px solid seagreen;',
        h4('Step 2. Tokenization'),
        p('Korean morphological analysis using Kiwi')
      ),
      card(
        style = 'border:1.5px solid seagreen;',
        h4('Step 3. TF-IDF'),
        p('Document-term matrix with TF-IDF weights')
      )
    ),
    p('A feature is a token used to represent a document numerically. TF-IDF assigns weights based on how frequently a token appears in a document and how rare it is across all documents.', style = 'color:#555555; font-size:14px;'),
    
    br(),
    
    h4('TF-IDF Matrix Preview'),
    
    p('For visualization purposes, only the first 50 documents and 100 features of the full TF-IDF matrix are displayed.',
      style = 'color:#555555; font-size:14px;'),
    
    div(
      style = 'width:800px; margin:auto;',
      
      p('White indicates zero values, and darker green indicates higher TF-IDF weights.',
        br(),
        'A value of zero means that the corresponding feature does not appear in that document.',
        style = 'font-size:13px; color:gray; text-align:right;'),
      plotOutput(ns('tfidf_matrix'), width = '800px', height = '400px')
    ),
    p('The statistics below are calculated using the entire TF-IDF matrix.',
      style = 'color:#555555; font-size:14px;'),
    
    layout_columns(
      card(
        h4('Zero Values (Sparsity)'),
        h2(paste0(round(sparsity, 2), '%'))
      ),
      card(
        h4('Average Unique Features  per Document'),
        h2(round(avg_features, 2))
      )
    ),
    
    br(),
    div(
      style = 'background-color: #E8F5E9;
           border-left: 4px solid seagreen;
           padding: 10px;',
      strong('Observation & What We Learned'),
      p('Most values are zero, indicating that the TF-IDF matrix is sparse.',
        br(),
        'Although the entire dataset contains 4,711 unique features, each accident description contains only 36.77 unique features on average.',
        style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    
    # 02
    h3('02. Feature Distribution', style = 'font-weight:bold;'),
    
    p(
      strong('Document Frequency (DF): '),
      'The number of documents containing a feature',
      br(),
      strong('Mean TF-IDF: '),
      'The average TF-IDF weight of a feature across all documents, including zeros'
    ),
    selectInput(
      ns('dist_type'), 'Select Metric', choices = c('Document Frequency', 'Mean TF-IDF')
    ),
    p('The left plot shows the overall distribution, while the right plot provides a more detailed view of the values concentrated in the lower range.',
      style = 'color:#555555; font-size:14px;'), 
    
    layout_columns(
      col_widths = c(6, 6),
      plotOutput(ns('feature_dist'), height='400px'),
      plotOutput(ns('feature_dist_detail'), height='400px')
    ),
    
    div(
      style = 'width:60%; margin:20px auto;',
      card(
        h4('Summary Statistics'),
        tableOutput(ns('dist_summary'))
      )
    ),
    
    
    layout_columns(
      card(
        h4('Rare Features (DF = 1)'),
        h2(rare_count)
      ),
      card(
        h4('Proportion of Rare Features'),
        h2(paste0(round(rare_ratio, 2), '%'))
      )
    ),
    
    div(
      style = 'background-color:#E8F5E9;
           border-left:4px solid seagreen;
           padding:10px;
           white-space:pre-line;',
      strong('Observation & What We Learned'),
      textOutput(ns('dist_observation'))
    ),
    br(),
    
    div(
      style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
      strong('Next Questions'),
      p('1. Which features have the highest and lowest values?',
        br(),
        '2. Should extremely high or low values be treated as outliers?',
        style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    #03
    h3('03. Feature Exploration', style = 'font-weight:bold;'),
    p('Explore features with the highest and lowest values based on Document Frequency or Mean TF-IDF.'),
    
    div(
      style = 'width:75%; margin:20px auto;',
      layout_columns(
        selectInput(
          ns('feature_metric'), 'Metric', choices=c('Document Frequency', 'Mean TF-IDF')
        ),
        selectInput(
          ns('feature_rank'), 'Ranking', choices = c('Top', 'Bottom')
        ),
        sliderInput(
          ns('feature_n'), 'Number of Features', min=1, max=20, value=10, step=1
        )
      )
    ),
    plotOutput(ns('feature_rank_plot'), height='450px'),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('1. High-ranking features include many date-related terms and grammatical elements.',
        br(),
        '2. Many features share the lowest document frequency (DF = 1).',
        br(),
        br(),
        'Frequently occurring features do not necessarily provide meaningful information about accident characteristics.',
        style = 'margin-bottom:0;'),
      
      br(),
      strong('Preliminary Preprocessing Decision'),
      p('Remove date-related terms and unnecessary grammatical elements that provide little information about accident.',
        style='margin-bottom:0;')
    ),
    br(),
    
    div(style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
        strong('Next Question'),
        p('1. Are all these rare features unnecessary?',
          br(),
          '2. Are these features rare because of tokenization errors or irrelevant terms, or because they describe specific accident characteristics?',
          style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    
    # 04
    h3('04. Relationship Exploration', style = 'font-weight:bold;'),
    h4('Document Frequency and Mean TF-IDF'),
    
    div(
      align = 'center',
      plotOutput(ns('relationship_mean'), width = '800px', height = '400px')
    ),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('Document frequency and Mean TF-IDF show a positive relationship.',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    div(
      style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
      strong('Next Questions'),
      p('1. Are more frequent features really more important?',
        br(),
        '2. Could this relationship be influenced by the fact that 49.10% of features appear in only one document?',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    h4('Alternative Approach'),
    p('Mean TF-IDF includes many zero values from documents that do not contain the feature.',
      br(),
      'To reduce the effect of these zero values, we calculate Nonzero Mean TF-IDF.'),
    
    layout_columns(
      card(
        h4('Mean TF-IDF'),
        strong('Sum of TF-IDF / Total Documents'),
        p('Includes all documents.')
      ),
      card(
        h4('Nonzero Mean TF-IDF'),
        strong('Sum of TF-IDF / Document Frequency'),
        p('Includes only documents containing the feature.')
      )
    ),
    p('A rare feature may have a low Mean TF-IDF because most documents do not contain it, even if it has a high weight in the documents where it appears.', style = 'color:#555555; font-size:12px;'),
    
    layout_columns(
      plotOutput(ns('relationship_mean_compare'), height = '400px'),
      plotOutput(ns('relationship_nonzero'), height = '400px')
    ),
    p('Each point represents one feature. Both plots use Document Frequency on the x-axis. The left plot uses Mean TF-IDF, while the right plot uses Nonzero Mean TF-IDF on the y-axis.', style = 'color:#555555; font-size:10px;'),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We learned'),
      p('1. After excluding zero values, a negative relationship appears.',
        br(),
        '2. Some rare features have high TF-IDF weights in the documents where they appear.',
        br(),
        br(),
        'Averaging across all documents may hide the importance of rare features within individual documents.',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    div(
      style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
      strong('Next Questions'),
      p('1. Which rare features have high Nonzero Mean TF-IDF values?',
        br(),
        '2. Do they provide meaningful information about accidents?',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    h4('Exploring Rare Features'),
    p('19 out of the top 20 features (95%) have a document frequency of 1.'),
    layout_columns(
      col_widths = c(6, 6),
      
      div(
        style = 'height:350px; overflow-y:auto;',
        tableOutput(ns('nonzero_top_table'))
      ),
      
      card(
        h4('Explore a Feature'),
        
        selectInput(
          ns('rare_feature'), 'Select Feature',
          choices = nonzero_table$Feature,
          selected = '청소차'
        ),
        
        textOutput(ns('rare_df')),
        textOutput(ns('rare_score')),
        
        br(),
        strong('Original Accident Description'),
        div(
          style = 'white-space:pre-wrap;',
          textOutput(ns('rare_case_text'))
        )
      )
    ),
    
    br(),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('Some rare features provide specific information about accident characteristics.',
        style = 'margin-bottom:0;'),
      br(),
      strong('Preprocessing Decision'),
      p('Low document frequency does not necessarily mean low importance.',
        br(),
        '-> Do not automatically remove features with DF = 1.',
        style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    #05 
    h3('05. Final Preprocessing Strategy', style = 'font-weight:bold;'),
    
    layout_columns(
      card(
        h4('Remove', style='color:firebrick;'),
        tags$ul(
          tags$li('Date-related expressions'),
          tags$li('Unnecessary grammatical elements'),
          tags$li('Common terms with little information about accident characteristics')
        )
      ),
      card(
        h4('Preserve', style='color:seagreen;'),
        tags$ul(
          tags$li('Rare features with meaningful information'),
          tags$li('Specialized industrial terms'),
          tags$li('Features describing specific accident characteristics')
        )
      )
    ),
    
    p('Preprocessing decisions are based on both statistical patterns and the meaning of features.',
      style = 'color:gray; text-align:center;')
  )
}




########
mod_overview_server <- function(id){
  moduleServer(id, function(input, output, session){
    output$tfidf_matrix <- renderPlot({
      par(mar = c(4, 4, 1, 1))
      image(x=1:100, y=1:50, z=t(as.matrix(X[1:50, 1:100])), col = colorRampPalette(c('white', 'seagreen'))(100), xlab='Feature Index', ylab ='Document Index', cex.lab = 1.4, cex.axis = 1.2)
    })
    
    # Data overview - 02
    output$feature_dist <- renderPlot({
      if (input$dist_type == 'Document Frequency'){
        hist(doc_freq, breaks = 50, col = 'seagreen', 
             main = 'Distribution of Document Frequency', 
             xlab='Document Frequency', ylab = 'Number of Features')
      } else{
        hist(mean_tfidf, breaks = 50, col = 'seagreen',
             main = 'Distribution of Mean TF-IDF',
             xlab = 'Mean TF-IDF', ylab = 'Number of Features')
      }
    })
    
    output$feature_dist_detail <- renderPlot({
      if (input$dist_type == 'Document Frequency'){
        df_group <- cut(
          doc_freq, breaks = c(0, 1, 2, 5, 20, 100, Inf),
          labels = c('1', '2', '3-5', '6-20', '21-100', '101+')
        )
        bp <- barplot(
          table(df_group), col='seagreen',
          main='Detailed Distribution of DF',
          xlab='Document Frequency Range', ylab='Number of Features', ylim = c(0, 3000), cex.names=0.85
        )
        text(
          x = bp, y=table(df_group),
          labels=table(df_group), pos=3, cex=0.9
        )
      } else {
        hist(
          log10(mean_tfidf), breaks=50, col='seagreen',
          main='Detailed Distribution of Mean TF-IDF',
          xlab='Log10(Mean TF-IDF)', ylab='Number of Features'
        )
      }
    })
    
    output$dist_summary <- renderTable({
      if (input$dist_type == 'Document Frequency'){
        stats <- summary(doc_freq)
      } else{
        stats <- summary(mean_tfidf)
      }
      data.frame(
        Statistic = names(stats),
        Value = as.numeric(stats)
      )
    }, digits=6)
    
    output$dist_observation <- renderText({
      if (input$dist_type == 'Document Frequency'){
        paste(
          '1. The distribution is strongly right-skewed.',
          '2. Approximately 76.7% of features appear in five or fewer documents.',
          '3. The median DF is 2, while the mean is approximately 20.',
          '',
          'A small number of highly frequent features pull the mean upward.',
          sep = '\n'
        )
      } else{ 
        paste(
          '1. The original distribution is strongly right-skewed.',
          '2. The log-transformed distribution reveals variation among features with low weights.',
          '3. The median is 0.000190, while the mean is 0.001056.',
          '',
          'Most features have low average weights, while a few features have relatively high weights.',
          sep = '\n'
        )
      }
    })
    
    
    # Data overview - 03
    output$feature_rank_plot <- renderPlot({
      if (input$feature_metric == 'Document Frequency'){
        values <- doc_freq
      } else{
        values <- mean_tfidf
      }
      
      if (input$feature_rank == 'Top'){
        values <- sort(values, decreasing=TRUE)
      } else{
        values <- sort(values, decreasing=FALSE)
      }
      
      selected <- head(values, input$feature_n)
      
      if (input$feature_metric == 'Document Frequency'){
        x_limit <- c(0, max(10, max(selected)))
      }else{
        x_limit <- c(0, max(0.0002, max(selected)))
      }
      
      par(mar=c(5, 12, 3, 2))
      bp <- barplot(
        rev(selected), horiz = TRUE, las=1, col='seagreen', 
        xlab=input$feature_metric, main = paste(input$feature_rank, input$feature_n, 'Features'),
        xlim = c(0, x_limit[2] * 1.3), cex.names=1.1, cex.lab=1.3
      )
      
      if (input$feature_metric == 'Document Frequency'){
        value_labels <- paste0(
          rev(selected), ' (',
          round(rev(selected) / nrow(X) * 100, 2), '%)'
        )
      } else{
        value_labels <- round(rev(selected), 6)
      }
      
      text(
        x = rev(selected), y = bp,
        labels = value_labels,
        pos = 4, cex = 1
      )
      
    })
    
    # 04. Relationship Exploration
    output$relationship_mean <- renderPlot({
      plot(doc_freq, mean_tfidf, pch=19, col = rgb(46, 139, 87, 80, maxColorValue = 255),
           xlab='Document Frequency', ylab='Mean TF-IDF', main='DF vs Mean TF-IDF',
           cex.lab=1.3)
    })
    
    output$relationship_nonzero <- renderPlot({
      plot(
        doc_freq, mean_tfidf_nonzero,
        pch = 19, col = rgb(46, 139, 87, 80, maxColorValue = 255),
        xlab = 'Document Frequency', ylab = 'Nonzero Mean TF-IDF',
        main = 'DF vs. Nonzero Mean TF-IDF',
        cex.lab = 1.3
      )
    })
    
    output$relationship_mean_compare <- renderPlot({
      plot(
        doc_freq, mean_tfidf,
        pch = 19, col = rgb(46, 139, 87, 80, maxColorValue = 255),
        xlab = 'Document Frequency', ylab = 'Mean TF-IDF',
        main = 'DF vs. Mean TF-IDF', cex.lab = 1.3
      )
    })
    
    output$nonzero_top_table <- renderTable({
      nonzero_table
    }, digits = 6)
    
    output$rare_df <- renderText({
      paste('Document Frequency:', doc_freq[input$rare_feature])
    })
    
    output$rare_score <- renderText({
      paste('Nonzero Mean TF-IDF:',
            round(mean_tfidf_nonzero[input$rare_feature], 6))
    })
    
    output$rare_case_text <- renderText({
      idx <- which(X[, input$rare_feature] > 0)
      paste(metadata$재해개요[idx], collapse = '\n\n')
    })
  })
}