mod_preprocessing_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # First
    h3('01. First Preprocessing', style = 'font-weight:bold;' ),
    p('Based on our exploration, we applied three preprocessing rules.'),
    
    layout_columns(
      card(
        h4('Date Expressions'),
        p('Remove date expressions using regular expressions.'),
        strong('Example'),
        p('2019년 1월경')
      ),
      
      card(
        h4('Grammatical Elements'),
        p('Remove particles and endings using Kiwi POS tag.'),
        strong('POS Tags'),
        p('J, E', style='margin-bottom:0;'),
        p('J: Particles(조사), E: Endings(어미)', style='font-size:13px; color:gray;')
      ),
      
      card(
        h4('Stopwords'),
        p('Remove selected common and placeholder terms.'),
        strong('Removed Terms'),
        p('OO, 00, 재해, 자가, 사업장, 중')
      )
    ),
    br(),
    
    h4('Problem During Preprocessing'),
    layout_columns(
      card(
        h4('Original Features'),
        h2(ncol(X))
      ),
      card(
        h4('Removed Features'),
        h2(72)
      ),
      card(
        h4('New Features', style='color:firebrick;'),
        h2(17, style='color:firebrick;')
      )
    ),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Unexpected Finding'),
      p('Although preprocessing was intended to remove unnecessary features, 17 new features appeared.', style = 'margin-bottom:0;')
    ),
    br(),
    
    div(
      style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
      strong('Next Question'),
      p('Why did new features appear after removing unnecessary terms?',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    h4('Problem Identification & Solution'),
    p('Removing date expressions before tokenization changed the tokenization results of some industrial terms.'),
    
    layout_columns(
      card(
        h4('Initial Method'),
        p('Remove dates -> Tokenize -> TF-IDF'),
        hr(),
        strong('Example'),
        p('전동호이스트 -> 전동 / 호 / 이스트',
          style = 'color:firebrick;font-size:20px;font-weight:bold;'),
        p('The original industrial term was incorrectly split.')
      ),
      card(
        h4('Improved Method'),
        p('Tokenize -> Remove selected tokens -> TF-IDF'),
        hr(),
        strong('Example'),
        p('전동호이스트 -> 전동호이스트', style = 'color:seagreen;font-size:20px;font-weight:bold;'),
        p('Original token boundaries are preserved using token position information.')
      )
      
    ),
    br(),
    h4('Results of First Preprocessing'),
    layout_columns(
      card(
        h4('Remaining Features'),
        h2(ncol(X_clean))
      ),
      card(
        h4('Removed Features'),
        h2(length(setdiff(colnames(X), colnames(X_clean))),
           style = 'color:seagreen;')
      ),
      card(
        h4('New Features', style='color:seagreen;'),
        h2(length(setdiff(colnames(X_clean), colnames(X))), style='color:seagreen;')
      ),
      card(
        h4('Rare Feature Retention'),
        h2('99.52%', style='color:seagreen;'),
        p('2302 out of 2313 original rare features preserved.')
      )
    ),
    
    div(
      style='background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('1. The improved method removes unnecessary features without introducing new features.',
        br(),
        '2. Most original rare features are preserved.', 
        br(),
        br(),
        'The order of preprocessing steps can affect tokenization results. Tokenizing before removing unnecessary terms helps preserve original industrial terms.',
        style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    
    # 02
    h3('02. Second Preprocessing', style = 'font-weight:bold;'),
    p('Are unnecessary features still present after the first preprocessing?'),
    
    div(
      style = 'width:60%; margin:20px auto;',
      layout_columns(
        radioButtons(
          ns('prep_stage'), 'Selected Dataset', 
          choices=c('Original', 'First Preprocessing', 'Second Preprocessing'),
          inline=TRUE
        ),
        
        sliderInput(
          ns('prep_n'), 'Number of Features', min=1, max=20, value=20)
      )
    ),
    plotOutput(ns('prep_rank_plot'), height='450px'),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('1. Some unnecessary grammatical elements and punctuation marks remain after the first preprocessing.',
        br(),
        '2. In particular, 하 and 되 still have relatively high Mean TF-IDF values.',
        br(),
        br(),
        'The initial preprocessing rules were not sufficient to remove all unnecessary features.',
        style='margin-bottom:0;'),
      br(),
      
      strong('Additional Stopword Removal'),
      p('Remove six additional features: 하, 되, (, ), 내, ,(쉼표)', style = 'margin-bottom:0;')
    ),
    br(),
    
    h4('L2 Normalization'),
    div(
      style = 'border:1px solid #CFCFCF;
           border-radius:8px;
           background-color:#FAFAFA;
           padding:15px;
           margin:15px auto;
           width:80%;
           text-align:center;',
      
      p('L2 normalization scales each document vector to unit length while preserving its direction.'),
      
      withMathJax(
        p('$$\\hat{v}=\\frac{v}{\\|v\\|_2}$$',
          style = 'margin-bottom:0; font-size:20px;')
      )
    ),
    
    p('Removing features changes the length of document vectors.',
      br(),
      strong('Therefore, L2 normalization was applied again before calculating cosine similarity.')),
    
    layout_columns(
      card(
        h4('Before'),
        h2(ncol(X_clean))
      ),
      card(
        h4('Removed Features'),
        h2(ncol(X_clean) - ncol(X_final))
      ),
      card(
        h4('After'),
        h2(ncol(X_final))
      )
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    
    # 03
    h3('03. Cosine Similarity Comparison', style = 'font-weight:bold;'),
    p('How did preprocessing affect the similarity between accident descriptions?'),
    
    card(
      h4('Cosine Similarity'),
      withMathJax(
        p('$$\\cos(\\theta)=\\frac{A\\cdot B}{\\|A\\|\\|B\\|}$$')
      ),
      p('Measures the similarity between two document vectors.',
        br(),
        'For nonnegative TF-IDF vectors, cosine similarity ranges from 0 to 1. Values closer to 1 indicate more similar feature patterns.',
        style = 'font-size:13px; color:gray; margin-bottom:0;')
    ),
    
    layout_columns(
      card(
        h4('Documents'),
        h2(nrow(X))
      ),
      card(
        h4('Document Pairs'),
        h2(format(choose(nrow(X), 2), big.mark = ',', scientific=FALSE))
      )
    ),
    
    layout_columns(
      col_widths=c(8, 4),
      tags$img(src = 'images/cosine_plot.png', width = '100%'),
      
      card(
        style = 'align-self: start;',
        h4('Summary Statistics'),
        tableOutput(ns('cosine_summary'))
      )
    ),
    p('Red squares highlight the maximum similarities after preprocessing.',
      style = 'color:#555555; font-size:14px;'),
    br(),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Observation & What We Learned'),
      p('1. Mean and median cosine similarity decreased after preprocessing.',
        br(),
        '2. However, the maximum similarity increased to 1.0.',
        br(),
        br(),
        'Preprocessing does not affect all document pairs in the same way. While overall similarity decreased, some documents became more similar.',
        style = 'margin-bottom:0;')
    ),
    br(),
    
    div(
      style = 'border:1px dashed seagreen;border-radius:5px;padding:10px;',
      strong('Next Questions'),
      p('1. Which document pair reached a cosine similarity of 1.0?',
        br(),
        '2. Did preprocessing remove important accident information, resulting in identical vectors?',
        br(),
        '3. Why did some document pairs become less similar after preprocessing?',
        style = 'margin-bottom:0;')
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    
    # 04
    h3('04. Document Pair Comparison', style = 'font-weight:bold;'),
    p('Explore how preprocessing affected individual document pairs.'),
    
    p(
      strong('Maximum Similarity: '),
      'A document pair that reached a similarity of 1.0 after preprocessing.',
      br(),
      strong('Decreased Similarity: '),
      'The document pair with the largest similarity decrease after the first preprocessing.'
    ),
    
    radioButtons(
      ns('pair_case'), 'Select Case', choices = pair_data$Case, inline=TRUE
    ),
    layout_columns(
      card(
        h4('Original'),
        h2(textOutput(ns('pair_original')))
      ),
      card(
        h4('First Preprocessing'),
        h2(textOutput(ns('pair_first')))
      ),
      card(
        h4('Second Preprocessing'),
        h2(textOutput(ns('pair_second')))
      )
    ),
    layout_columns(
      card(
        h4(textOutput(ns('pair_title_a'))),
        textOutput(ns('pair_doc_a'))
      ),
      card(
        h4(textOutput(ns('pair_title_b'))),
        textOutput(ns('pair_doc_b'))
      )
    ),
    br(),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;white-space:pre-line;',
      strong('Observation & What We Learned'),
      textOutput(ns('pair_observation'))
    ),
    
    hr(style = 'border-top:2px solid lightgray; margin:35px 0;'),
    
    # 05
    h3('05. Final Dataset', style = 'font-weight:bold;'),
    layout_columns(
      card(
        h4('Documents'),
        h2(nrow(X_final))
      ),
      card(
        h4('Final Features'),
        h2(ncol(X_final))
      ),
      card(
        h4('Removed Features'),
        h2(ncol(X)-ncol(X_final))
      )
    ),
    
    div(
      style = 'background-color:#E8F5E9;border-left:4px solid seagreen;padding:10px;',
      strong('Final Result'),
      p('All original documents were retained while unnecessary features were removed.',
        br(),
        'The final TF-IDF matrix will be used for further accident analysis.')
    ),
    
    br(),
    
    card(
      h4('Limitations'),
      
      strong('1. Dataset Coverage'),
      p('The SIF Archive may not represent all industrial accidents.'),
      
      strong('2. Remaining Noise'),
      p('Preserving rare features may also retain some irrelevant terms and tokenization errors.'),
      
      strong('3. Limited Validation'),
      p('The selected document pairs illustrate preprocessing effects but cannot guarantee information preservation across all documents.'),
      
      strong('4. Semantic Limitations'),
      p('TF-IDF does not fully capture word order or contextual meaning.'),
      
      strong('5. Tokenization Limitations'),
      p('Morphological analysis may produce tokens that are difficult to interpret independently. For example, "끼어" may be represented as "끼". This limitation should be considered when interpreting keywords in the following analysis.',
        style = 'margin-bottom:0;')
    )
  )
}




######
mod_preprocessing_server <- function(id){
  moduleServer(id, function(input, output,session){
    # Preprocessing
    ## 02
    output$prep_rank_plot <- renderPlot({
      if (input$prep_stage == 'Original'){
        values <- mean_tfidf
      } else if (input$prep_stage == 'First Preprocessing'){
        values <- mean_tfidf_clean
      } else{
        values <- mean_tfidf_final
      }
      
      selected <- head(sort(values, decreasing=TRUE), input$prep_n)
      
      par(mar = c(5, 10, 3, 2))
      bp <- barplot(
        rev(selected), horiz=TRUE, las =1, col = 'seagreen',
        border=NA, xlab = 'Mean TF-IDF', main=paste('Top', input$prep_n, 'Features'),
        xlim = c(0, max(mean_tfidf, mean_tfidf_clean, mean_tfidf_final)*1.2),
        cex.names = 1.1,
        cex.lab=1.3
      )
      
      text(
        x=rev(selected), y = bp, labels = sprintf('%.6f', rev(selected)),
        pos=4, cex=1
      )
    })
    
    # 03
    output$cosine_summary <- renderTable({
      result <- cosine_summary
      result$Second <- sprintf('%.5f', result$Second)
      result$Second[3] <- paste0(
        '<span style="border:2px solid firebrick; padding:3px;">',
        result$Second[3],
        '</span>'
      )
      result
    }, digits = 5, sanitize.text.function = identity)
    
    # 04
    selected_pair <- reactive({
      pair_data[pair_data$Case == input$pair_case, ]
    })
    
    output$pair_original <- renderText({
      sprintf('%.5f', selected_pair()$Original)
    })
    output$pair_first <- renderText({
      sprintf('%.5f', selected_pair()$First)
    })
    output$pair_second <- renderText({
      sprintf('%.5f', selected_pair()$Second)
    })
    output$pair_title_a <- renderText({
      paste0('Document #', selected_pair()$Doc_A)
    })
    output$pair_title_b <- renderText({
      paste0('Document #', selected_pair()$Doc_B)
    })
    output$pair_doc_a <- renderText({
      metadata$재해개요[selected_pair()$Doc_A]
    })
    output$pair_doc_b <- renderText({
      metadata$재해개요[selected_pair()$Doc_B]
    })
    
    output$pair_observation <- renderText({
      if (input$pair_case == 'Maximum Similarity'){
        paste('The two documents describe nearly identical accident circumstances.', 'Removing dates and grammatical elements increased their similarity without apparent loss of key accident information.', sep = '\n')
      } else{
        paste('The two documents share similar date expressions and common terms but describe different accidents.', 'Removing these expressions substantially reduced their similarity.', sep = '\n')
      }
    })
  })
}