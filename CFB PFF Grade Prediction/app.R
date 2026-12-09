library(shiny)
library(tidyverse)
library(tidymodels)
library(plotly)
library(DT)
library(bslib)


# load the fitted qb and ed models
qb_model <- readRDS("qb_model.rds")
ed_model <- readRDS("ed_model.rds")

# load the exploration datasets
qb_exploration <- read_csv("qb_exploration.csv")
ed_exploration <- read_csv("ed_exploration.csv")


# create a summary statistic box
summary_box <- function(label, value) {
  
  div(
    style = "background-color: #1B283B;
             border: 1px solid #435166;
             border-radius: 8px;
             padding: 15px;
             margin-bottom: 15px;",
    
    h5(label),
    
    h3(value, style = "font-weight: bold;")
    
  )
  
}


# user interface
ui <- fluidPage(
  
  # customize the overall app theme
  theme = bs_theme(
    version = 5,
    bg = "#142033",
    fg = "#F1F5F9",
    primary = "#60A5FA",
    secondary = "#475569",
    base_font = font_google("Inter"),
    heading_font = font_google("Rajdhani")
  ),
  
  # improve button readability
  tags$head(
    tags$style(HTML("
      .btn-default, .btn-secondary, .btn-outline-secondary {
        background-color: #475569;
        color: #F1F5F9;
        border-color: #64748B;
      }

      .btn-default:hover, .btn-secondary:hover, .btn-outline-secondary:hover {
        background-color: #64748B;
        color: #FFFFFF;
      }
    "))
  ),
  
  titlePanel("CFB PFF Grade Prediction"),
  
  tabsetPanel(
    
    # home tab
    tabPanel(
      
      "Home",
      
      br(),
      
      h2("Welcome to College Football PFF Grade Prediction"),
      
      br(),
      
      h3(tags$u("About the App")),
      
      p("The primary objective of this project is to investigate
         whether statistical models can serve as a viable
         alternative to traditional play-by-play human evaluation
         in generating overall PFF player grades."),
      
      br(),
      
      h3(tags$u("Grade Prediction")),
      
      p("The Quarterback (QB) and Edge Defender (ED) tabs
         allow users to generate predicted PFF offense and
         defense grades on new, unseen data."),
      
      p("Both models utilize multiple linear regression to
         estimate overall player grades based on individual
         game-level performance statistics. The models were
         trained using historical college football data
         prior to the 2025 season."),
      
      p("Users can download the corresponding CSV template,
         enter player performance statistics, upload the
         completed CSV, and generate predicted player grades.
         Users can also examine summary statistics of their
         generated predictions, view color-coded grades based 
         on PFF grading benchmarks, and download their predicted
         results as a CSV file."),
      
      br(),
      
      h3(tags$u("Model Exploration")),
      
      p("The QB Model Exploration and ED Model Exploration
         tabs allow users to explore model performance on
         the held-out test datasets, consisting of player
         observations from teams during the 2025
         college football season."),
      
      p("Users can examine interactive visualizations of
         observed versus predicted PFF grades, evaluate 
         overall model accuracy, assess model performance 
         across different PFF grade ranges, and explore
         individual player performances through customizable
         data tables."),
      
      p("The exploration pages display the original,
         unrestricted model predictions to provide
         transparency into model performance, prediction
         errors, and potential limitations."),
      
      br(),
      br(),
      
      h3(tags$u("Project Resources")),
      
      p(
        "The complete model development code and data dictionaries
         are available in the project's GitHub repository. These
         resources provide additional insight into the data,
         statistical methodology, and model development process."
      ),
      
      tags$a(
        href = "https://github.com/IsiahPerine/Sports-Analytics-Project",
        target = "_blank",
        icon("github"),
        " View GitHub Repository",
        style = "font-size: 18px; font-weight: bold;"
      )
      
      
    ),
    
    # quarterback tab
    tabPanel(
      
      "Quarterback (QB)",
      
      br(),
      
      sidebarLayout(
        
        sidebarPanel(
          
          # download the qb csv template
          downloadButton(
            outputId = "download_qb_template",
            label = "Download QB CSV Template"
          ),
          
          br(),
          br(),
          
          # upload the completed qb csv
          fileInput(
            inputId = "qb_uploaded_data",
            label = "Upload Completed CSV:",
            accept = ".csv"
          ),
          
          # generate qb predictions
          actionButton(
            inputId = "qb_predict",
            label = "Generate Predictions"
          )
          
        ),
        
        mainPanel(
          
          # display summary statistics of generated predictions
          uiOutput("qb_prediction_summary"),
          
          br(),
          
          # display predicted offense grades
          h3("Predicted Player Grades"),
          
          DTOutput("qb_predictions"),
          
          br(),
          
          # display the download button after predictions are generated
          uiOutput("qb_download_button")
          
        )
        
      )
      
    ),
    
    
    # edge defender tab
    tabPanel(
      
      "Edge Defender (ED)",
      
      br(),
      
      sidebarLayout(
        
        sidebarPanel(
          
          # download the ed csv template
          downloadButton(
            outputId = "download_ed_template",
            label = "Download ED CSV Template"
          ),
          
          br(),
          br(),
          
          # upload the completed ed csv
          fileInput(
            inputId = "ed_uploaded_data",
            label = "Upload Completed CSV:",
            accept = ".csv"
          ),
          
          # generate ed predictions
          actionButton(
            inputId = "ed_predict",
            label = "Generate Predictions"
          )
          
        ),
        
        mainPanel(
          
          # display summary statistics of generated predictions
          uiOutput("ed_prediction_summary"),
          
          br(),
          
          # display predicted defense grades
          h3("Predicted Player Grades"),
          
          DTOutput("ed_predictions"),
          
          br(),
          
          # display the download button after predictions are generated
          uiOutput("ed_download_button")
          
        )
        
      )
      
    ),
    
    # qb model exploration tab
    tabPanel(
      
      "QB Model Exploration",
      
      br(),
      
      h3("Quarterback Model Exploration"),
      
      # display qb test set performance metrics
      fluidRow(
        
        column(
          width = 6,
          wellPanel(
            h4("Test RMSE"),
            h2(textOutput("qb_rmse"))
          )
        ),
        
        column(
          width = 6,
          wellPanel(
            h4("Test MAE"),
            h2(textOutput("qb_mae"))
          )
        )
        
      ),
      
      br(),
      
      # display prediction accuracy within a margin of error
      h3("Prediction Accuracy Within a Margin of Error"),
      
      sliderInput(
        inputId = "qb_margin",
        label = "Acceptable Margin of Error (Grade Points):",
        min = 1,
        max = 20,
        value = 10,
        step = 1
      ),
      
      textOutput("qb_margin_accuracy"),
      
      br(),
      br(),
      
      # display observed vs predicted offense grades
      plotlyOutput("qb_observed_predicted", height = "500px"),
      
      br(),
      
      # display model performance across grade ranges
      h3("Model Performance Across Grade Ranges"),
      
      DTOutput("qb_grade_performance"),
      
      p(
        "Model performance is evaluated across observed PFF grade
  ranges using the 2025 test dataset. Positive bias indicates
  overprediction, while negative bias indicates underprediction.
  Lower RMSE and MAE values indicate greater prediction accuracy.",
        style = "font-size: 14px; color: #94A3B8;"
      ),
      
      br(),
      
      h3("Quarterback Test Set Predictions"),
      
      # select variables to display in the table
      selectInput(
        inputId = "qb_table_variables",
        label = "Select Variables:",
        choices = names(qb_exploration),
        selected = c("PLAYER.ID", "NAME", "WEEK",
                     "OFFENSE.GRADE", "PREDICTED.OFFENSE.GRADE",
                     "RESIDUAL"),
        multiple = TRUE,
        width = "100%"
      ),
      
      # display the selected variables
      DTOutput("qb_exploration_table")
      
    ),
    
    # ed model exploration tab
    tabPanel(
      
      "ED Model Exploration",
      
      br(),
      
      h3("Edge Defender Model Exploration"),
      
      # display ed test set performance metrics
      fluidRow(
        
        column(
          width = 6,
          wellPanel(
            h4("Test RMSE"),
            h2(textOutput("ed_rmse"))
          )
        ),
        
        column(
          width = 6,
          wellPanel(
            h4("Test MAE"),
            h2(textOutput("ed_mae"))
          )
        )
        
      ),
      
      br(),
      
      # display prediction accuracy within a margin of error
      h3("Prediction Accuracy Within a Margin of Error"),
      
      sliderInput(
        inputId = "ed_margin",
        label = "Acceptable Margin of Error (Grade Points):",
        min = 1,
        max = 20,
        value = 10,
        step = 1
      ),
      
      textOutput("ed_margin_accuracy"),
      
      br(),
      br(),
      
      # display observed vs predicted defense grades
      plotlyOutput("ed_observed_predicted", height = "500px"),
      
      br(),
      br(),
      
      # display model performance across grade ranges
      h3("Model Performance Across Grade Ranges"),
      
      DTOutput("ed_grade_performance"),
      
      p(
        "Model performance is evaluated across observed PFF grade
  ranges using the 2025 test dataset. Positive bias indicates
  overprediction, while negative bias indicates underprediction.
  Lower RMSE and MAE values indicate greater prediction accuracy.",
        style = "font-size: 14px; color: #94A3B8;"
      ),
      
      br(),
      
      h3("Edge Defender Test Set Predictions"),
      
      # select variables to display in the table
      selectInput(
        inputId = "ed_table_variables",
        label = "Select Variables:",
        choices = names(ed_exploration),
        selected = c("PLAYER.ID", "NAME", "WEEK",
                     "DEFENSE.GRADE", "PREDICTED.DEFENSE.GRADE",
                     "RESIDUAL"),
        multiple = TRUE,
        width = "100%"
      ),
      
      # display the selected variables
      DTOutput("ed_exploration_table")
      
    )
    
  )
  
)


# server
server <- function(input, output, session) {
  
  # download the qb csv template
  output$download_qb_template <- downloadHandler(
    
    filename = function() {
      
      "qb_template.csv"
      
    },
    
    content = function(file) {
      
      file.copy("qb_template.csv", file)
      
    }
    
  )
  
  
  # read the uploaded qb csv file
  qb_player_data <- reactive({
    
    req(input$qb_uploaded_data)
    
    read_csv(
      input$qb_uploaded_data$datapath,
      show_col_types = FALSE
    )
    
  })
  
  
  # generate predicted offense grades
  qb_predictions <- eventReactive(input$qb_predict, {
    
    # restore excluded qb id variables
    qb_data <- qb_player_data() |>
      mutate(
        POSITION = "QB",
        PASS.GRADE = NA_real_,
        RUSH.GRADE = NA_real_
      )
    
    # generate predicted offense grades
    qb_grades <- predict(qb_model, new_data = qb_data) |>
      mutate(.pred = pmin(pmax(.pred, 0), 100)) |>
      rename("Offense Grade" = .pred)
    
    # combine player information and predicted grades
    qb_data |>
      select(PLAYER.ID, NAME) |>
      mutate(PLAYER.ID = as.character(PLAYER.ID)) |>
      bind_cols(qb_grades) |>
      rename("Player ID" = PLAYER.ID,
             "Name" = NAME)
    
  })
  
  
  # display information
  output$qb_predictions <- renderDT({
    
    datatable(
      qb_predictions(),
      rownames = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        ordering = FALSE
      )
    ) |>
      formatRound(
        columns = "Offense Grade",
        digits = 2
      ) |>
      formatStyle(
        columns = "Offense Grade",
        color = styleInterval(
          c(59.99, 69.99, 79.99, 89.99),
          c("#F87171", "#FACC15", "#BEF264",
            "#4ADE80", "#60A5FA")
        ),
        fontWeight = "bold"
      )
    
  })
  
  # display summary statistics of generated offense grades
  output$qb_prediction_summary <- renderUI({
    
    req(qb_predictions())
    
    grades <- qb_predictions()$`Offense Grade`
    
    tagList(
      
      h3("Summary of Generated Predictions"),
      
      fluidRow(
        
        column(4, summary_box("Total Predictions", length(grades))),
        
        column(4, summary_box("Mean Grade", round(mean(grades), 2))),
        
        column(4, summary_box("Median Grade", round(median(grades), 2)))
        
      ),
      
      fluidRow(
        
        column(4, summary_box("Minimum Grade", round(min(grades), 2))),
        
        column(4, summary_box("Maximum Grade", round(max(grades), 2)))
        
      ),
      
      br()
      
    )
    
  })
  
  # download the ed csv template
  output$download_ed_template <- downloadHandler(
    
    filename = function() {
      
      "ed_template.csv"
      
    },
    
    content = function(file) {
      
      file.copy("ed_template.csv", file)
      
    }
    
  )
  
  
  # read the uploaded ed csv file
  ed_player_data <- reactive({
    
    req(input$ed_uploaded_data)
    
    read_csv(
      input$ed_uploaded_data$datapath,
      show_col_types = FALSE
    )
    
  })
  
  
  # generate predicted defense grades
  ed_predictions <- eventReactive(input$ed_predict, {
    
    # restore excluded ed id variables
    ed_data <- ed_player_data() |>
      mutate(
        POSITION = "ED",
        RUN.DEFENSE.GRADE = NA_real_,
        PASS.RUSH.GRADE = NA_real_
      )
    
    # generate predicted defense grades
    ed_grades <- predict(ed_model, new_data = ed_data) |>
      mutate(.pred = pmin(pmax(.pred, 0), 100)) |>
      rename("Defense Grade" = .pred)
    
    # combine player information and predicted grades
    ed_data |>
      select(PLAYER.ID, NAME) |>
      mutate(PLAYER.ID = as.character(PLAYER.ID)) |>
      bind_cols(ed_grades) |>
      rename("Player ID" = PLAYER.ID,
             "Name" = NAME)
    
  })
  
  
  # display information
  # display information
  output$ed_predictions <- renderDT({
    
    datatable(
      ed_predictions(),
      rownames = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        ordering = FALSE
      )
    ) |>
      formatRound(
        columns = "Defense Grade",
        digits = 2
      ) |>
      formatStyle(
        columns = "Defense Grade",
        color = styleInterval(
          c(59.99, 69.99, 79.99, 89.99),
          c("#F87171", "#FACC15", "#BEF264",
            "#4ADE80", "#60A5FA")
        ),
        fontWeight = "bold"
      )
    
  })
  
  # display summary statistics of generated defense grades
  output$ed_prediction_summary <- renderUI({
    
    req(ed_predictions())
    
    grades <- ed_predictions()$`Defense Grade`
    
    tagList(
      
      h3("Summary of Generated Predictions"),
      
      fluidRow(
        
        column(4, summary_box("Total Predictions", length(grades))),
        
        column(4, summary_box("Mean Grade", round(mean(grades), 2))),
        
        column(4, summary_box("Median Grade", round(median(grades), 2)))
        
      ),
      
      fluidRow(
        
        column(4, summary_box("Minimum Grade", round(min(grades), 2))),
        
        column(4, summary_box("Maximum Grade", round(max(grades), 2)))
        
      ),
      
      br()
      
    )
    
  })
  
  # plot observed vs predicted offense grades
  output$qb_observed_predicted <- renderPlotly({
    
    p <- ggplot(qb_exploration,
                aes(x = OFFENSE.GRADE,
                    y = PREDICTED.OFFENSE.GRADE,
                    text = paste0(
                      "Name: ", NAME,
                      "<br>Week: ", WEEK,
                      "<br>Observed Grade: ", round(OFFENSE.GRADE, 2),
                      "<br>Predicted Grade: ", round(PREDICTED.OFFENSE.GRADE, 2)
                    ))) +
      geom_point(alpha = 0.4) +
      geom_abline(intercept = 0, slope = 1,
                  color = "red", linetype = "dashed") +
      labs(
        title = "Observed vs. Predicted Offense Grades",
        x = "Observed Offense Grade",
        y = "Predicted Offense Grade"
      ) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
    
  })
  
  # examine qb model performance across observed grade ranges
  output$qb_grade_performance <- renderDT({
    
    qb_exploration |>
      mutate(
        Grade.Range = cut(
          OFFENSE.GRADE,
          breaks = c(-Inf, 60, 70, 80, 90, Inf),
          labels = c("Below 60", "60-69.99", "70-79.99",
                     "80-89.99", "90-100"),
          right = FALSE
        )
      ) |>
      group_by(Grade.Range) |>
      summarise(
        Count = n(),
        RMSE = sqrt(mean(RESIDUAL^2)),
        MAE = mean(abs(RESIDUAL)),
        Bias = mean(-RESIDUAL),
        .groups = "drop"
      ) |>
      arrange(desc(Grade.Range)) |>
      rename("Grade Range" = Grade.Range) |>
      datatable(
        rownames = FALSE,
        options = list(
          dom = "t",
          paging = FALSE,
          ordering = FALSE
        )
      ) |>
      formatRound(
        columns = c("RMSE", "MAE", "Bias"),
        digits = 2
      ) |>
      formatStyle(
        columns = "Grade Range",
        color = styleEqual(
          c("Below 60", "60-69.99", "70-79.99",
            "80-89.99", "90-100"),
          c("#F87171", "#FACC15", "#BEF264",
            "#4ADE80", "#60A5FA")
        ),
        fontWeight = "bold"
      )
    
  })
  
  # plot observed vs predicted defense grades
  output$ed_observed_predicted <- renderPlotly({
    
    p <- ggplot(ed_exploration,
                aes(x = DEFENSE.GRADE,
                    y = PREDICTED.DEFENSE.GRADE,
                    text = paste0(
                      "Name: ", NAME,
                      "<br>Week: ", WEEK,
                      "<br>Observed Grade: ", round(DEFENSE.GRADE, 2),
                      "<br>Predicted Grade: ", round(PREDICTED.DEFENSE.GRADE, 2)
                    ))) +
      geom_point(alpha = 0.4) +
      geom_abline(intercept = 0, slope = 1,
                  color = "red", linetype = "dashed") +
      labs(
        title = "Observed vs. Predicted Defense Grades",
        x = "Observed Defense Grade",
        y = "Predicted Defense Grade"
      ) +
      theme_minimal()
    
    ggplotly(p, tooltip = "text")
    
  })
  
  # examine ed model performance across observed grade ranges
  output$ed_grade_performance <- renderDT({
    
    ed_exploration |>
      mutate(
        Grade.Range = cut(
          DEFENSE.GRADE,
          breaks = c(-Inf, 60, 70, 80, 90, Inf),
          labels = c("Below 60", "60-69.99", "70-79.99",
                     "80-89.99", "90-100"),
          right = FALSE
        )
      ) |>
      group_by(Grade.Range) |>
      summarise(
        Count = n(),
        RMSE = sqrt(mean(RESIDUAL^2)),
        MAE = mean(abs(RESIDUAL)),
        Bias = mean(-RESIDUAL),
        .groups = "drop"
      ) |>
      arrange(desc(Grade.Range)) |>
      rename("Grade Range" = Grade.Range) |>
      datatable(
        rownames = FALSE,
        options = list(
          dom = "t",
          paging = FALSE,
          ordering = FALSE
        )
      ) |>
      formatRound(
        columns = c("RMSE", "MAE", "Bias"),
        digits = 2
      ) |>
      formatStyle(
        columns = "Grade Range",
        color = styleEqual(
          c("Below 60", "60-69.99", "70-79.99",
            "80-89.99", "90-100"),
          c("#F87171", "#FACC15", "#BEF264",
            "#4ADE80", "#60A5FA")
        ),
        fontWeight = "bold"
      )
    
  })
  
  # display selected qb test set variables
  output$qb_exploration_table <- renderDT({
    
    req(input$qb_table_variables)
    
    qb_exploration |>
      select(all_of(input$qb_table_variables)) |>
      datatable(
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE
        )
      ) |>
      formatRound(
        columns = intersect(c("PREDICTED.OFFENSE.GRADE", "RESIDUAL"),
                            input$qb_table_variables),
        digits = 1
      )
    
  })
  
  
  # display selected ed test set variables
  output$ed_exploration_table <- renderDT({
    
    req(input$ed_table_variables)
    
    ed_exploration |>
      select(all_of(input$ed_table_variables)) |>
      datatable(
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE
        )
      ) |>
      formatRound(
        columns = intersect(c("PREDICTED.DEFENSE.GRADE", "RESIDUAL"),
                            input$ed_table_variables),
        digits = 1
      )
    
  })
  
  # calculate and display qb test rmse
  output$qb_rmse <- renderText({
    
    qb_exploration |>
      rmse(truth = OFFENSE.GRADE,
           estimate = PREDICTED.OFFENSE.GRADE) |>
      pull(.estimate) |>
      round(2)
    
  })
  
  
  # calculate and display qb test mae
  output$qb_mae <- renderText({
    
    qb_exploration |>
      mae(truth = OFFENSE.GRADE,
          estimate = PREDICTED.OFFENSE.GRADE) |>
      pull(.estimate) |>
      round(2)
    
  })
  
  
  # calculate and display ed test rmse
  output$ed_rmse <- renderText({
    
    ed_exploration |>
      rmse(truth = DEFENSE.GRADE,
           estimate = PREDICTED.DEFENSE.GRADE) |>
      pull(.estimate) |>
      round(2)
    
  })
  
  
  # calculate and display ed test mae
  output$ed_mae <- renderText({
    
    ed_exploration |>
      mae(truth = DEFENSE.GRADE,
          estimate = PREDICTED.DEFENSE.GRADE) |>
      pull(.estimate) |>
      round(2)
    
  })
  
  # display the qb download button after predictions are generated
  output$qb_download_button <- renderUI({
    
    req(qb_predictions())
    
    downloadButton(
      outputId = "download_qb_predictions",
      label = "Download Predictions (CSV)"
    )
    
  })
  
  # download the predicted offense grades as a csv
  output$download_qb_predictions <- downloadHandler(
    
    filename = function() {
      
      "qb_predictions.csv"
      
    },
    
    content = function(file) {
      
      qb_predictions() |>
        mutate(`Offense Grade` = round(`Offense Grade`, 2)) |>
        write.csv(file, row.names = FALSE)
      
    })
  
  # display the ed download button after predictions are generated
  output$ed_download_button <- renderUI({
    
    req(ed_predictions())
    
    downloadButton(
      outputId = "download_ed_predictions",
      label = "Download Predictions (CSV)"
    )
    
  })
  
  # download the predicted defense grades as a csv
  output$download_ed_predictions <- downloadHandler(
    
    filename = function() {
      
      "ed_predictions.csv"
      
    },
    
    content = function(file) {
      
      ed_predictions() |>
        mutate(`Defense Grade` = round(`Defense Grade`, 2)) |>
        write.csv(file, row.names = FALSE)
      
    })
  
  # calculate qb prediction accuracy within the selected margin
  output$qb_margin_accuracy <- renderText({
    
    accuracy <- mean(
      abs(qb_exploration$RESIDUAL) <= input$qb_margin,
      na.rm = TRUE
    ) * 100
    
    paste0(
      round(accuracy, 1),
      "% of predictions are within ",
      input$qb_margin,
      " grade points of the observed PFF grade."
    )
    
  })
  
  # calculate ed prediction accuracy within the selected margin
  output$ed_margin_accuracy <- renderText({
    
    accuracy <- mean(
      abs(ed_exploration$RESIDUAL) <= input$ed_margin,
      na.rm = TRUE
    ) * 100
    
    paste0(
      round(accuracy, 1),
      "% of predictions are within ",
      input$ed_margin,
      " grade points of the observed PFF grade."
    )
    
  })
  
}


# run the shiny app
shinyApp(ui = ui, server = server)