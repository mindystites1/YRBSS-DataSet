library(shiny)
library(ggplot2)
library(dplyr)
library(haven)

# Load cleaned data
yrbs <- readRDS("yrbs_clean.rds")

# Make sure key variables are factors
yrbs <- yrbs %>%
  mutate(
    MentalHealth = as_factor(MentalHealth),
    Sex          = as_factor(Sex),
    Grade        = as_factor(Grade),
    Race         = as_factor(Race),
    SchoolSafety = as_factor(SchoolSafety),
    Threatened   = as_factor(Threatened),
    Violence     = as_factor(Violence),
    SocialMedia  = as_factor(SocialMedia)
  )

ui <- fluidPage(
  titlePanel("Contributors to Poor Mental Health in Adolescents (YRBSS)"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("Select a predictor to explore its relationship with mental health."),
      
      selectInput(
        inputId = "predictor",
        label   = "Choose a predictor:",
        choices = c(
          "Sex"                  = "Sex",
          "Grade"                = "Grade",
          "Race/Ethnicity"       = "Race",
          "Perceived School Safety" = "SchoolSafety",
          "Threatened at School" = "Threatened",
          "Violence Exposure"    = "Violence",
          "Social Media Use"     = "SocialMedia"
        )
      ),
      
      radioButtons(
        inputId = "scale_type",
        label   = "Y-axis scale:",
        choices = c("Proportion" = "prop",
                    "Counts"     = "count"),
        selected = "prop"
      )
    ),
    
    mainPanel(
      plotOutput("mhPlot"),
      br(),
      tableOutput("mhTable")
    )
  )
)

server <- function(input, output) {
  
  # Reactive summary table for the selected predictor
  summary_data <- reactive({
    yrbs %>%
      filter(!is.na(MentalHealth), !is.na(.data[[input$predictor]])) %>%
      count(.data[[input$predictor]], MentalHealth) %>%
      group_by(.data[[input$predictor]]) %>%
      mutate(
        proportion = n / sum(n)
      )
  })
  
  # Plot
  output$mhPlot <- renderPlot({
    data <- summary_data()
    
    if (input$scale_type == "prop") {
      ggplot(data, aes(x = .data[[input$predictor]], y = proportion,
                       fill = MentalHealth)) +
        geom_col(position = "stack") +
        labs(
          title = paste("Mental Health by", input$predictor),
          x     = input$predictor,
          y     = "Proportion of Students"
        ) +
        scale_y_continuous(labels = scales::percent_format())
      
    } else {
      ggplot(data, aes(x = .data[[input$predictor]], y = n,
                       fill = MentalHealth)) +
        geom_col(position = "stack") +
        labs(
          title = paste("Mental Health by", input$predictor),
          x     = input$predictor,
          y     = "Number of Students"
        )
    }
  })
  
  # Table underneath the plot
  output$mhTable <- renderTable({
    data <- summary_data()
    
    data %>%
      mutate(
        proportion = round(proportion * 100, 1)
      ) %>%
      rename(
        Predictor_Level = 1,
        Mental_Health   = MentalHealth,
        Count           = n,
        Percent         = proportion
      )
  })
}

shinyApp(ui = ui, server = server)
