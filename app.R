# ================================
# LIBRARIES
# ================================

library(shiny)
library(palmerpenguins)
library(DT)
library(ggplot2)

data <- na.omit(penguins)

# ================================
# UI
# ================================

ui <- fluidPage(
  titlePanel("Penguins Dashboard - Reactive Shiny App"),

  sidebarLayout(
    sidebarPanel(
      # Filter species
      selectInput("species",
                  "Select Species:",
                  choices = c("All" = "All",
                              "Adelie" = "Adelie",
                              "Chinstrap" = "Chinstrap",
                              "Gentoo" = "Gentoo"),
                  selected = "All"),
      
      # Filter: island          
      selectInput(
        "island",
        "Select Island:",
        choices = c("All", as.character(unique(data$island))),
        selected = "All"
      ),

      # Filter: sex
      selectInput(
        "sex",
        "Select Sex:",
        choices = c("All", as.character(unique(data$sex))),
        selected = "All"
      ),

    # Slider: bill length
    sliderInput("bill_length",
                "Bill Length Range:",
                min = min(data$bill_length_mm),
                max = max(data$bill_length_mm),
                value = c (min(data$bill_length_mm),
                           max(data$bill_length_mm))),              
    

    # Dynamic X and Y for scatter
    selectInput(
      "xvar",
      "X-axis variable:",
      choices = c("bill_length_mm",
                  "bill_depth_mm",
                  "flipper_length_mm",
                  "body_mass_g"),
      selected = "bill_length_mm"
    ),

    selectInput(
      "yvar",
      "Y-axis variable:",
      choices = c("bill_length_mm",
                  "bill_depth_mm",
                  "flipper_length_mm",
                  "body_mass_g"),
      selected = "bill_depth_mm"
    )

  ),


    mainPanel(
      plotOutput("scatterPlot"),
      plotOutput("histPlot"),
      DTOutput("table")
    )
  )
)

# ================================
# SERVER
# ================================

server <- function(input, output) {

  # Reactive filtering
  filtered_data <- reactive({

    df <- data

    if(input$species != "All") {
      df <- df[df$species == input$species, ]
    }

    if(input$island != "All") {
      df <- df[df$island == input$island, ]
    }

    if(input$sex != "All") {
      df <- df[df$sex == input$sex, ]
    }

    df <- df[df$bill_length_mm >= input$bill_length[1] &
             df$bill_length_mm <= input$bill_length[2], ]
    
    return(df)
  })

  # Scatter plot
  output$scatterPlot <- renderPlot({
    ggplot(filtered_data(),
           aes(x = .data[[input$xvar]],
               y = .data[[input$yvar]],
               color = species)) + 
      geom_point(size = 3) + 
      theme_minimal()
  })

  # Histogram
  output$histPlot <- renderPlot({
    ggplot(filtered_data(),
          aes(x = body_mass_g,
              fill = species)) + 
      geom_histogram(bins = 20, alpha = 0.6) +
      theme_minimal()
  })

  # Table
  output$table <- renderDT({
    datatable(filtered_data())
  })

}

# ================================
# RUN APP
# ================================

shinyApp(ui = ui, server = server)