library(shiny)
library(tidyverse)

#load data
rent = read_csv("data/rent.csv")
#view(rent)

# Define UI for application that draws a histogram
ui <- navbarPage(
  title = 'Bay Area Rent',
  tabPanel(
    title = 'Graph',
    titlePanel(title = 'Bay Area Craigslist Rent from 2000 to 2018'),
    sidebarLayout(
      sidebarPanel(
        selectizeInput(inputId = 'city', label = 'City:',
                       choices = unique(rent$city), multiple = TRUE,
                       selected = 'san francisco'),
        sliderInput(inputId = 'sqft', label = "Square Feet:",
                    min = 0, max = 3800, value = c(0, 3800),
                    round = TRUE),
        selectizeInput(inputId = 'beds', label = 'Bedrooms:',
                   choices = 1:8, multiple = TRUE,
                   selected = 1)
        # uiOutput('selectBeds')
      ),
      mainPanel(plotOutput("plot"))
    )
    ),
  tabPanel(title = 'Table', dataTableOutput('table')),
  tabPanel(title = 'About', includeMarkdown('about.Rmd'))
)

# small = 1:3
# med = 4:5
# big = 6:8

# Define server logic required to draw a graph
server <- function(input, output) {
  
  rent_sqft = reactive({
    rent %>%
      filter(sqft >= input$sqft[1] & sqft <= input$sqft[2]) %>%
      arrange(sqft) %>%
      filter(city == input$city) %>%
      filter(beds == input$beds)
  })
  
  # make number of beds dependent on sqft
  # output$selectBeds = renderUI({
  #   if(input$sqft <= 100) {
  #     selectizeInput(inputID = 'beds', label = 'Bedrooms:',
  #                    choices = small, multiple = TRUE, selected = 1)
  #   } else if (input$sqft <= 300){
  #     selectizeInput(inputID = 'beds', label = 'Bedrooms:',
  #                    choices = med, multiple = TRUE, selected = 4)
  #   } else {
  #     selectizeInput(inputID = 'beds', label = 'Bedrooms:',
  #                    choices = large, multiple = TRUE, selected = 6)
  #   }
  # })
  

  output$plot <- renderPlot({
    rent %>%

      filter(city == input$city) %>%
      filter(sqft >= input$sqft[1] & sqft <= input$sqft[2]) %>%
      filter(beds == input$beds) %>%
      # below is for all graphs, regardless of filters
      group_by(year) %>%
      summarise(avgPrice = mean(price)) %>%
      ggplot() +
      aes(x = year, y = avgPrice) +
      labs(x = 'Year', y = 'Average Price ($)') +
      theme(
        axis.title.x = element_text(color = 'black', size = 20, face = 'bold'),
        axis.title.y = element_text(color = 'black', size = 20, face = 'bold')
      ) +
      geom_line()
  })
  
  output$table = renderDataTable({
    rent_sqft() %>%
      calc_average()
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
