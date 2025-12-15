library(shiny)
library(tidyverse)

film_data = read_csv("data/pixar_films.csv")
public_response_data = read_csv("data/public_response.csv")

pixar_data = film_data %>%
  left_join(public_response_data, by = "film") %>%
  filter(number <= 23) 

pixar_long_data <- pixar_data %>%
  pivot_longer(
    cols = c(rotten_tomatoes, metacritic, critics_choice),
    names_to = "website",
    values_to = "score"
  )

ui <- fluidPage(
  tabsetPanel(
    tabPanel(
      title = "Ratings",
      titlePanel("Pixar Film Ratings"),
      sidebarLayout(
        sidebarPanel(
          selectInput(inputId = "selected_film",
                      label = "Pixar Film",
                      choices = pixar_data$film, 
                      selected = "Toy Story"),
          dateRangeInput(inputId = "date_range", 
                         label = "Date",
                         start = "1995-11-22",
                         end = "2020-12-25",
                         min = "1995-11-22",
                         max = "2020-12-25"),
          checkboxInput(inputId = "pg",
                        label = "Include PG-Rated Films",
                        value = TRUE)
        ),
        mainPanel(
          plotOutput("ratings_plot")
        )
      )
    ),
    tabPanel(title = "Table (All Films)", dataTableOutput("all_films")),
    tabPanel(title = "Table (Selected Film)", dataTableOutput("film_table")),
    tabPanel(title = "About", includeMarkdown("about.Rmd"))
  )
)

server <- function(input, output) {
  
  input_pixar_long_data = reactive({
    pixar_long_data %>%
      filter(film == input$selected_film)
  })
  
  table_data_specific_film = reactive({
    pixar_data %>%
      filter(film == input$selected_film)
  })
  
  observeEvent(
    eventExpr = list(input$date_range, input$pg),
    handlerExpr = {
      film_range = filter_pixar_films(
        data = pixar_data,
        date_range = input$date_range,
        pg = input$pg
      )
      film_range = film_range %>%
        pull(film)
      updateSelectInput(inputId = "selected_film",
                        choices = film_range,
                        selected = film_range[1])
    }
  )
  
  output$ratings_plot <- renderPlot({
    bar_colors = c("lightcoral", "grey", "yellow")
    ggplot(data = input_pixar_long_data(), aes(x = website, y = score)) + 
      geom_col(fill = bar_colors, color = "black", width = 0.5) + 
      labs(
        title = input$selected_film,
        x = "Website",
        y = "Score"
      ) + 
      theme(
        plot.title = element_text(
          hjust = 0.5,
          size = 35,
          face = "bold"
        ),
        axis.title.x = element_text(
          size = 25
        ),
        axis.title.y = element_text(
          size = 25
        ),
        axis.text.x = element_text(
          size = 16
        ),
        axis.text.y = element_text(
          size = 16
        )
      )
  })
  
  output$all_films = renderDataTable({
    pixar_data
  })
  
  output$film_table = renderDataTable({
    table_data_specific_film()
  })
  
}

shinyApp(ui = ui, server = server)
