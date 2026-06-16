library(shiny)
library(ggplot2)

# Define UI
ui <- fluidPage(
  titlePanel("UI Class"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Choose CSV File", accept = ".csv"),
      selectInput("x_var", "Select X Variable", choices = NULL),
      selectInput("y_var", "Select Y Variable", choices = NULL),
      textInput("plot_title", "Enter Plot Title", value = "My Plot Title")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Data", tableOutput("data_table")),
        tabPanel("Plot", plotOutput("data_plot"))
      )
    )
  )
)

# Define server logic
server <- function(input, output, session) {
  
  # Reactive expression to read the uploaded file
  data_reactive <- reactive({
    req(input$file)
    read.csv(input$file$datapath)
  })
  
  # Update the dropdown menus for variables based on the uploaded data
  observe({
    data <- data_reactive()
    updateSelectInput(session, "x_var", choices = names(data))
    updateSelectInput(session, "y_var", choices = names(data))
  })
  
  # Display the uploaded data in the "Table" tab
  output$data_table <- renderTable({
    req(input$file)  # Make sure a file is uploaded
    data_reactive()  # Show the data
  })
  
  # Generate a plot based on the selected variables and title
  output$data_plot <- renderPlot({
    req(input$file, input$x_var, input$y_var, input$plot_title)
    
    data <- data_reactive()
    
    p <- ggplot(data, aes_string(x = input$x_var, y = input$y_var)) +
      geom_point() +
      labs(title = input$plot_title) +
      theme_minimal()
    ggsave("my_plot.png", plot = p, width = 10, height = 8, units = "in")
    print(p)
  })
}

# Run the application
shinyApp(ui = ui, server = server)
