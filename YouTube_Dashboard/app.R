# Week 3 Assignment 

library(shiny)
library(shinydashboard)
library(DT)
library(tidyverse)


YT_data <- read.csv("YouTube.csv")

# Clean data
YT_data$Youtuber <- iconv(
  YT_data$Youtuber,
  from = "UTF-8",
  to = "UTF-8",
  sub = ""
)

ui <- dashboardPage(
  dashboardHeader(
    title = "Global YouTube Statistics",
    titleWidth = 300
  ),
  dashboardSidebar(
    width = 300,
    h2("Input Filters"),
    selectizeInput(
      "Country", "Select the country of channel origin:",
      choices = c("All countries", sort(unique(YT_data$Country))),
      selected = "All countries",
      multiple = TRUE
    ),
    selectizeInput(
      "Category", "Select a category of the channel:",
      choices = c("All categories", sort(unique(YT_data$category))),
      selected = "All categories",
      multiple = TRUE
    ),
    sliderInput(
      "Year", "Channel creation year:",
      min = min(YT_data$created_year, na.rm = TRUE),
      max = max(YT_data$created_year, na.rm = TRUE),
      value = range(YT_data$created_year, na.rm = TRUE),
      sep = "",
      step = 1
    ),
    actionButton(
      "apply",
      "Apply filters",
      icon = icon("play")
    )
  ),
  dashboardBody(
    tabBox(
      width = 12,
      tabPanel(
        "Overview",
        h3("Overview and key summary"),
        fluidRow(
          valueBoxOutput("n_channels_box", width = 12)
        ),
        fluidRow(
          box(
            title = "Most popular channel:",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            uiOutput("top_channel_info")
          )
        ),
        fluidRow(
          box(
            title = "Top 5 YouTube channels",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("top_channel_plot", height = "300px")
          )
        )
      ),
      tabPanel(
        "Country/Category",
        box(
          title = "Top 5 category/country combinations",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          plotOutput("category_country_plot", height = "300px")
        )
      ),
      tabPanel(
        "Uploads",
        box(
          title = "Scatter Plot of Uploads vs Subscribers",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          plotOutput("upload_plot", height = "400px")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Filter dataset when button is clicked
  filtered_data <- eventReactive(input$apply, {
    req(input$Country, input$Category, input$Year)
    
    # Filter
    YT_data %>%
      filter(
        ("All countries" %in% input$Country) | (Country %in% input$Country),
        ("All categories" %in% input$Category) | (category %in% input$Category),
        between(created_year, input$Year[1], input$Year[2])
      )
  }, ignoreInit = TRUE)
  
  # Number of channels in the filtered dataset
  output$n_channels_box <- renderValueBox({
    data <- filtered_data()
    
    valueBox(
      value = nrow(data),
      subtitle = "Channels in the current selection",
      icon = icon("youtube")
    )
  })
  
  # Display the most popular channel
  output$top_channel_info <- renderUI({
    data <- filtered_data()
    
    # Handle empty selections:
    validate(
      need(nrow(data) > 0, "No channels found for your current filter selection. Try broadening your filters.")
    )
    
    valid_data <- data %>%
      filter(!is.na(rank), !is.na(subscribers)) %>%
      arrange(rank)
    
    validate(
      need(nrow(valid_data) > 0, "Channels match your filters, but lack ranking data.")
    )
    
    channel <- valid_data[1, ]
    
    wellPanel(
      h3(as.character(channel$Youtuber)),
      p(
        strong("Subscribers: "),
        format(
          channel$subscribers,
          big.mark = ",",
          scientific = FALSE
        )
      )
    )
  })
  
  # Top 5 channels by number of subscribers
  output$top_channel_plot <- renderPlot({
      
      valid_data <- filtered_data() %>%
        filter(!is.na(rank), !is.na(subscribers)) %>%
        arrange(rank) %>%
        slice_head(n = 5)
      
      validate(
        need(nrow(valid_data) > 0, "No channels found for your selection.")
      )
      
      ggplot(
        valid_data,
        aes(x = reorder(Youtuber, subscribers), y = subscribers)
      ) +
        geom_col(fill = "blue") +
        coord_flip() +
        scale_y_continuous(
          labels = scales::label_comma()
        ) +
        labs(
          x = "YouTube channel",
          y = "Number of subscribers",
          title = "Top 5 channels by number of subscribers"
        ) +
        theme_minimal()
    })
  
  # Top 5 category and country combinations by uploads
  output$category_country_plot <- renderPlot({
    
    category_country <- filtered_data() %>%
      filter(
        !is.na(category),
        !is.na(Country),
        !is.na(uploads)
      ) %>%
      group_by(category, Country) %>%
      summarise(
        total_uploads = sum(uploads),
        .groups = "drop"
      ) %>%
      arrange(desc(total_uploads)) %>%
      slice_head(n = 5) %>%
      mutate(
        combination = paste(category, Country, sep = " — ")
      )
    
    validate(
      need(
        nrow(category_country) > 0,
        "No upload data available for your selection."
      )
    )
    
    ggplot(
      category_country,
      aes(
        x = reorder(combination, total_uploads),
        y = total_uploads,
        fill = category
      )
    ) +
      geom_col() +
      coord_flip() +
      scale_y_continuous(
        labels = scales::label_comma()
      ) +
      labs(
        x = NULL,
        y = "Total number of video uploads",
        fill = "Category"
      ) +
      theme_minimal()
    
  })
  
  
  # Scatter Plot of Uploads vs Subscribers
  output$upload_plot <- renderPlot({
    
    valid_data <- filtered_data() %>%
      filter(
        !is.na(uploads),
        !is.na(subscribers),
        uploads > 0,
        subscribers > 0,
        !is.na(category)
      )
    
    validate(
      need(
        nrow(valid_data) > 0,
        "No valid upload and subscriber data available for your selection."
      )
    )
    
    ggplot(
      valid_data,
      aes(
        x = uploads,
        y = subscribers,
        colour = category
      )
    ) +
      geom_point(
        alpha = 0.5,
        size = 2.5
      ) +
      scale_x_log10(
        labels = scales::label_comma()
      ) +
      scale_y_log10(
        labels = scales::label_comma()
      ) +
      labs(
        x = "Number of video uploads (log scale)",
        y = "Number of subscribers (log scale)",
        colour = "Category"
      ) +
      theme_minimal()
    
  })
  
}

shinyApp(ui, server)
