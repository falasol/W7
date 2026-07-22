# ============================================================
# H&M Customer Segment Explorer
# Data source: customers.csv only
# ============================================================

library(shiny)
library(tidyverse)
library(plotly)
library(bslib)
library(scales)

# ------------------------------------------------------------
# Import and prepare data
# ------------------------------------------------------------

customers <- read_csv(
  "data/customers.csv",
  show_col_types = FALSE
) |>
  mutate(
    age = as.numeric(age),
    
    club_member_status = case_when(
      is.na(club_member_status) |
        str_trim(club_member_status) == "" ~
        "Not recorded",
      
      TRUE ~ str_to_title(
        str_trim(club_member_status)
      )
    ),
    
    fashion_news_frequency = case_when(
      is.na(fashion_news_frequency) |
        str_trim(fashion_news_frequency) == "" ~
        "Not recorded",
      
      str_to_upper(
        str_trim(fashion_news_frequency)
      ) == "REGULARLY" ~
        "Regularly",
      
      str_to_upper(
        str_trim(fashion_news_frequency)
      ) == "MONTHLY" ~
        "Monthly",
      
      str_to_upper(
        str_trim(fashion_news_frequency)
      ) == "NONE" ~
        "None",
      
      TRUE ~ str_to_title(
        str_trim(fashion_news_frequency)
      )
    ),
    
    fn_status = case_when(
      FN == 1 ~ "Enrolled",
      is.na(FN) ~ "Not recorded",
      TRUE ~ "Not enrolled"
    )
  )

minimum_age <- floor(
  min(
    customers$age,
    na.rm = TRUE
  )
)

maximum_age <- ceiling(
  max(
    customers$age,
    na.rm = TRUE
  )
)

membership_choices <- sort(
  unique(customers$club_member_status)
)

news_choices <- sort(
  unique(customers$fashion_news_frequency)
)

# ------------------------------------------------------------
# KPI card helper
# ------------------------------------------------------------

kpi_card <- function(title, output_id) {
  div(
    class = "kpi-card",
    
    div(
      class = "kpi-title",
      title
    ),
    
    div(
      class = "kpi-value",
      textOutput(output_id)
    )
  )
}

# ------------------------------------------------------------
# User interface
# ------------------------------------------------------------

ui <- fluidPage(
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly"
  ),
  
  tags$head(
    tags$style(
      HTML(
        "
        body {
          background-color: #f4f6f8;
        }

        .app-title {
          font-weight: 700;
          margin-bottom: 4px;
        }

        .app-subtitle {
          color: #5f6b76;
          margin-bottom: 18px;
        }

        .sidebar-box,
        .kpi-card,
        .content-box {
          background-color: white;
          border: 1px solid #dfe3e8;
          border-radius: 8px;
        }

        .sidebar-box {
          padding: 18px;
        }

        .kpi-card {
          min-height: 110px;
          padding: 18px;
          margin-bottom: 15px;
        }

        .kpi-title {
          color: #5f6b76;
          font-size: 14px;
          font-weight: 600;
          margin-bottom: 10px;
        }

        .kpi-value {
          color: #2c3e50;
          font-size: 27px;
          font-weight: 700;
        }

        .content-box {
          padding: 20px;
          margin-bottom: 20px;
        }

        .control-label {
          font-weight: 600;
        }

        .shiny-input-container {
          width: 100%;
        }
        "
      )
    )
  ),
  
  div(
    class = "container-fluid",
    
    h2(
      class = "app-title",
      "H&M Customer Segment Explorer"
    ),
    
    p(
      class = "app-subtitle",
      paste(
        "Explore the relationship between club membership",
        "and fashion-news preferences."
      )
    ),
    
    sidebarLayout(
      sidebarPanel(
        width = 3,
        class = "sidebar-box",
        
        h4("Filter Customers"),
        
        sliderInput(
          inputId = "age_range",
          label = "Customer age range:",
          min = minimum_age,
          max = maximum_age,
          value = c(
            minimum_age,
            maximum_age
          ),
          step = 1,
          sep = ""
        ),
        
        selectInput(
          inputId = "membership_filter",
          label = "Club membership status:",
          choices = membership_choices,
          selected = membership_choices,
          multiple = TRUE
        ),
        
        selectInput(
          inputId = "news_filter",
          label = "Fashion-news frequency:",
          choices = news_choices,
          selected = news_choices,
          multiple = TRUE
        )
      ),
      
      mainPanel(
        width = 9,
        
        fluidRow(
          column(
            width = 3,
            
            kpi_card(
              "Filtered Customers",
              "filtered_customers"
            )
          ),
          
          column(
            width = 3,
            
            kpi_card(
              "Median Age",
              "median_age"
            )
          ),
          
          column(
            width = 3,
            
            kpi_card(
              "Active Club Members",
              "active_member_rate"
            )
          ),
          
          column(
            width = 3,
            
            kpi_card(
              "Recorded FN Enrollment",
              "fn_rate"
            )
          )
        ),
        
        div(
          class = "content-box",
          
          h4(
            paste(
              "Club Membership Status by",
              "Fashion-News Frequency"
            )
          ),
          
          p(
            paste(
              "The heat map shows the distribution of",
              "fashion-news preferences within each membership group.",
              "Hover over a square to view the customer count",
              "and percentage."
            )
          ),
          
          plotlyOutput(
            outputId = "relationship_plot",
            height = "560px"
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  filtered_customers <- reactive({
    req(
      input$age_range,
      input$membership_filter,
      input$news_filter
    )
    
    validate(
      need(
        length(input$membership_filter) > 0,
        "Select at least one membership status."
      ),
      
      need(
        length(input$news_filter) > 0,
        "Select at least one fashion-news category."
      )
    )
    
    filtered_data <- customers |>
      filter(
        !is.na(age),
        age >= input$age_range[1],
        age <= input$age_range[2],
        club_member_status %in%
          input$membership_filter,
        fashion_news_frequency %in%
          input$news_filter
      )
    
    validate(
      need(
        nrow(filtered_data) > 0,
        "No customers match the selected filters."
      )
    )
    
    filtered_data
  })
  
  # ----------------------------------------------------------
  # KPI values
  # ----------------------------------------------------------
  
  output$filtered_customers <- renderText({
    comma(
      nrow(filtered_customers()),
      accuracy = 1
    )
  })
  
  output$median_age <- renderText({
    round(
      median(
        filtered_customers()$age,
        na.rm = TRUE
      ),
      1
    )
  })
  
  output$active_member_rate <- renderText({
    data <- filtered_customers()
    
    percent(
      mean(
        data$club_member_status == "Active",
        na.rm = TRUE
      ),
      accuracy = 0.1
    )
  })
  
  output$fn_rate <- renderText({
    data <- filtered_customers()
    
    percent(
      mean(
        data$fn_status == "Enrolled",
        na.rm = TRUE
      ),
      accuracy = 0.1
    )
  })
  
  # ----------------------------------------------------------
  # Segment relationship data
  # ----------------------------------------------------------
  
  relationship_data <- reactive({
    filtered_customers() |>
      count(
        club_member_status,
        fashion_news_frequency,
        name = "customers"
      ) |>
      group_by(
        club_member_status
      ) |>
      mutate(
        percentage = customers / sum(customers)
      ) |>
      ungroup()
  })
  
  # ----------------------------------------------------------
  # Interactive heat map
  # ----------------------------------------------------------
  
  output$relationship_plot <- renderPlotly({
    data <- relationship_data() |>
      mutate(
        hover_text = paste0(
          "Membership Status: ",
          club_member_status,
          "<br>Fashion-News Frequency: ",
          fashion_news_frequency,
          "<br>Customers: ",
          comma(customers),
          "<br>Within-Membership Percentage: ",
          percent(
            percentage,
            accuracy = 0.1
          )
        )
      )
    
    plot <- ggplot(
      data,
      aes(
        x = fashion_news_frequency,
        y = club_member_status,
        fill = percentage,
        text = hover_text
      )
    ) +
      geom_tile() +
      geom_text(
        aes(
          label = percent(
            percentage,
            accuracy = 0.1
          )
        ),
        size = 4
      ) +
      scale_fill_continuous(
        labels = label_percent()
      ) +
      labs(
        x = "Fashion-News Frequency",
        y = "Club Membership Status",
        fill = "Percentage"
      ) +
      theme_minimal(
        base_size = 13
      ) +
      theme(
        axis.text.x = element_text(
          angle = 30,
          hjust = 1
        ),
        panel.grid = element_blank()
      )
    
    ggplotly(
      plot,
      tooltip = "text"
    )
  })
}

# ------------------------------------------------------------
# Run application
# ------------------------------------------------------------

shinyApp(
  ui = ui,
  server = server
)