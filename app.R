
library(shiny)
library(ggplot2)
library(ggiraph)
library(dplyr)
library(glue)

# Load the dataset created in the Quarto report
paired_scored_prices <- readRDS(
  "data/sports/dashboard/paired_scored_prices.rds"
)

# Apply the same confidence-tier definitions as the report
dashboard_data <- paired_scored_prices |>
  mutate(
    confidence = case_when(
      abs(probability - 0.50) < 0.10 ~ "Competitive",
      abs(probability - 0.50) <= 0.25 ~ "Moderate",
      TRUE ~ "Uneven"
    ),
    confidence = factor(
      confidence,
      levels = c("Competitive", "Moderate", "Uneven")
    )
  )


# User interface
ui <- fluidPage(
  
  titlePanel("Interactive Sports Prediction Market Calibration"),
  
  sidebarLayout(
    
    sidebarPanel(
      width = 3,
      
      selectInput(
        inputId = "sport",
        label = "Select Sport",
        choices = c(
          "All",
          sort(unique(dashboard_data$sport))
        ),
        selected = "All"
      ),
      
      selectInput(
        inputId = "market_type",
        label = "Contract Type",
        choices = c(
          "Both",
          "Favorite",
          "Underdog"
        ),
        selected = "Both"
      ),
      
      selectInput(
        inputId = "confidence",
        label = "Confidence Tier",
        choices = c(
          "All",
          "Competitive",
          "Moderate",
          "Uneven"
        ),
        selected = "All"
      )
    ),
    
    mainPanel(
      
      girafeOutput(
        outputId = "calibration_plot",
        height = "585px",
        width = "100%"
      )
    )
  )
)


# Server
server <- function(input, output) {
  
  # Filter the original market-level dataset
  filtered_data <- reactive({
    
    data <- dashboard_data
    
    if (input$sport != "All") {
      data <- data |>
        filter(sport == input$sport)
    }
    
    if (input$market_type != "Both") {
      data <- data |>
        filter(market_type == input$market_type)
    }
    
    if (input$confidence != "All") {
      data <- data |>
        filter(confidence == input$confidence)
    }
    
    data
  })
  
  
  # Calculate calibration using the filtered data
  calibration_data <- reactive({
    
    filtered_data() |>
      mutate(
        probability_bin = cut(
          probability,
          breaks = seq(0, 1, by = 0.05),
          include.lowest = TRUE
        )
      ) |>
      group_by(
        market_type,
        probability_bin
      ) |>
      summarize(
        markets = n(),
        avg_probability = mean(probability),
        actual_win_rate = mean(outcome),
        calibration_gap = actual_win_rate - avg_probability,
        .groups = "drop"
      ) |>
      arrange(
        market_type,
        probability_bin
      )
  })
  
  
  # Interactive calibration plot
  output$calibration_plot <- renderGirafe({
    
    plot_data <- calibration_data()
    
    p <- ggplot(
      plot_data,
      aes(
        x = avg_probability,
        y = actual_win_rate,
        color = market_type,
        tooltip = glue(
          "Predicted Win Rate: {scales::percent(avg_probability, accuracy = 0.1)}
          Actual Win Rate: {scales::percent(actual_win_rate, accuracy = 0.1)}
          Calibration Gap: {scales::percent(calibration_gap, accuracy = 0.1)}
          Total Markets: {markets}"
        )
      )
    ) +
      
      # Perfect calibration reference line
      geom_abline(
        intercept = 0,
        slope = 1,
        linetype = "dashed",
        color = "gray50"
      ) +
      
      # Interactive points
      geom_point_interactive(
        size = 3
      ) +
      
      # Connect calibration points
      geom_line_interactive(
        aes(group = market_type),
        linewidth = 1
      ) +
      
      # Contract type colors
      scale_color_manual(
        values = c(
          "Favorite" = "#1F5B7C",
          "Underdog" = "#E15865"
        )
      ) +
      
      # Format axes as percentages
      scale_x_continuous(
        labels = scales::label_percent(),
        limits = c(0, 1),
        breaks = seq(0, 1, by = 0.1)
      ) +
      
      scale_y_continuous(
        labels = scales::label_percent(),
        limits = c(0, 1),
        breaks = seq(0, 1, by = 0.1)
      ) +
      
      labs(
        title = "Prediction Market Calibration",
        subtitle = "Predicted Win Probability vs. Actual Win Rate",
        x = "Average Predicted Probability",
        y = "Actual Win Rate",
        color = "Contract Type"
      ) +
      
      theme_minimal() +
      
      theme(
        plot.title = element_text(
          face = "bold",
          size = 16
        ),
        plot.subtitle = element_text(
          size = 11
        ),
        legend.position = "bottom"
      )
    
    
    girafe(
      ggobj = p,
      width_svg = 12,
      height_svg = 8,
      options = list(
        opts_hover(css = "stroke-width:3px;"),
        opts_tooltip(opacity = 0.95),
        opts_sizing(rescale = TRUE)
      )
    )
  })
}

# Run the application
shinyApp(
  ui = ui,
  server = server
)
