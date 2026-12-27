library(dplyr)
library(ggplot2)
library(shiny)
library(bslib)
library(hrbrthemes)
library(ggiraph)

# Initial Quantitative and Temporal Data Distribution Profiling -------------

### Create a Shiny app to visualize distributions (including Shapiro test results) 
### of quantitative and temporal attributes
shiny_dist_quant <- function(df) {
  # Selects only quantitative or temporal variables
  quant_df <- df |>
    select(where(~(!is.character(.x) & !is.factor(.x))))
  
  quant_vars <- names(quant_df)
  
  ui <- page_sidebar(
    title = "Quantitative and Temporal Data Distribution Profiling",
    sidebar = sidebar(
      selectInput(
        "var",
        label = "Choose a variable",
        choices = quant_vars
      ),
      radioButtons(
        "type",
        label = "Pick a visualization",
        choices = c(Histogram = "hist", Bar = "bar"),
        selected = "hist"
      ),
      # Shows input for bin width only if histogram is selected
      conditionalPanel(
        condition = "input.type == 'hist'",
        numericInput(
          "binWidth",
          label = "Enter bin width",
          value = 5,
          min = 0
        )
      ),
      htmlOutput("shapiro")
    ),
    girafeOutput("distribution")
  )
  
  server <- function(input, output) {
    
    # Re-calculates when there is a change in variable
    output$shapiro <- renderUI({
      test <- shapiro.test(as.numeric(quant_df[[input$var]]))
      HTML(paste0(
        "<div><u><b>Shapiro Test</b></u><br><b>W</b> = ", 
        round(test$statistic, 3), 
        "<br><b>p-value</b> = ", 
        format.pval(test$p.value, digits = 3, eps = 0.001), "</div>"
      ))
    })
    
    # Re-plots when there is a change in variable, plot type, or bin width
    output$distribution <- renderGirafe({
      var_name <- input$var
      bin_width <- input$binWidth
      
      plot_type <- if(input$type == "hist") {
        geom_histogram_interactive(
          aes(x = .data[[var_name]],
              data_id = after_stat(x),
              tooltip = paste0(
                "Range: (", round(after_stat(xmin), 2), ", ", round(after_stat(xmax), 2), "]\n",
                "Count: ", after_stat(count)
              )),
          binwidth = bin_width, 
          fill = "#2C7FB8", 
          color = "black")
      } else {
        geom_bar_interactive(
          aes(x = .data[[var_name]],
              data_id = after_stat(x),
              tooltip = paste0(
                x, "\n",
                "Count: ", after_stat(count)
              )),
          fill = "#2C7FB8"
        )
      }
      
      plot <- quant_df |>
        filter(!is.na(.data[[var_name]])) |>
        ggplot() +
        plot_type +
        theme_ipsum(axis_title_just = "m",
                    axis_title_size = 13,
                    base_family = "Arial") +
        labs(x = var_name,
             subtitle = "Hover over a bar to show tooltip")
      
      girafe(ggobj = plot,
             width_svg = 8,
             options = list(
               opts_sizing(rescale = TRUE),
               opts_toolbar(saveaspng = FALSE,
                            hidden = c("lasso_select", "lasso_deselect"))
             ))
    })
  }
  
  # devmode()
  shinyApp(ui, server)
}
