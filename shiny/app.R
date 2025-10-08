library(shiny)
library(ggplot2)
library(gridExtra)

ui <- fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "cosmo"),
  
  titlePanel("Understanding the Impact of Bandwidth on Bias and Variance in Kernel Density Estimation"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      h5("Smoothing Parameter"),
      
      sliderInput("bandwidth", 
                  "Bandwidth (h):",
                  min = 0.05, max = 2, value = 0.3, step = 0.05,
                  animate = animationOptions(interval = 800, loop = TRUE)),
      hr(),
      h5("Simulation Parameters"),
      sliderInput("n_sample",
                  "Sample Size (n):",
                  min = 50, max = 500, value = 150, step = 50),
      
      sliderInput("n_simulations",
                  "Number of Simulations:",
                  min = 10, max = 100, value = 30, step = 10),
      
      selectInput("distribution",
                  "True Distribution:",
                  choices = c("Standard Normal" = "normal",
                              "Gaussian Mixture (Bimodal)" = "mixture",
                              "Uniform" = "uniform"),
                  selected = "mixture"),
      hr(),
      
      actionButton("simulate", "Run New Simulation", 
                   class = "btn-primary w-100 mt-3")
    ),
    
    mainPanel(
      width = 9,
      
      tabsetPanel(
        tabPanel("How to Use This App",
                 br(),
                 div(style = "padding: 20px; max-width: 900px;",
                     h3("Getting Started"),
                     
                     h4("Purpose of This Application"),
                     p("This interactive tool demonstrates the fundamental tradeoff between bias and variance 
                       in kernel density estimation. By adjusting the bandwidth parameter, you can observe 
                       how it affects the quality and stability of density estimates."),
                     
                     h4("Step-by-Step Guide"),
                     tags$ol(
                       tags$li(strong("Select a true distribution:"), " Choose from Normal, Gaussian Mixture (bimodal), or Uniform. 
                               This is the 'ground truth' we're trying to estimate."),
                       tags$li(strong("Set the sample size (n):"), " Determines how many data points are drawn from the true distribution. 
                               Larger samples generally lead to better estimates."),
                       tags$li(strong("Set the number of simulations:"), " Controls how many independent samples are generated 
                               to assess the variability (variance) of the estimator."),
                       tags$li(strong("Adjust the bandwidth (h):"), " This is the key parameter. Start with a small value (e.g., 0.1) 
                               and gradually increase it to see how the estimates change."),
                       tags$li(strong("Click 'Run New Simulation':"), " Generates new random samples and updates all visualizations.")
                     ),
                     h4("Experiment Ideas"),
                     tags$ul(
                       tags$li("Try h = 0.1 (very small): Notice high variance (wide gray area) but low bias (dashed line close to red)"),
                       tags$li("Try h = 1.5 (very large): Notice low variance (narrow gray area) but high bias (dashed line far from red)"),
                       tags$li("Compare sample sizes: Larger n reduces variance for the same h"),
                       tags$li("Switch distributions: The bimodal mixture is harder to estimate than the normal distribution")
                     )
                 )
        ),
        
        tabPanel("Main Visualization",
                 br(),
                 div(style = "background-color: #e7f3ff; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                     strong("Legend:"),
                     tags$ul(style = "margin-bottom: 5px;",
                             tags$li(span(style = "color: red; font-weight: bold;", "Red solid line"), " = True density (target)"),
                             tags$li(span(style = "color: darkblue; font-weight: bold;", "Dark blue solid line"), " = Single estimate (one sample)"),
                             tags$li(span(style = "color: steelblue; font-weight: bold;", "Light blue lines"), " = All other estimates (variability)"),
                             tags$li(span(style = "color: blue; font-weight: bold;", "Blue dashed line"), " = Mean estimate (average across simulations)"),
                             tags$li(span(style = "color: gray; font-weight: bold;", "Gray shaded area"), " = ±2 SD (variance envelope)")
                     )
                 ),
                 plotOutput("main_plot", height = "600px")
        ),
        
        tabPanel("Bias-Variance Tradeoff",
                 br(),
                 div(style = "background-color: #fff3cd; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                     p(strong("How to read this graph:"), " Each curve shows how an error component changes with bandwidth h. 
                       The black dashed line marks the optimal bandwidth that minimizes total error (MSE).")
                 ),
                 plotOutput("bandwidth_evolution", height = "600px")
        ),
        
        tabPanel("Theory",
                 br(),
                     h4("Definition of Bandwidth"),
                     hr(),
                     p("The bandwidth parameter (h) controls the smoothness of the kernel density estimator. 
                       It determines the width of the kernel function used to estimate the probability density function from sample data."),
                     
                     h4("Effect on Bias"),
                     hr(),
                     p("The bias measures the systematic error of the estimator:"),
                     tags$ul(
                       tags$li(strong("Small bandwidth:"), " The estimator closely follows the data points, 
                               resulting in low bias but capturing noise from the sample."),
                       tags$li(strong("Large bandwidth:"), " The estimator is over-smoothed, 
                               resulting in high bias as important features are missed.")
                     ),
                     
                     h4("Effect on Variance"),
                     hr(),
                     p("The variance measures the variability of the estimator across different samples:"),
                     tags$ul(
                       tags$li(strong("Small bandwidth:"), " The estimator is highly sensitive to individual sample points, 
                               resulting in high variance across different samples."),
                       tags$li(strong("Large bandwidth:"), " The estimator is stable and consistent across samples, 
                               resulting in low variance.")
                     ),
                     
                     h4("The Tradeoff"),
                     hr(),
                     p("The mean squared error (MSE) decomposes into:"),
                     p(strong("MSE(h) = Bias²(h) + Variance(h)")),
                     p("The optimal bandwidth h* minimizes this sum. Selecting h requires balancing:"),
                     tags$ul(
                       tags$li("Too small h → overfitting (high variance dominates)"),
                       tags$li("Too large h → underfitting (high bias dominates)"),
                       tags$li("Optimal h → achieves the best tradeoff")
                     )
                 )
        )
      )
    )
  )


server <- function(input, output, session) {
  
  # Generate true density
  true_density <- function(x, dist_type) {
    if (dist_type == "normal") {
      return(dnorm(x, mean = 0, sd = 1))
    } else if (dist_type == "mixture") {
      return(0.5 * dnorm(x, mean = -2, sd = 0.5) + 0.5 * dnorm(x, mean = 2, sd = 0.8))
    } else if (dist_type == "uniform") {
      return(dunif(x, min = -3, max = 3))
    }
  }
  
  # Generate sample data
  generate_data <- function(n, dist_type) {
    if (dist_type == "normal") {
      return(rnorm(n, mean = 0, sd = 1))
    } else if (dist_type == "mixture") {
      component <- rbinom(n, 1, 0.5)
      return(ifelse(component == 0, 
                    rnorm(n, mean = -2, sd = 0.5),
                    rnorm(n, mean = 2, sd = 0.8)))
    } else if (dist_type == "uniform") {
      return(runif(n, min = -3, max = 3))
    }
  }
  
  # Reactive simulated data
  simulated_data <- eventReactive(input$simulate, {
    set.seed(NULL)
    replicate(input$n_simulations, 
              generate_data(input$n_sample, input$distribution),
              simplify = FALSE)
  }, ignoreNULL = FALSE)
  
  output$main_plot <- renderPlot({
    data_list <- simulated_data()
    h <- input$bandwidth
    dist_type <- input$distribution
    
    # Evaluation grid
    x_grid <- seq(-5, 5, length.out = 512)
    
    # True density
    true_dens <- true_density(x_grid, dist_type)
    
    # Estimate densities for all simulations
    all_densities <- lapply(data_list, function(data) {
      dens <- density(data, bw = h, from = -5, to = 5, n = 512)
      data.frame(x = dens$x, y = dens$y)
    })
    
    # Single estimate (first simulation)
    single_data <- data_list[[1]]
    single_dens <- density(single_data, bw = h, from = -5, to = 5, n = 512)
    
    # Mean of all estimates
    mean_dens <- Reduce(`+`, lapply(all_densities, `[[`, "y")) / length(all_densities)
    
    # Standard deviation (variance)
    dens_matrix <- do.call(cbind, lapply(all_densities, `[[`, "y"))
    sd_dens <- apply(dens_matrix, 1, sd)
    
    # Main plot
    p1 <- ggplot() +
      # Variance band (±2 SD)
      geom_ribbon(aes(x = x_grid, ymin = pmax(0, mean_dens - 2*sd_dens), 
                      ymax = mean_dens + 2*sd_dens),
                  fill = "gray70", alpha = 0.4) +
      # All estimates with transparency (except first)
      lapply(all_densities[-1], function(df) {
        geom_line(data = df, aes(x = x, y = y), 
                  color = "steelblue", alpha = 0.2, linewidth = 0.4)
      }) +
      # Mean estimate (dashed blue)
      geom_line(aes(x = x_grid, y = mean_dens), 
                color = "blue", linewidth = 1.3, linetype = "dashed") +
      # True density (red)
      geom_line(aes(x = x_grid, y = true_dens), 
                color = "red", linewidth = 1.5) +
      # Single estimate (dark blue solid)
      geom_line(data = data.frame(x = single_dens$x, y = single_dens$y),
                aes(x = x, y = y), color = "darkblue", linewidth = 1.1) +
      # Rug plot
      geom_rug(data = data.frame(x = single_data), 
               aes(x = x), alpha = 0.5, color = "darkblue", length = unit(0.03, "npc")) +
      labs(title = sprintf("Kernel Density Estimates: h = %.2f, n = %d, %d simulations", 
                           h, input$n_sample, input$n_simulations),
           subtitle = "Compare the dashed blue line (mean estimate) to the red line (truth) to assess BIAS.\nObserve the width of the gray area to assess VARIANCE.",
           x = "x", y = "Density") +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", size = 15),
            plot.subtitle = element_text(size = 10, color = "gray30", lineheight = 1.3),
            panel.grid.minor = element_blank())
    
    # Calculate bias and variance
    bias_squared <- mean((mean_dens - true_dens)^2)
    variance <- mean(sd_dens^2)
    mse <- bias_squared + variance
    
    # Metrics plot
    metrics_df <- data.frame(
      Metric = factor(c("Bias²", "Variance", "MSE"), 
                      levels = c("Bias²", "Variance", "MSE")),
      Value = c(bias_squared, variance, mse),
      Color = c("#e74c3c", "#3498db", "#9b59b6")
    )
    
    p2 <- ggplot(metrics_df, aes(x = Metric, y = Value, fill = Color)) +
      geom_col(width = 0.6, alpha = 0.8) +
      geom_text(aes(label = sprintf("%.5f", Value)), 
                vjust = -0.5, size = 4.5, fontface = "bold") +
      scale_fill_identity() +
      labs(title = "Error Decomposition: MSE = Bias² + Variance",
           subtitle = "Bias² = squared distance between mean estimate and truth | Variance = variability across samples",
           y = "Value") +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", size = 13),
            plot.subtitle = element_text(size = 9, color = "gray30"),
            axis.text.x = element_text(size = 12, face = "bold"),
            panel.grid.major.x = element_blank(),
            panel.grid.minor = element_blank())
    
    grid.arrange(p1, p2, heights = c(3, 1))
  })
  
  output$bandwidth_evolution <- renderPlot({
    data_list <- simulated_data()
    dist_type <- input$distribution
    
    # Test different bandwidth values
    h_values <- seq(0.05, 2, length.out = 40)
    x_grid <- seq(-5, 5, length.out = 512)
    true_dens <- true_density(x_grid, dist_type)
    
    results <- lapply(h_values, function(h) {
      # Estimate on all simulations
      all_densities <- lapply(data_list, function(data) {
        dens <- density(data, bw = h, from = -5, to = 5, n = 512)
        dens$y
      })
      
      dens_matrix <- do.call(cbind, all_densities)
      mean_dens <- rowMeans(dens_matrix)
      var_dens <- apply(dens_matrix, 1, var)
      
      bias_squared <- mean((mean_dens - true_dens)^2)
      variance <- mean(var_dens)
      mse <- bias_squared + variance
      
      data.frame(h = h, Bias2 = bias_squared, Variance = variance, MSE = mse)
    })
    
    results_df <- do.call(rbind, results)
    
    # Convert to long format manually (avoid reshape2 dependency issues)
    results_long <- rbind(
      data.frame(h = results_df$h, value = results_df$Bias2, variable = "Bias²"),
      data.frame(h = results_df$h, value = results_df$Variance, variable = "Variance"),
      data.frame(h = results_df$h, value = results_df$MSE, variable = "MSE")
    )
    results_long$variable <- factor(results_long$variable, levels = c("Bias²", "Variance", "MSE"))
    
    # Find optimal bandwidth
    optimal_h <- results_df$h[which.min(results_df$MSE)]
    min_mse <- min(results_df$MSE)
    
    # Get current values
    current_idx <- which.min(abs(results_df$h - input$bandwidth))
    current_bias2 <- results_df$Bias2[current_idx]
    current_var <- results_df$Variance[current_idx]
    current_mse <- results_df$MSE[current_idx]
    
    ggplot(results_long, aes(x = h, y = value, color = variable)) +
      geom_line(linewidth = 1.3) +
      geom_vline(xintercept = optimal_h, linetype = "dashed", 
                 color = "black", linewidth = 1, alpha = 0.7) +
      geom_vline(xintercept = input$bandwidth, linetype = "dotted",
                 color = "gray40", linewidth = 1, alpha = 0.7) +
      geom_point(data = results_df[which.min(results_df$MSE), ],
                 aes(x = h, y = MSE), color = "#9b59b6", size = 4.5, shape = 21, 
                 fill = "white", stroke = 2.5, inherit.aes = FALSE) +
      annotate("text", x = optimal_h, y = max(results_long$value) * 0.95,
               label = sprintf("Optimal h* = %.3f\n(minimizes MSE = %.5f)", optimal_h, min_mse),
               hjust = ifelse(optimal_h < 1, -0.05, 1.05), 
               vjust = 0.5, size = 3.8, fontface = "bold") +
      annotate("text", x = input$bandwidth, y = max(results_long$value) * 0.75,
               label = sprintf("Current h = %.2f\nBias² = %.5f\nVar = %.5f\nMSE = %.5f", 
                               input$bandwidth, current_bias2, current_var, current_mse),
               hjust = ifelse(input$bandwidth < 1, -0.05, 1.05),
               color = "gray20", size = 3.3, lineheight = 0.9) +
      scale_color_manual(values = c("Bias²" = "#e74c3c", 
                                    "Variance" = "#3498db", 
                                    "MSE" = "#9b59b6"),
                         labels = c("Bias² (systematic error)", 
                                    "Variance (instability)", 
                                    "MSE (total error)")) +
      labs(title = "Bias-Variance Tradeoff as a Function of Bandwidth",
           subtitle = "As h decreases: Bias² ↓ (better fit) but Variance ↑ (less stable). Optimal h* balances both.",
           x = "Bandwidth (h)", 
           y = "Error Component Value",
           color = "Error Component") +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(face = "bold", size = 15),
            plot.subtitle = element_text(size = 11, color = "gray30", lineheight = 1.2),
            legend.position = "bottom",
            legend.title = element_text(face = "bold"),
            legend.text = element_text(size = 11),
            panel.grid.minor = element_blank())
  })
}

shinyApp(ui = ui, server = server)