library(shiny)
library(bslib)
library(ggplot2)

ui <- page_sidebar(
  title = "Central Limit Theorem (Shiny Demo)",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    selectInput(
      "dist", "Underlying distribution",
      choices = c("Uniform(0,1)", "Exponential(rate=1)", "Bernoulli(p)")
    ),
    conditionalPanel(
      condition = "input.dist == 'Bernoulli(p)'",
      sliderInput("p", "p", min = 0.01, max = 0.99, value = 0.3, step = 0.01)
    ),
    sliderInput("n", "Sample size n", min = 1, max = 500, value = 30, step = 1),
    sliderInput("reps", "Number of sample means", min = 200, max = 20000, value = 3000, step = 200),
    sliderInput("bins", "Histogram bins", min = 10, max = 120, value = 40, step = 1),
    checkboxInput("show_theory", "Overlay theoretical Normal", TRUE),
    checkboxInput("show_qq", "Show QQ plot", FALSE)
  ),
  layout_columns(
    card(
      card_header("What CLT says"),
      tags$div(
        style = "line-height: 1.5;",
        tags$p("As n increases, the distribution of the sample mean approaches a Normal distribution, regardless of the underlying distribution (with finite variance)."),
        tags$ul(
          tags$li(tags$b("Mean:"), "  E[ X̄ ] = μ"),
          tags$li(tags$b("Std dev:"), "  SD( X̄ ) = σ / √n")
        )
      )
    ),
    card(
      card_header("Summary"),
      verbatimTextOutput("summary")
    ),
    card(
      card_header("Distribution of sample means"),
      plotOutput("hist_plot", height = 360)
    ),
    card(
      card_header("QQ plot of sample means"),
      conditionalPanel("input.show_qq == true", plotOutput("qq_plot", height = 320)),
      conditionalPanel("input.show_qq == false", tags$div(style="color: #64748b;", "Enable 'Show QQ plot' in the sidebar."))
    )
  )
)

server <- function(input, output, session) {
  
  # Draw one sample of size n from chosen distribution
  rX <- function(n) {
    switch(
      input$dist,
      "Uniform(0,1)" = runif(n, 0, 1),
      "Exponential(rate=1)" = rexp(n, rate = 1),
      "Bernoulli(p)" = rbinom(n, size = 1, prob = input$p)
    )
  }
  
  # True mean/variance of underlying distribution
  true_params <- reactive({
    switch(
      input$dist,
      "Uniform(0,1)" = list(mu = 0.5,  sigma = sqrt(1/12)),
      "Exponential(rate=1)" = list(mu = 1,   sigma = 1),
      "Bernoulli(p)" = {
        p <- input$p
        list(mu = p, sigma = sqrt(p * (1 - p)))
      }
    )
  })
  
  # Generate many sample means
  sample_means <- reactive({
    req(input$n, input$reps)
    set.seed(1)  # deterministic demo; remove if you want it to vary each run
    replicate(input$reps, mean(rX(input$n)))
  })
  
  output$summary <- renderPrint({
    m <- sample_means()
    pars <- true_params()
    mu <- pars$mu
    sigma <- pars$sigma
    se <- sigma / sqrt(input$n)
    
    cat("Underlying distribution:", input$dist, "\n")
    if (input$dist == "Bernoulli(p)") cat("p =", input$p, "\n")
    cat("\n")
    cat("Theoretical μ =", signif(mu, 6), "\n")
    cat("Theoretical σ =", signif(sigma, 6), "\n")
    cat("Theoretical SE( X̄ ) = σ/sqrt(n) =", signif(se, 6), "\n")
    cat("\n")
    cat("Empirical mean of sample means =", signif(mean(m), 6), "\n")
    cat("Empirical SD of sample means   =", signif(sd(m), 6), "\n")
  })
  
  output$hist_plot <- renderPlot({
    m <- sample_means()
    pars <- true_params()
    mu <- pars$mu
    sigma <- pars$sigma
    se <- sigma / sqrt(input$n)
    
    df <- data.frame(m = m)
    
    p <- ggplot(df, aes(x = m)) +
      geom_histogram(aes(y = after_stat(density)), bins = input$bins) +
      labs(
        x = expression(bar(X)),
        y = "Density",
        title = "Sample means"
      ) +
      theme_minimal(base_size = 13)
    
    if (isTRUE(input$show_theory)) {
      xs <- seq(min(m), max(m), length.out = 400)
      theory <- data.frame(x = xs, y = dnorm(xs, mean = mu, sd = se))
      p <- p + geom_line(data = theory, aes(x = x, y = y), linewidth = 1.1)
    }
    
    p
  })
  
  output$qq_plot <- renderPlot({
    req(input$show_qq)
    m <- sample_means()
    pars <- true_params()
    mu <- pars$mu
    sigma <- pars$sigma
    se <- sigma / sqrt(input$n)
    
    qq <- qqnorm(m, plot.it = FALSE)
    df <- data.frame(x = qq$x, y = qq$y)
    
    ggplot(df, aes(x = x, y = y)) +
      geom_point() +
      geom_abline(intercept = mu, slope = se) +
      labs(
        x = "Theoretical quantiles (Normal)",
        y = "Sample mean quantiles",
        title = "QQ plot (points should align to line as n grows)"
      ) +
      theme_minimal(base_size = 13)
  })
}

shinyApp(ui, server)
