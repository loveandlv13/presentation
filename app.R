# this is my comment
# this app will demonstrate the normal distribution and visualize zscores

library(shiny)

# UI for app that draws a histogram from a random sample
ui <- fluidPage(

    # application title
    titlePanel("Presenation demonstration"),
    
    fluidRow(
      column(4, sliderInput("size",
                            "Sample size (n)",
                            min = 100,
                            max = 10000,
                            value = 500,
                            step = 100)),
      
      column(4, sliderInput("mean",
                            "Mean (μ)",
                            min = 100,
                            max = 500,
                            value = 200,
                            step = 25))
    ),
    
    fluidRow(
      column(4, sliderInput("sd",
                            "Standard dev (σ)",
                            min = 5,
                            max = 15,
                            value = 5,
                            step = 1)),
      
      column(4, sliderInput("tails",
                            "Tails (%)",
                            min = 0.01,
                            max = 0.99,
                            value = c(0.05, 0.95),
                            step = 0.02))
    ),

    # Show a plot of the generated distribution
    fluidRow(
            column(6, plotOutput("distPlot")),
            column(6, plotOutput("densPlot"))
      )
  
)

# the back end is where the magic happens!

server <- function(input, output) {
  
  # truncate the vector to inputted sample size so graphs displays one
  # consistent data set until mean / sd are changed
  
    # reactive to generate sample data
  
    sampleData <- reactive(
      rnorm(n = 10000, mean = input$mean, sd = input$sd)
      )
    
    # generate freq histogram, using scott's rule to calculate bin sizes 
    output$distPlot <- renderPlot({
      
      sample <- sampleData()
      
      hf <- hist(sample[1:input$size],
           breaks = "Scott",
           plot = FALSE)
      
      # calculate 1% and 99% tails on the distribution
      
      lower <- quantile(sample, probs = input$tails[1])
      higher <- quantile(sample, probs = input$tails[2])
      
      tail_colors <- ifelse(hf$breaks <= lower | hf$breaks >= higher, 
                          "red", "pink")
      
      # display graph
      plot(hf,
           main = "Histogram of sample (frequency)",
           xlab = "n",
           border = "white",
           col = tail_colors)
      
    }, res = 96)
    
    # generate density histogram
    output$densPlot <- renderPlot({
      
        hist(sampleData()[1:input$size], col = 'gold', border = 'white',
             freq = FALSE,
             xlab = 'n',
             main = 'Histogram of sample (density)',
             breaks = "Scott"
        )
      
      curve(dnorm(x, mean=input$mean, sd=input$sd), 
           add=TRUE, col="salmon4", 
          lwd=3
      )
    }, res = 96)
}

# run application
shinyApp(ui = ui, server = server)
