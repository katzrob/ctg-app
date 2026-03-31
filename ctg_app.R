#PROJEKT
#wersja 2


library(shiny)


ui <- fluidPage(
  titlePanel("Centralne Twierdzenie Graniczne"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      sliderInput(inputId = "i",
                  label = "Liczba losowań",
                  min = 1,
                  max = 50000,
                  value = 10000),
      
      sliderInput(inputId = "n",
                  label = "Liczebność próby",
                  min = 5,
                  max = 100,
                  value = 20),
      
      sliderInput(inputId = "mu1",
                  label = "Średnia pierwszej populacji",
                  min = 0,
                  max = 200,
                  value = 165),
      
      sliderInput(inputId = "mu2",
                  label = "Średnia drugiej populacji",
                  min = 0,
                  max = 200,
                  value = 175),
      
      sliderInput(inputId = "sd1",
                  label = "Odchylenie standardowe pierwszej populacji",
                  min = 0,
                  max = 30,
                  value = 20),
      
      sliderInput(inputId = "sd2",
                  label = "Odchylenie standardowe drugiej populacji",
                  min = 0,
                  max = 30,
                  value = 10)
    ),
    
    mainPanel(
      plotOutput(outputId = "hist1")
      
    )
    
  )
)


server <- function(input, output){
  
  output$hist1 <- renderPlot({
    mu1 <- input$mu1
    sd1 <- input$sd1
    n <- input$n
    mu2 <- input$mu2
    sd2 <- input$sd2
    i <- input$i
    dane_1 <- replicate(i, mean(rnorm(n, mu1, sd1)))
    dane_2 <- replicate(i, mean(rnorm(n, mu2, sd2)))
    den_1 <- hist(dane_1, prob = T)
    den_2 <- hist(dane_2, prob = T)
    col_1 <- adjustcolor(col = "red1", alpha.f = 0.5)
    col_2 <- adjustcolor(col ="blue2", alpha.f = 0.5)
    
    hist(dane_1,
         prob = T, xlab = "", main = paste("  n1 = ", input$n, " µ1 = ", 
                                           input$mu1, " σ1 = ", 
                                           input$sd1, "\n",
                                           "n2 = ", input$n, " µ2 = ",
                                           input$mu2, " σ2 = ", input$sd2), 
         col = col_1, alpha = 0.5,
         xlim = c(min(min(den_1$breaks, min(den_2$breaks))), 
                  max(max(den_1$breaks, max(den_2$breaks)))),
         ylim = c(0, max(max(den_1$density, max(den_2$density)))))
    curve(dnorm(x, mu1, sd1), add = T, col = "maroon", lwd =2)
    
    hist(dane_2, col = col_2, alpha = 0.5,
         prob = T, add = T)
    curve(dnorm(x, mu2, sd2), add = T, col = "royalblue1", lwd =2)
  })
  
  
}




shinyApp(ui = ui, server = server)

