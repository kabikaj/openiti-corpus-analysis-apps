################################################################################
# adhfais_app2 :: Book Classification Application ##############################
################################################################################

################################################################################
# TODO #########################################################################
################################################################################

# TODO
# - look into passing parameters via URL: <https://community.rstudio.com/t/can-i-pass-parameters-to-a-shiny-app-via-url/20545>
# --- the problem is that the app needs a moment to start; it might be easier to pre-generate graphs?!
# - hosting Rshiny on KITAB Server? / Ask Hummel people whether UHH has it

#setwd("/Users/romanov/Dropbox/0_DataAnalysis/app_OpenITIBooks2/application")

################################################################################
# LIBRARIES ####################################################################
################################################################################

library(shiny)
library(shinythemes)
library(markdown)
library(tidyverse)
library(readr)
library(stringr)
library(ggplot2)
library(plotly)
library(DT)
library(scales)

library(shinybusy)

options(scipen = 999)

################################################################################
# LOAD DATA AND FUNCTIONS#######################################################
################################################################################

# BOOK CLASSIFIER DATA #########################################################

source("functions_comps.R")

# NGRAM READER DATA ############################################################

# ...

################################################################################
# SHINY APP ####################################################################
################################################################################

appTitle <- " ADHFAIS APP{ENDIX} 2: M10 Book Classification, 2025 (OpenITI, Release ver. 2023.1.8)"

# Define UI ----

# THIS NEEDS TO BE PLACES IB UI, SO THAT THE TIME IS ALWAYS DIFFERENT
timeVar <- format(Sys.time(), "D%Y%m%dT%H%M%S")

ui <- shinyUI(
  navbarPage(
    theme = shinytheme("readable"), # united+, spacelab+, simplex, readable+, lumen, journal+
    #theme = "united.min.css",
    div(img(src = "RM_600.png", height = "25"), appTitle, windowTitle = appTitle),
    
    tabPanel(title = "Book Classification",

             # BUSY SPINNERS
             # epic spinners: "flower", "pixel", "hollow-dots", "intersecting-circles", "orbit",
             # "radar", "scaling-squares", "half-circle", "trinity-rings", "fulfilling-square",
             # "circles-to-rhombuses", "semipolar", "self-building-square", "swapping-squares",
             # "fulfilling-bouncing-circle", "fingerprint", "spring", "atom", "looping-rhombuses",
             # "breeding-rhombus" - fixed size
             # spinkit: "double-bounce", "circle", "bounce", "folding-cube", "rotating-plane",
             #"cube-grid", "fading-circle", "dots", "cube"
             add_busy_spinner(spin = "circle",
                              color = "#0091FA",
                              position = "full-page",
                              margins = c(10, 10),
                              height = "200px",
                              width = "200px",
                              onstart = TRUE),
             add_busy_bar(color = "#0091FA", height = "5px"),
             # BUSY SPINNERS
                          
             sidebarPanel(
               width = 3,
               includeMarkdown("./www/intro_short.md"), br(),
               selectInput("SelectedBook", label = "Select a book", choices = sample(meta$bookURI), multiple=FALSE, selectize=TRUE, width="100%"), br(),
               sliderInput("plotHeight", "Adjust the size of the plot", min = 0.1, max = 3, value = 1, step = 0.1),
               markdown("**Note:** you can move the slider to the left/right to decrease/increase the size of graphs in order to adjust it to your window."),
               #includeMarkdown("https://raw.githubusercontent.com/maximromanov/ADHFAIS_APPS_DATA_CL/main/citations_for_apps/adhfais_app2.md")
             ),
             
             mainPanel(
               uiOutput('header1'),
               h3("Book Typology: Complete Text Assessment"),
               includeMarkdown("./www/assessment_book.md"), br(),
               plotlyOutput('radarPlot', width = "auto", height = "auto"), br(),
               
               h3("Book Typology: Rolling Text Assessment"),
               includeMarkdown("./www/assessment_rolling.md"), br(),
               plotlyOutput('rollingPlot', width = "auto", height = "auto"), br(),
               #DT::dataTableOutput("headersTable"), br(),
               
               h3("Entropy: Rolling Assessment"),
               includeMarkdown("./www/assessment_rolling_ent.md"), br(),
               plotlyOutput('rollingPlotEnt', width = "auto", height = "auto"), br(),
               
               h3("Entropy: Comparative Assessment - Across All Book Types"),
               #includeMarkdown("./www/assessment_rolling_ent.md"), br(),
               h4("Unigrams Entropy"), br(),
               p("[1] Unigrams that occur only once in texts are excluded from calculations; [2] Red boxplot indicates the type to which the selected book belongs."), br(),
               plotlyOutput('entropyPlotUnigrams', width = "auto", height = "auto"), br(),
               h4("Bigram Entropy"), br(),
               p("[1] Bigrams that occur only once in texts are excluded from calculations; [2] Red boxplot indicates the type to which the selected book belongs."), br(),
               plotlyOutput('entropyPlotBigrams', width = "auto", height = "auto"), br(),
               
               h3("Entropy: Place Within the Main Type Over Time"),
               #includeMarkdown("./www/assessment_rolling_ent.md"), br(),
               h4("Unigrams Entropy"), br(),
               p("[1] Unigrams that occur only once in texts are excluded from calculations; [2] Red lines indicates the place of the selected book: vertical line—its period; horizontal—its entropy score."), br(),
               plotlyOutput('entropyChronoUnigrams', width = "auto", height = "auto"), br(),
               h4("Bigram Entropy"), br(),
               p("[1] Bigrams that occur only once in texts are excluded from calculations; [2] Red lines indicates the place of the selected book: vertical line—its period; horizontal—its entropy score."), br(),
               plotlyOutput('entropyChronoBigrams', width = "auto", height = "auto"), br(),
               
               h3("TFIDF Neighbors: Similar Books"),
               includeMarkdown("./www/tfidf_comps.md"), br(),
               DT::dataTableOutput("tfidfData"),
               h3("Author Assessment (based on all books)"),
               includeMarkdown("./www/assessment_author.md"), br(),
               plotlyOutput('radarPlotAuthor', width = "auto", height = "auto"), br(),
               DT::dataTableOutput("authorBooks"),
               
               includeMarkdown("./www/comparables.md")
             ),
    ),
    
    # tabPanel(title = "Ngram Reader", # "NgramReader - OpenITI, Release ver. 2022.1.6"
    #          
    #          sidebarPanel(
    #            width = 3,
    #            includeMarkdown("./www/intro_short.md"),br(),
    #            #selectInput("SelectedBook", label = "Select a book", choices = meta$bookURI, multiple=FALSE, selectize=TRUE), br(),
    #            #sliderInput("plotHeight", "Adjust the size of the plot", min = 0.1, max = 3, value = 0.8, step = 0.1), br(),
    #            includeMarkdown("./www/citation.md")
    #          ),
    #          
    #          mainPanel(
    #            tabsetPanel(type = "tabs",
    #                        tabPanel("Ngram Graphs", br(),
    #                                 includeMarkdown("./www/citation.md")),
    #                        tabPanel("Ngram Tables", br(),
    #                                 includeMarkdown("./www/citation.md")),
    #                        tabPanel("Ngrams in Books", br(),
    #                                 includeMarkdown("./www/citation.md")),
    #            ),
    #          ),
    # ),
    
    # tabPanel(title = "Credits",
    #          sidebarPanel(
    #            #h4("Suggested citation"),
    #            width = 3,
    #            includeMarkdown("./www/citation.md")
    #          ),
    #          
    #          mainPanel(
    #            includeMarkdown("./www/intro.md"),
    #            h3("OpenITI Corpus Additional Metadata"), br(),
    #            DT::dataTableOutput("metadataTable"),
    #            #includeMarkdown("./www/citation.md")
    #          )
    # )
  )
)


# Define server logic ----
server <- function(input, output, session) {
  
  # BOOK CLASSIFIER
  output$header1 <- renderUI({h1(paste("", input$SelectedBook))})
  output$radarPlot <- renderPlotly(radarPlotFunction(data, input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S")))
  output$radarPlotAuthor <- renderPlotly(radarPlotFunctionAuthor(authors, input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S")))
  output$rollingPlot <- renderPlotly(rollingPlotFunctionWithGGPLOT(input$SelectedBook, "NotIncludeHeaders", input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S"))) # "IncludeHeaders", "DoNotIncludeHeaders"
  output$headersTable <- DT::renderDataTable(headerLocations(headersData, input$SelectedBook), options = list(pageLength = 10, autoWidth = TRUE))
  output$rollingPlotEnt <- renderPlotly(rollingPlotFunctionWithGGPLOT_Entropy(input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S")))
  output$entropyPlotUnigrams <- renderPlotly(boxPlot_Entropy(input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S"), "unigrams"))
  output$entropyPlotBigrams  <- renderPlotly(boxPlot_Entropy(input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S"), "bigrams"))
  output$entropyChronoUnigrams  <- renderPlotly(boxPlot_Entropy_TypeTime(input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S"), "unigrams"))
  output$entropyChronoBigrams   <- renderPlotly(boxPlot_Entropy_TypeTime(input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S"), "bigrams"))
  output$tfidfData <- DT::renderDataTable(tfidfData(input$SelectedBook), options = list(pageLength = 10, autoWidth = TRUE))
  output$authorBooks <- DT::renderDataTable(authorDataBooks(booksClassified, input$SelectedBook), options = list(pageLength = 10, autoWidth = TRUE))
  
  # CREDITS
  output$metadataTable <- DT::renderDataTable({meta %>% select(-bookID)})
}

################################################################################
# RUN THE APP ##################################################################
################################################################################

shinyApp(ui = ui, server = server)
