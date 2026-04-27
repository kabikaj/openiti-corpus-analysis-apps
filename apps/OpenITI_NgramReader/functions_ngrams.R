################################################################################
# FUNCTIONS ####################################################################
################################################################################

radarPlotWidth  <- 1200
radarPlotHeight <-  800

rollPlotWidth  <- 1200
rollPlotHeight <-  800

# COMPLETE ASSESSMENT FUNCTION #################################################

radarPlotNgrams <- function(chronoGraphData, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0("ADHFAIS_APP1_", timeVar, "_Ngrams_in_Comps_RADAR"),
    width = 1200, height = 900
  )
  
  print("Printing chronoGraphData")
  print(chronoGraphData)
  fig <- plot_ly(
    type = 'scatterpolar',
    fill = 'toself',
    line = list(color = 'rgb(0, 100, 0)'),
    fill = "toself",
    fillcolor = "rgba(0, 100, 0, 0.6)",
    mode = 'lines+markers+text',
    width = radarPlotWidth*multiplier,
    height = radarPlotHeight*multiplier,
  ) %>% plotly::config(toImageButtonOptions = saveConfig)
  
  # GREY CIRCLE
  fig <- fig %>% add_trace(
    r = rep(0.8, length(colnames(temp))),
    theta = colnames(temp)[1:length(colnames(temp))],
    fill = "toself",
    fillcolor = "rgba(200, 200, 200, 0.2)",
    line = list(color = "transparent"),
    mode = "lines",
    hoverinfo = "none",
    showlegend = F)
  
  # GREY CIRCLE
  fig <- fig %>% add_trace(
    r = rep(0.6, length(colnames(temp))),
    theta = colnames(temp)[1:length(colnames(temp))],
    fill = "toself",
    fillcolor = "rgba(200, 200, 200, 0.4)",
    line = list(color = "transparent"),
    mode = "lines",
    hoverinfo = "none",
    showlegend = F)
  
  # GREY CIRCLE
  fig <- fig %>% add_trace(
    r = rep(0.4, length(colnames(temp))),
    theta = colnames(temp)[1:length(colnames(temp))],
    fill = "toself",
    fillcolor = "rgba(200, 200, 200, 0.6)",
    line = list(color = "transparent"),
    mode = "lines",
    hoverinfo = "none",
    showlegend = F)
  
  # ADD THE RESULTS - ROLLING
  fig <- fig %>%
    add_trace(
      r = as.numeric(tempRolling[1,][1:length(colnames(tempRolling))]),
      theta = colnames(temp)[1:length(colnames(temp))],
      fill = "toself",
      fillcolor = "rgba(255, 255, 0, 0.6)",
      line = list(color = "rgba(255, 255, 0, 0.6)"),
      name = "rolling",
      marker = list(color = 'rgb(255, 255, 0)')
    )
  
  # ADD THE RESULTS - COMPLETE
  values <- as.numeric(temp[1,][1:length(colnames(temp))])
  fig <- fig %>%
    add_trace(
      r = as.numeric(temp[1,][1:length(colnames(temp))]),
      theta = colnames(temp)[1:length(colnames(temp))],
      fill = "toself",
      fillcolor = "rgba(0, 100, 0, 0.6)",
      line = list(color = "rgba(0, 100, 0, 0.6)"),
      name = "complete",
      marker = list(color = 'rgb(0, 100, 0)')
    )
  
  # FINAL
  fig <- fig %>% layout(
    font = list(family = "Brill", size = 14),
    images = list(  
      list(  
        #source = qrCodeOnlineLink,  
        xref = "paper",  
        yref = "paper",  
        x = 1.00,  
        y = 0.0,
        sizex = 0.15,  
        sizey = 0.15,  
        xanchor="right",  
        yanchor="bottom" 
      )
    ),
    #title = selectedBook,
    annotations = list(
      list(xref = "paper", yref = "paper", 
           xanchor = "right", yanchor = "bottom",
           #x = 1.13, y = 0.005, 
           x = 1, y = 0.51,
           showarrow = F, 
           text = selectedBook,
           font = list(size = 25)
      )
    ),
    polar = list(
      radialaxis = list(
        visible = T,
        range = c(-0.1,1.0)
      )
    ),
    showlegend = T)
  
  fig
}

#selectedBook <- "0597IbnJawzi.SaydKhatir"
#radarPlotFunction(data, selectedBook, 1, timeVar)

radarPlotFunctionAuthor <- function(authorData, selectedBook, multiplier, timeVar){
  
  authorVar <- str_split(selectedBook, "\\.")[[1]][1]
  
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0("ADHFAIS_APP1_", timeVar, "_", authorVar, "_RADAR"),
    width = 1200, height = 900
  )
  
  print(authorVar)
  
  # COMPLETE BOOK DATA
  temp <- authorData %>%
    filter(author == authorVar) %>%
    #relocate(settings) %>%
    select(-author)
  
  #print(temp)
  fig <- plot_ly(
    type = 'scatterpolar',
    fill = 'toself',
    line = list(color = 'rgb(0, 100, 0)'),
    fill = "toself",
    fillcolor = "rgba(0, 100, 0, 0.6)",
    mode = 'lines+markers+text',
    width = radarPlotWidth*multiplier,
    height = radarPlotHeight*multiplier,
  ) %>% plotly::config(toImageButtonOptions = saveConfig)
  
  # GREY CIRCLE
  fig <- fig %>% add_trace(
    r = rep(0.8, length(colnames(temp))),
    theta = colnames(temp)[1:length(colnames(temp))],
    fill = "toself",
    fillcolor = "rgba(200, 200, 200, 0.2)",
    line = list(color = "transparent"),
    mode = "lines",
    hoverinfo = "none",
    showlegend = F)
  
  # GREY CIRCLE
  fig <- fig %>% add_trace(
    r = rep(0.6, length(colnames(temp))),
    theta = colnames(temp)[1:length(colnames(temp))],
    fill = "toself",
    fillcolor = "rgba(200, 200, 200, 0.4)",
    line = list(color = "transparent"),
    mode = "lines",
    hoverinfo = "none",
    showlegend = F)
  
  # GREY CIRCLE
  fig <- fig %>% add_trace(
    r = rep(0.4, length(colnames(temp))),
    theta = colnames(temp)[1:length(colnames(temp))],
    fill = "toself",
    fillcolor = "rgba(200, 200, 200, 0.6)",
    line = list(color = "transparent"),
    mode = "lines",
    hoverinfo = "none",
    showlegend = F)
  
  # ADD THE RESULTS - COMPLETE
  values <- as.numeric(temp[1,][1:length(colnames(temp))])
  fig <- fig %>%
    add_trace(
      r = as.numeric(temp[1,][1:length(colnames(temp))]),
      theta = colnames(temp)[1:length(colnames(temp))],
      fill = "toself",
      fillcolor = "rgba(0, 100, 0, 0.6)",
      line = list(color = "rgba(0, 100, 0, 0.6)"),
      name = "complete",
      marker = list(color = 'rgb(0, 100, 0)')
    )
  
  # FINAL
  fig <- fig %>% layout(
    font = list(family = "Brill", size = 14),
    images = list(  
      list(  
        #source = qrCodeOnlineLink,  
        xref = "paper",  
        yref = "paper",  
        x = 1.00,  
        y = 0.0,
        sizex = 0.15,  
        sizey = 0.15,  
        xanchor="right",  
        yanchor="bottom" 
      )
    ),
    #title = selectedBook,
    annotations = list(
      list(xref = "paper", yref = "paper", 
           xanchor = "right", yanchor = "bottom",
           #x = 1.13, y = 0.005, 
           x = 1, y = 0.51,
           showarrow = F, 
           text = authorVar,
           font = list(size = 25)
      )
    ),
    polar = list(
      radialaxis = list(
        visible = T,
        range = c(-0.1,1.0)
      )
    ),
    showlegend = F)
  
  fig
}

#radarPlotFunctionAuthor(authors, selectedBook, 1, timeVar)

# BOOKS-BY-THE-AUTHOR TABLE

authorDataBooks <- function(booksClassified, selectedBook){
  authorVar <- str_split(selectedBook, "\\.")[[1]][1]
  booksData <- booksClassified %>%
    filter(authorURI == authorVar) %>%
    select(-authorURI) %>%
    arrange(bookURI)
  return(booksData)
}

# ROLLING ASSESSMENT FUNCTION ##################################################

rollingPlotFunctionWithGGPLOT <- function(selectedBook, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0("ADHFAIS_APP2_", timeVar, "_", selectedBook, "_ROLLING"),
    width = 1200, height = 600
  )
  
  urlBase <- "https://github.com/maximromanov/OpenITIBooks2_data/raw/main/rolling_rds/"
  urlComplete <- paste0(urlBase, selectedBook, ".rds")
  tempData <- readRDS(url(urlComplete, "rb")) %>% mutate(start = as.integer(start))
  
  tempLonger <- tempData %>%
    pivot_longer(!start, names_to = "comps", values_to = "index") %>%
    left_join(labelsRoll, by = c("comps" = "class")) %>%
    mutate(y1 = index + order, y2 = ifelse(index == 0, NA, index + order)) %>%
    mutate(label = paste0(english))
  
  # LABELS
  breaksL <- labelsRoll$order
  labelsL <- labelsRoll$english
  
  p <- ggplot(tempLonger) +
    geom_line(aes(x = start, y = y1, col=label), size = 0.1) +
    geom_line(aes(x = start, y = y2, col=label), size = 0.45) +
    geom_ribbon(aes(x = start, ymin = order, ymax = y1, color = label), fill = "darkgreen", alpha = 0.5, size = 0.45) +
    scale_color_manual(values = rep(c("darkgreen"), times=10)) +
    theme_minimal(base_family = "Brill", base_size = 12) +
    labs(
      title = "", #paste0("Rolling assessment of: ", selectedBook),
      y = "", # paste0("Rolling assessment of: ", selectedBook),
      x = "", #paste0("Rolling assessment of: ", selectedBook))
    ) +
    theme(#plot.title = element_text(hjust=0.0),
      legend.position = "none",
      #axis.text.x = element_blank(), #remove x axis labels
      #axis.ticks.x = element_blank(), #remove x axis ticks
      #axis.text.y = element_blank(),  #remove y axis labels
      #axis.title.y = element_text(size = 18, vjust = 1),
      axis.text.y = element_text(size = 14, face = "italic", hjust=0, vjust=1),
      axis.ticks.y = element_blank()  #remove y axis ticks
    ) +
    scale_y_continuous(breaks = breaksL, labels = labelsL)
  
  #p 
  ggplotly(p, tooltip = "label",
           width = rollPlotWidth*multiplier,
           height = rollPlotHeight*multiplier) %>%
    plotly::config(toImageButtonOptions = saveConfig)
  
}

# TFIDF DATA LOADING ###########################################################

tfidfData <- function(selectedBook){
  urlBase <- "https://github.com/maximromanov/OpenITIBooks2_data/raw/main/tfidf_rds/"
  urlComplete <- paste0(urlBase, selectedBook, ".rds")
  tempData <- readRDS(url(urlComplete, "rb")) %>%
    left_join(meta, by = c("book2" = "bookID")) %>%
    select(bookURI, distance)
  return(tempData)
}


################################################################################
# ARCHIVE ######################################################################
################################################################################

################################################################################
# TESTING AREA #################################################################
################################################################################

#timeVar <- format(Sys.time(), "D%Y%m%dT%H%M%S")
#multiplier <- 1
#selectedBook <- "0748Dhahabi.TarikhIslam"

# COMPLETE BOOK
#radarPlotFunction(data, selectedBook, 1, timeVar)
#radarPlotFunctionAuthor(authors, selectedBook, 1, timeVar)
#dumbellPlotFunction(dataLong, selectedBook, 1, timeVar)

# ROLLING BOOK
#rollingPlotFunctionWithGGPLOT(selectedBook, 1, timeVar)

# TFIDF DATA
#selectedBookTFIDFdata <- tfidfData(selectedBook)


################################################################################
# RETIRED FUNCTIONS ############################################################
################################################################################

# dumbellPlotFunction <- function(dataLong, selectedBook, multiplier, timeVar){
#   saveConfig <- list(
#     format = "svg", # "svg", "png"
#     filename = paste0(selectedBook, "_DUMBELL_", timeVar),
#     width = 1200, height = 400
#   )
#   
#   print(selectedBook)
#   
#   temp <- dataLong %>%
#     filter(bookURI == selectedBook) %>%
#     select(-bookURI)
#   
#   #print(temp)
#   fig <- plot_ly(
#     temp, color = I("darkgreen"),
#     mode = 'lines+markers+text',
#     width = 1200*multiplier,
#     height = 400*multiplier
#   )
#   
#   fig <- fig %>% add_segments(x = 0, xend = ~index, y = ~english, yend = ~english, showlegend = FALSE, 
#                               line = list(color='darkgreen', width=4, dash='solid')
#   )
#   fig <- fig %>% add_markers(x = ~index, y = ~english, 
#                              marker = list(color = 'darkgreen', size = 12)
#   )
#   fig <- fig %>% plotly::config(toImageButtonOptions = saveConfig)
#   
#   fig <- fig %>% layout(
#     #title = selectedBook,
#     yaxis = list(title = ""),
#     xaxis = list(title = paste("the strength of the ‘comps’ signal in: ", selectedBook, " (complete work assessment)"),
#                  range = list(-0.025, 1)),
#     margin = list(l = 65),
#     showlegend = F,
#     font = list(family = "Brill", size = 14)
#   )
#   
#   fig
# }

# rollingPlotFunction <- function(selectedBook, multiplier){
#   # THIS ONE IS TOO SLOW AND HEAVY
#   saveConfig <- list(
#     format = "svg", # "svg", "png"
#     filename = paste0(selectedBook, "_ROLLING_", format(Sys.time(), "D%Y%m%dT%H%M%S")),
#     width = 1200, height = 600
#   )
#   
#   urlBase <- "https://github.com/maximromanov/OpenITIBooks2_data/raw/main/rolling_rds/"
#   urlComplete <- paste0(urlBase, selectedBook, ".rds")
#   tempData <- readRDS(url(urlComplete, "rb")) %>% mutate(start = as.integer(start))
#   
#   tempLonger <- tempData %>%
#     pivot_longer(!start, names_to = "comps", values_to = "index") %>%
#     left_join(labelsRoll, by = c("comps" = "class")) %>%
#     mutate(y1 = index + order, y2 = ifelse(index == 0, NA, index + order)) %>%
#     mutate(label = paste0(english))
#   
#   plotlyGraph <- tempLonger %>%
#     group_by(english) %>%
#     group_map(~ plot_ly(data = ., x = ~start, y = ~index, type = "scatter", mode="lines+markers"), keep=TRUE) %>%
#     subplot(nrows = 16, shareX = TRUE, shareY = TRUE)
#   plotlyGraph
#   
# }