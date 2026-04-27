################################################################################
# DATA LOADING #################################################################
################################################################################

################################################################################
# LOCAL Vs GIT RUNS ############################################################
################################################################################

# the app can run off the github, loading only the necessary data each time it
# is requested; the local version is significantly faster though, since no
# loading from github is necessary.
# 
# The following three lines determine how the app will run;
#    depending on whether `switch` is `GIT` or `LOC`, a different source will
#    be preferred; the paths might need some update in the final version.

library(tidyverse)

#switch = "GIT"
switch = "LOC"

gitRepo  <- "https://github.com/maximromanov/ADHFAIS_APPS_DATA_CL/raw/main/" # ADHFAIS_APP1_DATA_CL
locRepo  <- "data_additional/" # FOR LOCAL VERSION

#print(getwd())

# setwd("/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app2_local_10types/")

# THIS IS A QUICK FIX, BUT DATA MUST BE CLEANED EVENTUALLY
excludes <- c("0139IbnMuqaffac.AdabKabir", "0139IbnMuqaffac.KalilaWaDimna")

meta <- readRDS("data/metadata_books.rds") %>%
  filter(!bookURI %in% excludes)

dataRaw <- readRDS("data/main_data.rds")
labels <- readRDS("data/comps_labels.rds")
authorsRaw <- readRDS("data/rolling_authors.rds")
entropy <- readRDS("data/entropy_complete.rds") %>% mutate(classLabel = fct_rev(as.factor(classLabel)))

#labelsRoll <- labels %>% arrange(english) %>%
#  mutate(order = row_number()) %>% mutate(order = (order - 1) * 1.15)

labelsFinal <- read_delim("data/types_final.tsv", delim = "\t") %>%
  filter(MODEL == "types10") %>% select(-MODEL) %>%
  select(TYPES, ABBR) %>%
  rename(class = "TYPES")

# # OLD
# labelsRoll <- labels %>%
#   left_join(labelsFinal)
#   mutate(compsTemp = str_replace_all(english, "“", "")) %>%
#   mutate(compsTemp = toupper(compsTemp)) %>%
#   mutate(compsTemp = substr(compsTemp, start = 1, stop = 3)) %>%
#   mutate(classLabel = paste0(compsTemp, " :: ", english)) %>%
#   select(class, abbrev, classLabel) %>%
#   add_row(class = "undefined", abbrev = "UND", classLabel = "UND :: undefined") %>%
#   arrange(desc(classLabel)) %>%
#   add_column(order = seq(1, 11)) %>%
#   mutate(order = row_number()) %>% mutate(order = (order - 1) * 1.15)
  
labelsRoll <- labels %>%
  left_join(labelsFinal) %>%
  #mutate(compsTemp = str_replace_all(english, "“", "")) %>%
  #mutate(compsTemp = toupper(compsTemp)) %>%
  #mutate(compsTemp = substr(compsTemp, start = 1, stop = 3)) %>%
  mutate(classLabel = paste0("[", toupper(ABBR), "] ", english)) %>%
  mutate(abbrev = paste0("[", ABBR, "]")) %>% 
  select(class, abbrev, classLabel) %>%
  add_row(class = "undefined", abbrev = "[U]", classLabel = "[U] undefined") %>%
  arrange(desc(classLabel)) %>%
  add_column(order = seq(1, 11)) %>%
  mutate(order = row_number()) %>% mutate(order = (order - 1) * 1.15)

print(labelsRoll)

# UPDATE LABELS IN ENTROPY
entropy <- entropy %>% select(-classLabel) %>%
  left_join(labelsRoll, by = c("cilm" = "class")) %>%
  select(-abbrev, -order)
  

unidentifiedTypes <- dataRaw %>%
  pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
  group_by(bookURI) %>%
  summarize(all_same = n_distinct(index) == 1, .groups = "drop") %>%
  mutate(comps = "undefined", index = 0) %>%
  mutate(index = ifelse(all_same == TRUE, 1, 0)) %>%
  select(-all_same)
  
dataLong <- dataRaw %>%
  pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
  add_row(unidentifiedTypes) %>%
  left_join(labelsRoll, by = c("comps" = "class")) %>%
  select(bookURI, classLabel, index) %>%
  mutate(classLabel = as.factor(classLabel))

data <- dataRaw %>%
  pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
  add_row(unidentifiedTypes) %>%
  mutate(index = ifelse(index == 0.1, 0, index)) %>%
  left_join(labelsRoll, by = c("comps" = "class")) %>%
  mutate(cols_for_radar = str_sub(classLabel, 1, 3)) %>%
  select(bookURI, cols_for_radar, index) %>%
  pivot_wider(names_from = cols_for_radar, values_from = index)

authors <- authorsRaw %>%
  left_join(labelsRoll, by = c("comps" = "class")) %>%
  mutate(cols_for_radar = str_sub(classLabel, 1, 3)) %>%
  select(author, cols_for_radar, final) %>%
  arrange(author, cols_for_radar) %>%
  mutate(cols_for_radar = as.factor(cols_for_radar)) %>%
  pivot_wider(names_from = cols_for_radar, values_from = final)

booksClassified <- dataLong %>%
  group_by(bookURI) %>% top_n(1, wt = index) %>%
  separate(bookURI, sep = "(\\.)", into = c("authorURI", "bookTitle"), remove = FALSE) %>%
  select(-bookTitle) %>%
  rename(comparables = classLabel) %>%
  mutate(index = ifelse(index < 0.1, 0, index)) %>%
  mutate(comparables = as.character(comparables)) %>%
  mutate(comparables = ifelse(index == 0, "----", comparables)) %>%
  distinct()

# LABELS
breaksL <- labelsRoll$order
labelsL <- labelsRoll$classLabel

################################################################################
# TESTING ######################################################################
################################################################################

headersFile <- "data_temp/data_arrgegatedHeadersFilteredH2.rds"
headersData <- readRDS(headersFile)

#print(headersData)

################################################################################

# https://www.qrcode-monkey.com/ <- can be generated here
qrCodeOnlineLink <- "https://raw.githubusercontent.com/maximromanov/logos/main/app_OpenITIBooks/OpenITIBookClassifier.svg"

################################################################################
# FUNCTIONS ####################################################################
################################################################################

radarPlotWidth  <- 1200
radarPlotHeight <-  800

rollPlotWidth  <- 1200
rollPlotHeight <-  800

# COMPLETE ASSESSMENT FUNCTION #################################################

# pathTemp <- "/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app2_local_10types/data_additional/books_rolling_rds/0204Shafici.Umm.rds"
# temp <- readRDS(temp)
#print(data)

radarPlotFunction <- function(data, selectedBook, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0(selectedBook, "_RADAR_", timeVar),
    width = 1200, height = 900
  )
  
  print(selectedBook) # selectedBook <- "0204Shafici.Umm"
  
  # ROLLING BOOK DATA
  if (switch == "LOC") {
    print("LOC")
    mainPath <- paste0(locRepo, "books_rolling_rds/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds")
    tempRollingRAW <- readRDS(pathTemp)
    
  } else {
    print("GIT")
    urlBase <- "https://github.com/maximromanov/ADHFAIS_APP2_DATA/raw/main/rolling_rds/"
    urlComplete <- paste0(urlBase, selectedBook, ".rds")
    tempRolling <- readRDS(url(urlComplete, "rb"))
    closeAllConnections()
  }
  
  unidentifiedTypesRolling <- tempRollingRAW %>%
    pivot_longer(!start, names_to = "comps", values_to = "index") %>%
    group_by(start) %>%
    summarize(all_same = n_distinct(index) == 1, .groups = "drop") %>%
    mutate(comps = "undefined", index = 0) %>%
    mutate(index = ifelse(all_same == TRUE, 1, 0)) %>%
    select(-all_same)
  
  tempRolling <- tempRollingRAW %>% mutate(start = as.integer(start)) %>%
    pivot_longer(!start, names_to = "comps", values_to = "index") %>%
    mutate(index = ifelse(index == 0.1, 0, index)) %>%
    add_row(unidentifiedTypesRolling) %>%
    group_by(comps) %>%
    summarize(units = n(), cumValue = sum(index)) %>%
    mutate(final = cumValue / units) %>%
    left_join(labelsRoll, by = c("comps" = "class")) %>%
    mutate(cols_for_radar = str_sub(classLabel, 1, 3)) %>%
    select(cols_for_radar, final) %>%
    arrange(cols_for_radar) %>%
    pivot_wider(names_from = cols_for_radar, values_from = final)
  
  # dataLong <- dataRaw %>%
  #   pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
  #   add_row(unidentifiedTypes) %>%
  #   left_join(labelsRoll, by = c("comps" = "class")) %>%
  #   select(bookURI, classLabel, index) %>%
  #   mutate(classLabel = as.factor(classLabel))
  
  # COMPLETE BOOK DATA
  temp <- data %>%
    filter(bookURI == selectedBook) %>%
    pivot_longer(!bookURI, names_to = "comps", values_to = "index") %>%
    #relocate(settings) %>%
    arrange(comps) %>% select(-bookURI) %>%
    pivot_wider(names_from = comps, values_from = index)
    
  
  # TYPES OF THE PERIOD LAYER
  centerValue <- as.numeric(substr(selectedBook, 1, 4))
  centerDecade <- ceiling(centerValue / 10) * 10
  
  # THE FOLLOWING ENSURES THAT NONE OF TYPES ARE MISSED
  comps <- labelsRoll%>%
    mutate(cols_for_radar = str_sub(classLabel, 1, 3))
  
  dummyTibble <- tibble(labels = c(comps$cols_for_radar),
                        percentage = 0)
  
  typesPerPeriod <- booksClassified %>%
    mutate(period = as.numeric(substr(bookURI, 1, 4))) %>%
    mutate(period = ceiling(period / 10) * 10) %>%
    filter(period >= (centerDecade - 50) & period <= (centerDecade + 50)) %>%
    mutate(labels = substr(comparables, 1, 3)) %>%
    group_by(labels) %>%
    summarize(count = n()) %>%
    mutate(percentage = (count / sum(count))) %>% # Calculate percentages of the whole table
    ungroup() %>% select(-count) %>%
    add_row(dummyTibble) %>%
    group_by(labels) %>% summarize(percentage = max(percentage)) %>%
    arrange(labels) %>%
    pivot_wider(names_from = labels, values_from = percentage)

  print(typesPerPeriod)
  
  fig <- plot_ly(
    type = 'scatterpolar',
    fill = 'toself',
    line = list(color = 'rgb(0, 100, 0)'), # 0091FA
    fill = "toself",
    fillcolor = "rgba(0, 100, 0, 0.6)",
    mode = 'lines+markers+text',
    width = radarPlotWidth*multiplier,
    height = radarPlotHeight*multiplier,
  ) %>% config(toImageButtonOptions = saveConfig)
  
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
  
  # ADD TYPE DISTRIBUTION IN THE PERIOD
  fig <- fig %>%
    add_trace(
      r = as.numeric(typesPerPeriod[1,][1:length(colnames(typesPerPeriod))]),
      theta = colnames(temp)[1:length(colnames(temp))],
      fill = "toself",
      fillcolor = "rgba(255, 0, 0, 0.6)", # Red fill with transparency
      line = list(color = "rgba(255, 0, 0, 0.6)"), # Red line with transparency
      name = "Typology within 100 lunar years",
      marker = list(color = 'rgb(255, 0, 0)') # Red marker
    )
  
  # ADD THE RESULTS - ROLLING
  fig <- fig %>%
    add_trace(
      r = as.numeric(tempRolling[1,][1:length(colnames(tempRolling))]),
      theta = colnames(temp)[1:length(colnames(temp))],
      fill = "toself",
      fillcolor = "rgba(255, 255, 0, 0.6)",
      line = list(color = "rgba(255, 255, 0, 0.6)"),
      name = "Rolling Assessment",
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
      name = "Complete Text Assessment",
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

#selectedBook <- "0142IbnMuqaffac.KalilaWaDimna"
#timeVar <- "test"
#radarPlotFunction(data, selectedBook, 1, timeVar)


# authorData <- authors
# multiplier <- 1.5

radarPlotFunctionAuthor <- function(authorData, selectedBook, multiplier, timeVar){
  
  authorVar <- str_split(selectedBook, "\\.")[[1]][1]
  
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0(authorVar, "_RADAR_", timeVar),
    width = 1200, height = 900
  )
  
  print(authorVar)
  
  # COMPLETE BOOK DATA
  temp <- authorData %>%
    filter(author == authorVar) %>%
    #relocate(settings) %>%
    select(-author)
  
  # find the largest value
  maxValue <- max(temp[1, ])
  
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
  ) %>% config(toImageButtonOptions = saveConfig)
  
  if (maxValue > 0.8) {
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
  }
  
  if (maxValue > 0.6) {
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
  }
  
  if (maxValue > 0.4) {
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
  }
  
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
        range = c(-0.1, maxValue)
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

# INCLUDE HEADERS LOCATIONS

headerLocations <- function(headersData, selectedBook){
  headersTemp <- headersData %>%
    filter(bookURI == selectedBook) %>%
    mutate(milestone = as.integer(header_pos/300)) %>%
    arrange(header_pos)
  return(headersTemp)
}

# ROLLING ASSESSMENT FUNCTION ##################################################

rollingPlotFunctionWithGGPLOT <- function(selectedBook, headersVar, multiplier, timeVar){
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0(selectedBook, "_ROLLING_", timeVar),
    width = 1200 * multiplier / 1,
    height = 800 * multiplier / 2
  )
  
  #urlBase <- "https://github.com/maximromanov/ADHFAIS_APP2_DATA/raw/main/rolling_rds/"
  #urlComplete <- paste0(urlBase, selectedBook, ".rds")
  #tempData <- readRDS(url(urlComplete, "rb")) %>% mutate(start = as.integer(start))
  #closeAllConnections()
  
  if (switch == "LOC") {
    print("LOC")
    mainPath <- paste0(locRepo, "books_rolling_rds/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds") #selectedBook <- "0749IbnFadlAllahCumari.MasalikAbsar"
    tempData <- readRDS(pathTemp) %>% mutate(start = as.integer(start))
  } else {
    print("GIT")
    mainPath <- paste0(gitRepo, "books_rolling_rds/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds")
    tempData <- readRDS(url(pathTemp, "rb")) %>% mutate(start = as.integer(start))
    closeAllConnections()
  }
  
  tempLonger <- tempData %>%
    pivot_longer(!start, names_to = "comps", values_to = "index") %>%
    left_join(labelsRoll, by = c("comps" = "class")) %>%
    mutate(y1 = index + order, y2 = ifelse(index == 0, NA, index + order)) %>%
    mutate(label = paste0(classLabel))
  
  print(tempLonger)
  
  p <- ggplot(tempLonger) +
    geom_line(aes(x = start, y = y1, col=label), size = 0.1) +
    geom_line(aes(x = start, y = y2, col=label), size = 0.45) +
    #geom_segment(aes(x = start, xend = start, y = order, yend = y2, col=label), size = 0.45) +
    geom_ribbon(aes(x = start, ymin = order, ymax = y1, color = label), fill = "darkgreen", alpha = 0.5, size = 0.45)
  
  if (headersVar == "IncludeHeaders"){
    headersTemp <- headersData %>%
      filter(bookURI == selectedBook) %>%
      mutate(milestone = as.integer(header_pos/300))
    #print(headersTemp)
    
    if (nrow(headersTemp) == 0){
      headersTemp <- tibble(
        bookURI = selectedBook,
        header_typ = "h1",
        header_pos = 0,
        milestone = 0
      )
      headersTemp1 <- tibble(
        bookURI = selectedBook,
        header_typ = "h1",
        header_pos = 0,
        milestone = 0
      )
      headersTemp2 <- tibble(
        bookURI = selectedBook,
        header_typ = "h1",
        header_pos = 0,
        milestone = 0
      )
    } else {
      headersTemp1 <- headersTemp %>% filter(header_typ == "h1")
      headersTemp2 <- headersTemp %>% filter(header_typ == "h2")
    }
    
    p <- p +
      geom_vline(data = headersTemp1, aes(xintercept = header_pos), color = "black", linetype = "solid", size = 0.5) +
      geom_vline(data = headersTemp2, aes(xintercept = header_pos), color = "darkgreen", linetype = "dotted", size = 0.25) +
      geom_text(data = headersTemp, aes(x = header_pos, y = Inf, label = paste0("Header: ", header_typ, " at ", header_pos)), vjust = -0.5, color = "black", size = 3, check_overlap = TRUE)
  }
  
  p <- p +
    scale_color_manual(values = rep(c("darkgreen"), times=10)) +
    theme_minimal(base_family = "Brill", base_size = 12) +
    labs(
      title = paste0("Rolling assessment of: ", selectedBook), #paste0("Rolling assessment of: ", selectedBook),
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
    scale_y_continuous(breaks = breaksL, labels = labelsL) + 
    scale_x_continuous(labels = scales::label_number(scale = 1/1000, suffix = " k", accuracy = 0.1))
    
  
  #p
  if (headersVar == "IncludeHeaders"){
    ggplotly(p,
             tooltip = "header_pos",
             #tooltip = "headersTemp$header_pos",
             width = rollPlotWidth*multiplier/1,
             height = rollPlotHeight*multiplier/2) %>%
      config(toImageButtonOptions = saveConfig)
    
  } else {
    ggplotly(p,
             tooltip = "label",
             width = rollPlotWidth*multiplier,
             height = rollPlotHeight*multiplier/2) %>%
      config(toImageButtonOptions = saveConfig)
    
  }
  
}


# ENTROPY ASSESSMENT FUNCTION ##################################################

# output$rollingPlotEnt <- renderPlotly(rollingPlotFunctionWithGGPLOT_Entropy(input$SelectedBook, input$plotHeight, format(Sys.time(), "D%Y%m%dT%H%M%S")))

rollingPlotFunctionWithGGPLOT_Entropy <- function(selectedBook, multiplier, timeVar){ 
  
  # selectedBook <- "0748Dhahabi.TarikhIslam"
  # locRepo <- "/Users/romanov/Dropbox/_01_Projects/ADHFAIS_APPS/adhfais_app2_local_10types/data_additional/"

  if (switch == "LOC") {
    print("LOC")
    mainPath <- paste0(locRepo, "books_rolling_entropy/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds")
    tempData <- readRDS(pathTemp) %>% mutate(start = as.integer(start))
  } else {
    print("GIT")
    mainPath <- paste0(gitRepo, "books_rolling_entropy/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds")
    tempData <- readRDS(url(pathTemp, "rb")) %>% mutate(start = as.integer(start))
    closeAllConnections()
  }
  
  tempDataFinal <- tempData %>%
    pivot_longer(!start, names_to = "ENTROPY", values_to = "INDEX")
  
  tempDataFinalUni <- tempDataFinal %>%
    filter(ENTROPY == "ENTRPOYUNI")
  
  tempDataFinalBi  <- tempDataFinal %>%
    filter(ENTROPY == "ENTROPYBI")

  p <- ggplot() +
    geom_line(data = tempDataFinalUni, aes(x = start, y = INDEX), size = 0.5, col = "darkgreen") +
    geom_line(data = tempDataFinalBi, aes(x = start, y = INDEX), size = 0.5, col = "black") +
    
    theme_minimal(base_family = "Brill", base_size = 12) +
    labs(
      title = paste0("Rolling assessment of: ", selectedBook), #paste0("Rolling assessment of: ", selectedBook),
      y = "", # paste0("Rolling assessment of: ", selectedBook),
      x = "", #paste0("Rolling assessment of: ", selectedBook))
    ) +
    labs(title = "", x = "", y = "") +
    scale_x_continuous(labels = scales::label_number(scale = 1/1000, suffix = " k", accuracy = 0.1)) +
    theme(
      text = element_text(family = "Brill", size = 14),
      strip.text = element_text(face = "bold"),
      panel.spacing.x = unit(0.75, "cm"),
      panel.background = element_blank(),
      panel.grid.major.y = element_line(color = "gray90", size = 0.5),
      #panel.grid.minor.y = element_line(color = "gray90", size = 0.25),
      #panel.grid.minor.y = element_blank(),
      panel.grid.minor.x = element_blank(),
      axis.ticks = element_line(size = 0.5),
      axis.ticks.length.y = unit(.25, "cm"),
      axis.text.y = element_text(angle = 0, hjust = 1, vjust = 0.5, size = 14),
      legend.position = "none",
      legend.title = element_blank()
    )
  
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0(selectedBook, "_ROLLING_ENTROPY_", timeVar),
    width = 1200, height = 600
  )
  
  #p 
  ggplotly(p, tooltip = "label",
           width = rollPlotWidth*multiplier,
           height = rollPlotHeight*multiplier/1.5) %>%
    config(toImageButtonOptions = saveConfig)
  
}

boxPlot_Entropy <- function(selectedBook, multiplier, timeVar, switch){
  #print(entropy)
  
  selectedBookEntropy <- entropy %>% filter(bookURI == selectedBook)
  
  print(selectedBookEntropy)
  
  entropyTemp <- entropy %>%
    mutate(isSelected = ifelse(classLabel == selectedBookEntropy$classLabel, "Selected", "Not Selected"))
  
  if (switch == "unigrams"){
    entropyTemp <- entropyTemp %>% rename(SelectedEntropy = EntropyUnigrams2up)
    selectedBookEntropy <- selectedBookEntropy %>% rename(SelectedEntropy = EntropyUnigrams2up)
    entropySuffix = "_Unigrams2up_"
  } else {
    entropyTemp <- entropyTemp %>% rename(SelectedEntropy = EntropyBigrams2up)
    selectedBookEntropy <- selectedBookEntropy %>% rename(SelectedEntropy = EntropyBigrams2up)
    entropySuffix = "_Bigrams2up_"
  }
  
  p <- ggplot(entropyTemp, aes(x = classLabel, y = SelectedEntropy, fill = isSelected)) +
    geom_boxplot(outlier.shape = NA, alpha = 0.5, color = "black") + # Boxplot with black outlines
    geom_jitter(width = 0.25, size = 0.25, alpha = 0.25, color = "black") + # Add jittered points
    geom_hline(data = selectedBookEntropy, aes(yintercept = SelectedEntropy), col = "red", linewidth = 1) +
    scale_fill_manual(values = c("Selected" = "red", "Not Selected" = "black")) + # Custom fill colors
    labs(title = "", x = "", y = "") +
    theme(
      text = element_text(family = "Brill", size = 14),
      strip.text = element_text(face = "bold"), # Make facet titles bold
      panel.spacing.x = unit(0.75, "cm"), # Increase horizontal spacing between columns
      panel.background = element_blank(),
      panel.grid.minor.y = element_blank(),
      panel.grid.minor.x = element_blank(),
      axis.ticks = element_line(size = 0.5),
      axis.ticks.length.y = unit(.25, "cm"),
      axis.text.y = element_text(angle = 0, hjust = 1, vjust = 0.5, size = 14),
      legend.position = "none",
      legend.title = element_blank()
    ) +
    coord_flip() # Rotate 90 degrees
  
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0(selectedBook, "_ENTROPY_ASSESSMENT_", entropySuffix, timeVar),
    width = 1200, height = 400
  )

  ggplotly(p, tooltip = "index",
           width = rollPlotWidth*multiplier,
           height = rollPlotHeight*multiplier) %>%
    config(toImageButtonOptions = saveConfig)
  
}

# ENTROPY ASSESSMENT WITHIN TYPE OVER TIME FUNCTION ###########################################

boxPlot_Entropy_TypeTime <- function(selectedBook, multiplier, timeVar, switch){
  #print(entropy)
  
  selectedBookEntropy <- entropy %>%
    filter(bookURI == selectedBook) %>%
    mutate(period = as.numeric(substr(bookURI, 1, 4))) %>%
    mutate(period = ceiling(period / 100) * 100) %>%
    mutate(periodLabel = case_when(
      period == 100 ~ "1st/7th",
      period == 200 ~ "2nd/8th",
      period == 300 ~ "3rd/9th",
      period == 400 ~ "4th/10th",
      period == 500 ~ "5th/11th",
      period == 600 ~ "6th/12th",
      period == 700 ~ "7th/13th",
      period == 800 ~ "8th/14th",
      period == 900 ~ "9th/15th",
      period == 1000 ~ "10th/16th",
      period == 1100 ~ "11th/17th",
      period == 1200 ~ "12th/18th",
      period == 1300 ~ "13th/19th",
      period == 1400 ~ "14th/20th",
      period == 1500 ~ "15th/21st"
    ))

  print(selectedBookEntropy)
  
  entropyRAW <- entropy %>%
    filter(classLabel == selectedBookEntropy$classLabel) %>%
    mutate(period = as.numeric(substr(bookURI, 1, 4))) %>%
    mutate(period = ceiling(period / 100) * 100) %>%
    mutate(periodLabel = case_when(
      period == 100 ~ "1st/7th",
      period == 200 ~ "2nd/8th",
      period == 300 ~ "3rd/9th",
      period == 400 ~ "4th/10th",
      period == 500 ~ "5th/11th",
      period == 600 ~ "6th/12th",
      period == 700 ~ "7th/13th",
      period == 800 ~ "8th/14th",
      period == 900 ~ "9th/15th",
      period == 1000 ~ "10th/16th",
      period == 1100 ~ "11th/17th",
      period == 1200 ~ "12th/18th",
      period == 1300 ~ "13th/19th",
      period == 1400 ~ "14th/20th",
      period == 1500 ~ "15th/21st"
    ))
  
  # Set factor levels in chronological order
  entropyRAW$periodLabel <- factor(entropyRAW$periodLabel, 
                                    levels = c("1st/7th", "2nd/8th", "3rd/9th", "4th/10th",
                                               "5th/11th", "6th/12th", "7th/13th", "8th/14th",
                                               "9th/15th", "10th/16th", "11th/17th", "12th/18th",
                                               "13th/19th", "14th/20th", "15th/21st"))
  
  if (switch == "unigrams"){
    entropyTemp <- entropyRAW %>% rename(SelectedEntropy = EntropyUnigrams2up)
    selectedBookEntropy <- selectedBookEntropy %>% rename(SelectedEntropy = EntropyUnigrams2up)
    entropySuffix = "_Unigrams2up_"
  } else {
    entropyTemp <- entropyRAW %>% rename(SelectedEntropy = EntropyBigrams2up)
    selectedBookEntropy <- selectedBookEntropy %>% rename(SelectedEntropy = EntropyBigrams2up)
    entropySuffix = "_Bigrams2up_"
  }
  
  # Add whisker bounds for each group --- solve the problem with outliers appearing twice, in jitter and in boxplot
  boxplot_bounds <- entropyTemp %>%
    group_by(periodLabel) %>%
    summarise(
      lower_bound = quantile(SelectedEntropy, 0.25) - 1.5 * IQR(SelectedEntropy),
      upper_bound = quantile(SelectedEntropy, 0.75) + 1.5 * IQR(SelectedEntropy)
    )
  
  # Merge bounds with the original data and filter non-outliers for jitter
  entropyTemp_filtered <- entropyTemp %>%
    left_join(boxplot_bounds, by = "periodLabel") %>%
    filter(SelectedEntropy >= lower_bound & SelectedEntropy <= upper_bound)
  
  # Update the ggplot code
  p <- ggplot(entropyTemp, aes(x = periodLabel, y = SelectedEntropy)) +
    geom_boxplot(outlier.shape = NA, alpha = 0.5, color = "black", width = 0.7) +  # Suppress outliers
    geom_jitter(
      data = entropyTemp_filtered,  # Use only non-outlier points for jitter
      width = 0.25, size = 0.5, alpha = 0.2, color = "black"
    ) +
    geom_hline(
      data = selectedBookEntropy,
      aes(yintercept = SelectedEntropy),
      col = "red",
      linewidth = 0.75,
      linetype = "dotted"
    ) +
    geom_vline(
      xintercept = which(levels(entropyTemp$periodLabel) == as.character(selectedBookEntropy$periodLabel)),
      col = "red",
      linewidth = 0.75,
      linetype = "dotted"
    ) +
  
    labs(title = "", x = "", y = "") +
    theme(
      text = element_text(family = "Brill", size = 14),
      strip.text = element_text(face = "bold"),
      panel.spacing.x = unit(0.75, "cm"),
      panel.background = element_blank(),
      panel.grid.major.y = element_line(color = "gray90", size = 0.5),
      #panel.grid.minor.y = element_line(color = "gray90", size = 0.25),
      #panel.grid.minor.y = element_blank(),
      panel.grid.minor.x = element_blank(),
      axis.ticks = element_line(size = 0.5),
      axis.ticks.length.y = unit(.25, "cm"),
      axis.text.y = element_text(angle = 0, hjust = 1, vjust = 0.5, size = 14),
      legend.position = "none",
      legend.title = element_blank()
    )
  
  
  saveConfig <- list(
    format = "svg", # "svg", "png"
    filename = paste0(selectedBook, "_ENTROPY_IN_TYPE_CHRONO_CONTEXT_", entropySuffix, timeVar),
    width = 1200, height = 400
  )
  
  ggplotly(p, tooltip = "index",
           width = rollPlotWidth*multiplier,
           height = rollPlotHeight*multiplier) %>%
    config(toImageButtonOptions = saveConfig)
  
}

# multiplier <- 1
# switch <- "unigrams"
#boxPlot_Entropy_TypeTime(selectedBook, multiplier, timeVar, switch)

# TFIDF DATA LOADING ###########################################################

tfidfData <- function(selectedBook){
  if (switch == "LOC") {
    print("LOC")
    mainPath <- paste0(locRepo, "books_tfidf_rds/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds")
    tempData <- readRDS(pathTemp) %>%
      left_join(meta, by = c("book2" = "bookID")) %>%
      select(bookURI, distance)
  } else {
    print("GIT")
    mainPath <- paste0(gitRepo, "books_tfidf_rds/")
    pathTemp <- paste0(mainPath, selectedBook, ".rds")
    tempData <- readRDS(url(pathTemp, "rb")) %>%
      left_join(meta, by = c("book2" = "bookID")) %>%
      select(bookURI, distance)
    closeAllConnections()
  }
  
  #urlBase <- "https://github.com/maximromanov/ADHFAIS_APP2_DATA/raw/main/tfidf_rds/"
  #urlComplete <- paste0(urlBase, selectedBook, ".rds")
  #tempData <- readRDS(url(urlComplete, "rb")) %>%
  #  left_join(meta, by = c("book2" = "bookID")) %>%
  #  select(bookURI, distance)
  #closeAllConnections()
  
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
#   fig <- fig %>% config(toImageButtonOptions = saveConfig)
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
#   urlBase <- "https://github.com/maximromanov/ADHFAIS_APP2_DATA/raw/main/rolling_rds/"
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